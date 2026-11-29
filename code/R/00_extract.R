## ==========================================================================
## MNT-B-05  Depression and anxiety in JKN claims: DATABASE STEP (raw rows only, no analytic decisions)
##
## Who runs it: an authorised person, once, with read access to the BPJS Kesehatan sample database (BPJS_DB_NAME).
## The report does NOT need it; it renders from data/frozen/. What this step adds is the raw hospital claims of the case
## patients. As soon as data/raw/depression_anxiety_fkrtl_claims.csv.gz exists the report recomputes three things from it:
##   * comorbidity (Tables 34 and 35): the "three or more conditions" row is corrected (a missing diagnosis field is not a
##     diagnosis) and the shares are put on the patients whose hospital claims were scanned;
##   * inpatient severity (Table 30): FKL23 is coded 2 = mild, 3 = moderate, 4 = severe (1 is an outpatient label); the
##     engine counted codes 1 to 3 and so never counted the severe level;
##   * spending (Tables 36 to 40): the amounts are checked, the same rows summed on the verified amount FKL48 must
##     reproduce the frozen cost table before the report goes on (the engine already summed FKL48; FKL47 is not read).
##
## Run from the analysis/ folder (or from RStudio with the project open):
##     Sys.setenv(PGPASSWORD = "<ask the data steward>")    # in the console only; never in a file
##     source("R/00_extract.R")
## Connection: the BPJS Kesehatan sample database (BPJS_DB_NAME), host/port/user from BPJS_DB_HOST / BPJS_DB_PORT / BPJS_DB_USER (defaults
## the database host, $BPJS_DB_PORT, $BPJS_DB_USER). The password is read by the PostgreSQL client library from PGPASSWORD or ~/.pgpass;
## this script never reads, prints or stores it. Every statement is a SELECT: nothing is written to the database.
##
## Which rows: the engine's own case pids. A patient is a case when any hospital (FKRTL) claim 2015-2024 of schema `reguler`
## carries F32, F33, F40, F41 or F43 in FKL15A, FKL16, FKL17A, FKL18 or SDX (the same fragments as the engine, copied below).
## ALL hospital claims of those patients are written (the engine's table deprtl), so which claim counts (diagnosis fields,
## setting, severity) stays a decision in R.
##
## Writes (data/raw/, patient-level: stays in this folder, never goes to a Research Hub card):
##   depression_anxiety_fkrtl_claims.csv.gz   all FKRTL claims 2015-2024 of the case pids, the columns the three recomputations read
##   extract_log.csv                          what was written, row counts, md5, the date
## Expected from the engine run of 5 September 2026: 11,683 case pids and 436,052 hospital claims. The step stops if they
## differ (set ARC_ALLOW_DRIFT=1 to continue after a data refresh and report the new counts to the PI).
## ==========================================================================
suppressPackageStartupMessages({ library(DBI); library(RPostgres) })

## ---- work from analysis/ whatever the working directory is -----------------------------------------------
ROOT <- local({
  d <- normalizePath(getwd())
  while (!dir.exists(file.path(d, "data", "frozen")) || !dir.exists(file.path(d, "R"))) {
    p <- dirname(d)
    if (p == d) stop("Run this from inside the analysis folder of MNT-B-05 (it holds data/ and R/).")
    d <- p
  }
  d
})
setwd(ROOT)
RAW <- file.path("data", "raw"); dir.create(RAW, recursive = TRUE, showWarnings = FALSE)

## ---- connection: no password in the call; libpq takes PGPASSWORD or ~/.pgpass -------------------------------
con <- dbConnect(RPostgres::Postgres(),
  dbname = Sys.getenv("BPJS_DB_NAME"), host = Sys.getenv("BPJS_DB_HOST"),
  port = as.integer(Sys.getenv("BPJS_DB_PORT")), user = Sys.getenv("BPJS_DB_USER"))
q <- function(sql) dbGetQuery(con, sql)

## ---- the case definition fragments, copied from the engine (R/sql_engine/01_engine_depression_anxiety.R) -----
CMD_RX     <- "^F(32|33|40|41|43)"
CMD_RX_SDX <- "(^|[^A-Z])F(32|33|40|41|43)"
DEP_DX_BOOL <- sprintf("(upper(\"FKL15A\") ~ '%1$s' OR upper(\"FKL16\") ~ '%1$s' OR upper(\"FKL17A\") ~ '%1$s' OR upper(\"FKL18\") ~ '%1$s' OR upper(\"SDX\") ~ '%2$s')", CMD_RX, CMD_RX_SDX)
CASE_PIDS <- paste0("SELECT DISTINCT (\"PSTV01\"::bigint)::text pid FROM reguler.fkrtl ",
                    "WHERE year BETWEEN 2015 AND 2024 AND ", DEP_DX_BOOL)

LOG <- data.frame(file = character(), rows = numeric(), md5 = character(), written = character())
save_gz <- function(df, name) {
  path <- file.path(RAW, name)
  con_gz <- gzfile(path, "w"); write.csv(df, con_gz, row.names = FALSE, na = ""); close(con_gz)
  LOG[nrow(LOG) + 1, ] <<- list(name, nrow(df), unname(tools::md5sum(path)), format(Sys.time(), "%Y-%m-%d %H:%M"))
  message(sprintf("wrote %s: %s rows", name, format(nrow(df), big.mark = ",")))
}

## ---- all hospital claims of the case pids (raw columns; the engine's deprtl) ---------------------------------------
## FKL23 is the INA-CBG severity level, FKL10 the setting (2 = inpatient), FKL09 and FKL11 the facility type and polyclinic
## (psychiatric flag), FKL48 the verified amount, PSTV15 the sampling weight.
message("1/1 hospital claims of the case pids")
claims <- q(paste0("WITH cs AS (", CASE_PIDS, ")
  SELECT (f.\"PSTV01\"::bigint)::text pid, f.year::int AS year, f.\"PSTV15\"::numeric w,
    f.\"FKL09\"::int fkl09, f.\"FKL10\"::int fkl10, f.\"FKL11\"::int fkl11, f.\"FKL14\"::int fkl14,
    f.\"FKL15A\" fkl15a, f.\"FKL16\" fkl16, f.\"FKL17A\" fkl17a, f.\"FKL18\" fkl18, f.\"FKL19A\" fkl19a,
    f.\"SDX\" sdx, f.\"FKL23\"::int fkl23, f.\"FKL48\"::numeric fkl48
  FROM reguler.fkrtl f JOIN cs ON (f.\"PSTV01\"::bigint)::text = cs.pid
  WHERE f.year BETWEEN 2015 AND 2024
  ORDER BY pid, year"))
n_case <- length(unique(claims$pid)); n_rows <- nrow(claims)
message(sprintf("   %s case pids, %s claims (engine run of 5 Sep 2026: 11,683 and 436,052)",
                format(n_case, big.mark = ","), format(n_rows, big.mark = ",")))
if ((n_case != 11683 || n_rows != 436052) && Sys.getenv("ARC_ALLOW_DRIFT") != "1")
  stop("Counts differ from the engine run of 5 Sep 2026 (", n_case, " pids, ", n_rows, " claims). ",
       "Report this to the PI; set ARC_ALLOW_DRIFT=1 only after a data refresh has been confirmed.")
save_gz(claims, "depression_anxiety_fkrtl_claims.csv.gz"); rm(claims)

write.csv(LOG, file.path(RAW, "extract_log.csv"), row.names = FALSE)
dbDisconnect(con)
message("Done. Re-render analysis/report_depression_anxiety_EN.qmd: comorbidity, severity and the spending check now use data/raw/.")
