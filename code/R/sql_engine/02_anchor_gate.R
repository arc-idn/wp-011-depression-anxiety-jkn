## ==========================================================================
## MNT-B-05 EXTERNAL ANCHOR GATE
##
## Runs BEFORE the engine and fails closed. Three blocks:
##
##   1. SAMPLE INTEGRITY, 50 aggregates published by BPJS Kesehatan about this
##      dataset, reproduced at zero tolerance. These validate the universe, the
##      weight and the reading. They are shared with NCD-P-03 because they
##      describe the same release of the same schema, not the same disease.
##
##      The reading matters and is not obvious. The published member tables are
##      weighted counts rescaled to the sample size, not raw sample counts. Read
##      raw, the nationally subsidised share of the JKN population is understated
##      by nine percentage points, which is the axis every equity analysis on
##      this schema runs on. Run with --probe: the gate must reject.
##
##   2. PROVINCE CODING, structural assertions with exact expected values. The
##      2017-2018 release wave has Papua (94) and Papua Barat (91) transposed.
##      These assertions record that the defect exists, that it is confined to
##      that wave, and that the engine's denominator does not draw on it.
##
##   3. WEIGHT PROJECTION, a diagnostic against published provincial membership.
##      Reported, never gated: a weighted sample projection and an administrative
##      count are different quantities and forcing them to agree would be false.
##
## This gate FAILS rather than warns. On its first run against NCD-P-03 it
## reported 6 of 50 passing because count(*) returns integer64 and every ratio
## built from it silently evaluated to zero. Written to warn, that would have
## been dismissed as noise and switched off. Written to fail, it got fixed.
##
## Usage:
##   Rscript R/sql_engine/02_anchor_gate.R            # gate
##   Rscript R/sql_engine/02_anchor_gate.R --probe    # corruption probe; MUST fail
## ==========================================================================
suppressPackageStartupMessages({
  library(DBI); library(RPostgres); library(bit64); library(jsonlite)
})

ARGS   <- commandArgs(trailingOnly = TRUE)
PROBE  <- "--probe" %in% ARGS
## Run from the analysis/ folder: Rscript R/sql_engine/02_anchor_gate.R   (relative paths; the password is read from PGPASSWORD only)
if (!nzchar(Sys.getenv("BPJS_DB_PASSWORD"))) stop("Set PGPASSWORD in the environment first (never write it in a file).")
PUB    <- file.path("data", "published_values.csv")
OUTDIR <- file.path("data", "frozen", "anchor")
dir.create(OUTDIR, showWarnings = FALSE, recursive = TRUE)

con <- dbConnect(RPostgres::Postgres(),
  dbname   = Sys.getenv("BPJS_DB_NAME"),
  host     = Sys.getenv("BPJS_DB_HOST"),
  port     = as.integer(Sys.getenv("BPJS_DB_PORT")),
  user     = Sys.getenv("BPJS_DB_USER"),
  password = Sys.getenv("BPJS_DB_PASSWORD"))   # environment only (or ~/.pgpass), never in a file
## Coerce every count at the query boundary. count(*) is integer64 and a ratio
## built from it evaluates to zero rather than raising.
qn <- function(sql) as.numeric(dbGetQuery(con, sql)[[1]])
q  <- function(sql) dbGetQuery(con, sql)

pub <- read.csv(PUB, stringsAsFactors = FALSE)
anch <- pub[pub$role %in% c("fit", "holdout"), ]
refs <- pub[pub$role == "reference", ]

READ_W <- if (PROBE) "raw_rows" else "weighted_rescaled"
MEMBER_2020 <- "reguler.member WHERE member_year = '2019-2020'"
FKRTL_1920  <- "reguler.fkrtl WHERE year IN (2019, 2020)"
N_MEMBER_2020 <- qn(sprintf("SELECT count(*) n FROM %s", MEMBER_2020))
N_FKRTL_1920  <- qn(sprintf("SELECT count(*) n FROM %s", FKRTL_1920))

cell_value <- function(universe_sql, field_expr, reading, universe_n) {
  if (reading == "raw_rows") {
    qn(sprintf("SELECT count(*) v FROM %s AND %s", universe_sql, field_expr))
  } else {
    num <- qn(sprintf("SELECT sum(\"PSTV15\") v FROM %s AND %s", universe_sql, field_expr))
    den <- qn(sprintf("SELECT sum(\"PSTV15\") v FROM %s", universe_sql))
    round(num / den * universe_n)
  }
}

reproduce <- function(row) {
  f <- row$field; u <- row$universe
  if (f == "count" && u == "member_year='2017-2018'")
    return(qn("SELECT count(*) v FROM reguler.member WHERE member_year='2017-2018'"))
  if (f == "count" && u == "member_year='2019-2020'") return(N_MEMBER_2020)
  if (f == "count" && u == "fktp_2019_2020")
    return(qn("SELECT count(*) v FROM reguler.fktp_2019_2020"))
  if (f == "count" && grepl("^fkrtl", u)) return(N_FKRTL_1920)
  if (u == "member_year='2019-2020'") {
    fe <- sub("^(PSTV[0-9]+)=", '"\\1"=', f)
    rd <- if (row$reading == "raw_rows") "raw_rows" else READ_W
    return(cell_value(MEMBER_2020, fe, rd, N_MEMBER_2020))
  }
  if (grepl("^fkrtl", u)) {
    fe <- sub("^(FKL[0-9]+)=", '"\\1"=', f)
    return(cell_value(FKRTL_1920, fe, READ_W, N_FKRTL_1920))
  }
  stop("unhandled anchor: ", row$anchor_id)
}

cat(sprintf("\n=== MNT-B-05 EXTERNAL ANCHOR GATE%s ===\n", if (PROBE) "  [CORRUPTION PROBE]" else ""))
cat(sprintf("reading under test for weighted cells: %s\n\n", READ_W))

## ---- block 1: sample integrity ---------------------------------------------
res <- data.frame()
for (i in seq_len(nrow(anch))) {
  r <- anch[i, ]; got <- reproduce(r); d <- abs(got - r$published_value)
  res <- rbind(res, data.frame(anchor_id=r$anchor_id, table=r$table, printed_page=r$printed_page,
    what=r$what, role=r$role, published=r$published_value, reproduced=got,
    abs_diff=d, pass=(d <= r$tol_abs), stringsAsFactors=FALSE))
}
cat(sprintf("BLOCK 1 sample integrity: %d of %d reproduced (fit %d/%d, held out %d/%d)\n",
  sum(res$pass), nrow(res),
  sum(res$pass & res$role=="fit"), sum(res$role=="fit"),
  sum(res$pass & res$role=="holdout"), sum(res$role=="holdout")))
if (any(!res$pass)) print(res[!res$pass, c("anchor_id","what","published","reproduced","abs_diff")], row.names=FALSE)

## ---- block 2: province coding, exact structural assertions -----------------
wprov <- function(wave, p) qn(sprintf(
  "SELECT sum(\"PSTV15\") v FROM reguler.member WHERE member_year='%s' AND \"PSTV09\"::int=%d", wave, p))
w1718_91 <- wprov("2017-2018", 91); w1718_94 <- wprov("2017-2018", 94)
w1920_91 <- wprov("2019-2020", 91); w1920_94 <- wprov("2019-2020", 94)
genm_waves <- q("WITH g AS (SELECT DISTINCT ON ((\"PSTV01\"::bigint)::text) member_year
  FROM reguler.member ORDER BY (\"PSTV01\"::bigint)::text, member_year DESC NULLS LAST)
  SELECT member_year, count(*) n FROM g GROUP BY 1")
genm_from_1718 <- sum(as.numeric(genm_waves$n[genm_waves$member_year == "2017-2018"]))

S <- data.frame(
  id = c("S01","S02","S03"),
  assertion = c(
    "The 2017-2018 release wave has Papua Barat (91) heavier than Papua (94), which is the transposition",
    "The 2019-2020 release wave has Papua Barat (91) lighter than Papua (94), which is correct",
    "No member's latest record comes from the 2017-2018 wave, so the denominator cannot inherit the transposition"),
  expected = c(TRUE, TRUE, TRUE),
  observed = c(w1718_91 > w1718_94, w1920_91 < w1920_94, genm_from_1718 == 0),
  evidence = c(
    sprintf("91 = %s, 94 = %s", format(round(w1718_91), big.mark=","), format(round(w1718_94), big.mark=",")),
    sprintf("91 = %s, 94 = %s", format(round(w1920_91), big.mark=","), format(round(w1920_94), big.mark=",")),
    sprintf("%s members resolve to the 2017-2018 wave", format(genm_from_1718, big.mark=","))),
  stringsAsFactors = FALSE)
S$pass <- S$expected == S$observed
cat(sprintf("\nBLOCK 2 province coding: %d of %d assertions hold\n", sum(S$pass), nrow(S)))
for (i in seq_len(nrow(S)))
  cat(sprintf("  %s %-4s %s\n      %s\n", S$id[i], if (S$pass[i]) "OK" else "FAIL",
              substr(S$assertion[i], 1, 96), S$evidence[i]))

## ---- block 3: weight projection diagnostic, never gated --------------------
## One scan, grouped, not one scan per province. The per-province form took
## minutes and gave the same answer.
## Year-matched: the 2019-2020 release wave against published 2019 membership.
## Comparing the 2024 snapshot to a 2019 table would price five years of
## membership growth as projection bias.
gp <- q("SELECT \"PSTV09\"::int prov, sum(\"PSTV15\") wt FROM reguler.member
  WHERE member_year='2019-2020' AND \"PSTV09\" IS NOT NULL GROUP BY 1")
prj <- data.frame()
for (i in seq_len(nrow(refs))) {
  r <- refs[i, ]; p <- as.integer(sub("^prov=", "", r$field))
  wt <- as.numeric(gp$wt[match(p, gp$prov)]); if (is.na(wt)) wt <- 0
  prj <- rbind(prj, data.frame(prov=p, what=r$what, published=r$published_value,
    projected=round(wt), ratio=round(wt/r$published_value, 3), stringsAsFactors=FALSE))
}
cat(sprintf("\nBLOCK 3 weight projection, 2019-2020 wave against published 2019 membership, %d provinces\n", nrow(prj)))
cat(sprintf("  median ratio %.3f, range %.3f to %.3f, within 15 per cent: %d of %d\n",
  median(prj$ratio), min(prj$ratio), max(prj$ratio), sum(abs(prj$ratio-1) <= .15), nrow(prj)))
cat("  Diagnostic only. A weighted projection and an administrative count are different quantities.\n")

all_ok <- all(res$pass) && all(S$pass)
js <- file.path(OUTDIR, if (PROBE) "anchor_gate_probe.json" else "anchor_gate.json")
writeLines(toJSON(list(run_at=format(Sys.time(), "%Y-%m-%dT%H:%M:%S"), probe=PROBE,
  reading_under_test=READ_W, n_anchors=nrow(res), n_pass=sum(res$pass),
  n_fit=sum(res$role=="fit"), n_fit_pass=sum(res$pass & res$role=="fit"),
  n_holdout=sum(res$role=="holdout"), n_holdout_pass=sum(res$pass & res$role=="holdout"),
  gate=if (all_ok) "PASS" else "FAIL", anchors=res, assertions=S, projection=prj),
  auto_unbox=TRUE, pretty=TRUE), js)
dbDisconnect(con)

if (PROBE) {
  if (all(res$pass)) { cat("\nPROBE FAILED: the gate accepted the raw reading.\n"); quit(status=1) }
  cat(sprintf("\nPROBE OK: the gate REJECTED the raw reading, %d of %d anchors missed.\n",
              sum(!res$pass), nrow(res)))
  quit(status = 0)
}
if (!all_ok) { cat("\nGATE FAIL. The engine must not run. Do not widen a tolerance.\n"); quit(status = 1) }
cat("\nGATE PASS. Engine may run.\n")
