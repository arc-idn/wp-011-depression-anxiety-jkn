# Step 3. Loads the analysis objects. The 65 aggregate tables of the engine (list A) come from data/frozen/depression_anxiety_jkn_aggregates.rds (the engine run
# of 5 September 2026). The comorbidity tables (Tables 34 and 35 of the earlier edition) and the inpatient severity table (Table 30) are recomputed from the raw
# hospital claims of the case patients in data/raw/, after the raw rows have reproduced the engine's per-condition patient counts, the engine's severity counts
# for codes 2 and 3, the inpatient total and the engine's spending table on the verified amount (FKL48). The anchor gate result (50 published values) is read from
# data/frozen/anchor/. The Indonesian labels of the engine are turned into English (labels only; grouping and weights are not touched).
# Reads data/frozen/, data/published_values.csv, data/raw/depression_anxiety_fkrtl_claims.csv.gz, R/comorbidity.R and R/severity_costs.R; writes nothing.

fix64 <- function(x){
  if (is.data.frame(x)) { x[] <- lapply(x, function(c) if (inherits(c,"integer64")) as.numeric(c) else c); x }
  else if (is.list(x)) lapply(x, fix64)
  else if (inherits(x,"integer64")) as.numeric(x) else x }
A  <- fix64(readRDS("data/frozen/depression_anxiety_jkn_aggregates.rds"))
## rule of 10: the claims at facilities of other ownership (fewer than 10) are the difference of the two margins of the
## setting table, so ownership is shown as public against private and other (the row keeps the code "Swasta")
local({
  ow <- A$ownership; j <- ow$owner != "Publik"
  q <- ow[which(ow$owner == "Swasta"), , drop = FALSE]; q$raw <- sum(ow$raw[j]); q$wt <- sum(ow$wt[j])
  A$ownership <<- rbind(ow[!j, , drop = FALSE], q)
})
N_OBJ <- length(A)
GATE  <- jsonlite::fromJSON("data/frozen/anchor/anchor_gate.json")
PROBE <- jsonlite::fromJSON("data/frozen/anchor/anchor_gate_probe.json")
PUB   <- read.csv("data/published_values.csv", stringsAsFactors = FALSE)
source("R/comorbidity.R"); source("R/severity_costs.R")

## ---- Raw hospital claims: comorbidity, severity and the spending check ------------------------------------------------------
RAWCL  <- "data/raw/depression_anxiety_fkrtl_claims.csv.gz"
if (!file.exists(RAWCL)) stop("Missing ", RAWCL, ": the comorbidity and severity tables need the raw hospital claims (R/00_extract.R, README.md section 2).")
N_HOSP <- A$meta$case_pids                        # patients with at least one hospital (FKRTL) claim: the only ones whose claims were scanned
N_INP  <- A$cfr_inp$n_inp                         # inpatient claims with a qualifying diagnosis
cl <- read.csv(RAWCL, na.strings = "", colClasses = c(pid = "character", fkl15a = "character", fkl16 = "character",
               fkl17a = "character", fkl18 = "character", fkl19a = "character", sdx = "character"))
N_RAW <- nrow(cl)                                  # hospital claims of the case patients in the raw file
if (length(unique(cl$pid)) != N_HOSP) stop("The raw claims hold ", length(unique(cl$pid)), " patients, the engine ", N_HOSP, ".")
## comorbidity: the raw rows must reproduce the engine's per-condition patient counts before they replace its tables
g <- comorbidity_from_claims(cl)
chk <- merge(A$comorbid[, c("komorbid", "n_pts")], g$comorbid[, c("komorbid", "n_pts")], by = "komorbid", suffixes = c("_engine", "_raw"))
if (nrow(chk) != nrow(A$comorbid) || any(chk$n_pts_engine != chk$n_pts_raw))
  stop("The raw claims do not reproduce the engine's per-condition patient counts; do not render until this is explained.")
if (g$n_hosp != N_HOSP) stop("The comorbidity scan covers ", g$n_hosp, " patients, the engine ", N_HOSP, ".")
## severity: codes 2 and 3 and the inpatient total must reproduce the frozen table before code 4 is added
sv_raw <- severity_from_claims(cl)
fz <- A$severity_inp[match(2:3, A$severity_inp$sev), ]
if (sv_raw$n_inpatient != N_INP || any(sv_raw$severity$raw[1:2] != fz$raw) || any(sv_raw$severity$wt[1:2] != fz$wt))
  stop("The raw claims do not reproduce the frozen inpatient counts for severity codes 2 and 3; do not render until this is explained.")
## spending: the same rows summed on the verified amount (FKL48) must reproduce the frozen cost table by year
cy_raw <- cost_year_from_claims(cl)
if (!identical(cy_raw$yr, A$cost_year$yr) || any(cy_raw$n_claims != A$cost_year$n_claims) ||
    any(abs(cy_raw$total_bil_idr - A$cost_year$total_bil_idr) > 0.011))
  stop("The verified amounts (FKL48) of the raw claims do not reproduce the frozen spending table; do not render until this is explained.")
A$comorbid_engine <- A$comorbid; A$comorbid_count_engine <- A$comorbid_count; A$severity_inp_engine <- A$severity_inp   # the engine's printed tables (kept for the revision history)
A$comorbid <- g$comorbid; A$comorbid_count <- g$comorbid_count
A$severity_inp <- sv_raw$severity; SEV_OTHER <- sv_raw$n_other
rm(cl, g, chk, sv_raw, fz, cy_raw)
## shares of the patients with a hospital claim carrying each condition, and the severity shares, for the text
cpct <- setNames(A$comorbid$pct, as.character(A$comorbid$komorbid))
sevp <- setNames(A$severity_inp$pct, as.character(A$severity_inp$sev))

## ---- English labels for the engine's Indonesian category strings --------------------------------------------------------------
EN <- c(
 "Depresi (F32/F33)"="Depression (F32, F33)","Ansietas & Fobik (F40/F41)"="Anxiety and phobic (F40, F41)",
 "Reaksi Stres/Penyesuaian (F43)"="Stress and adjustment reaction (F43)",
 "Gangguan ansietas lain (F41)"="Other anxiety disorder (F41)","Episode depresif (F32)"="Depressive episode (F32)",
 "Gangguan fobik (F40)"="Phobic disorder (F40)","Depresi berulang (F33)"="Recurrent depression (F33)",
 "Reaksi stres/penyesuaian (F43)"="Stress and adjustment reaction (F43)",
 "FKTP + FKRTL (rujukan)"="Primary care then hospital","FKRTL saja (non-spesialis)"="Hospital only, non-specialist",
 "FKRTL spesialis jiwa"="Psychiatric specialist","FKTP saja (primer)"="Primary care only",
 "FKRTL saja"="Hospital only","FKTP + FKRTL"="Both levels","FKTP saja"="Primary care only",
 "FKTP (Primer)"="Primary care","FKRTL Rawat Jalan"="Hospital outpatient","FKRTL Rawat Inap"="Hospital inpatient",
 "Rawat Jalan (RJTL)"="Outpatient","Rawat Inap (RITL)"="Inpatient",
 "Rawat jalan spesialis jiwa"="Psychiatric outpatient","Rawat inap mental"="Mental inpatient",
 "Rawat jalan non-spesialis"="Non-specialist outpatient","Rawat jalan mental (umum)"="Non-specialist outpatient",
 "Publik"="Public","Swasta"="Private","Lainnya"="Other",
 "Hipertensi (I10-15)"="Hypertension (I10-I15)","Diabetes (E10-14)"="Diabetes (E10-E14)",
 "Psikosis/Skizofrenia (F20-29)"="Psychosis or schizophrenia (F20-F29)",
 "Penyakit Jantung Iskemik (I20-25)"="Ischaemic heart disease (I20-I25)",
 "Stroke (I60-69)"="Stroke (I60-I69)","Bipolar/Mania (F30-31)"="Bipolar or mania (F30-F31)",
 "Gangguan Tidur (G47)"="Sleep disorder (G47)","Gangguan Zat/Alkohol (F10-19)"="Substance or alcohol (F10-F19)",
 "Ringan (kode 2)"="Mild (code 2)","Sedang (kode 3)"="Moderate (code 3)","Berat (kode 4)"="Severe (code 4)",
 "PBI (disubsidi)"="PBI, subsidised","PBPU (Mandiri)"="PBPU, self-paying","Bukan Pekerja"="Non-worker",
 "PPU"="PPU, formal employee","PBI APBN"="PBI national budget","PBI APBD"="PBI district budget",
 "Laki-laki"="Male","Perempuan"="Female","Kelas I"="Class I","Kelas II"="Class II","Kelas III"="Class III",
 "Jawa"="Java","Sumatera"="Sumatra","Bali-Nusra"="Bali and Nusa Tenggara","Kalimantan"="Kalimantan",
 "Sulawesi"="Sulawesi","Maluku-Papua"="Maluku and Papua","Tidak diketahui"="Unknown",
 "Jenis Kelamin"="Sex","Kelompok Usia"="Age group","Segmentasi (Membership)"="Membership segment",
 "Kelas Rawat"="Ward class","Pulau"="Island","Kelompok Diagnostik"="Diagnostic group",
 "Puskesmas"="Puskesmas","Klinik Pratama"="Primary clinic","Rumah Sakit"="Hospital",
 "Dokter Umum"="General practitioner","Klinik Utama"="Main clinic")
tr <- function(x){ if (is.factor(x)) x <- as.character(x)
  if (is.character(x)) { h <- !is.na(x) & x %in% names(EN); x[h] <- unname(EN[x[h]]) }; x }
trdf <- function(d, cols=NULL){ if (is.null(cols)) cols <- names(d)[vapply(d, function(c) is.character(c)||is.factor(c), logical(1))]
  for (cn in intersect(cols, names(d))) d[[cn]] <- tr(d[[cn]]); d }

## ---- Derived series used across the paper -----------------------------------------------------------------------------------
## The published national membership series (the denominator of every annual rate; 2020 to 2024 rounded to 10,000, no published source on disk),
## the patient table and the yearly served and specialist series.
DEN <- tibble::tibble(yr = 2015:2024,
  jkn = c(156790287, 171939254, 187982949, 208054199, 224149019, 222460000, 235720000, 248770000, 267310000, 277860000))
per100k <- function(wt, yr) round(wt / DEN$jkn[match(yr, DEN$yr)] * 1e5, 1)
pt <- A$pt; cf <- A$cohort_flow
pv <- A$prev_year_total |> dplyr::mutate(rate = per100k(wt_pts, yr))
sy <- A$specialist_year
