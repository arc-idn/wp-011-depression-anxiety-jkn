## ==========================================================================
## Depression and Anxiety in Indonesia's National Health Insurance (JKN)
## A SERVED-versus-NEED (treatment-gap) analysis, 2015-2024.
## ENGINE: build on schema `reguler` (true 1% household sample -> unbiased trends
## + population rates). Case universe = common mental disorders (CMD):
##   depression F32/F33, anxiety/phobic F40/F41, reaction-to-stress/adjustment F43
## in any dx field (FKL15A/16/17A/18/SDX) + FKTP FKP15. Weighted by PSTV15.
## COST FIELD = FKL48 (biaya verifikasi / verified-paid) per the JKN autobuild
## runbook (NOT FKL47). Cloned from the Cataract-Eye engine (reguler frame),
## theme layer swapped: cataract-surgery -> care-pathway + specialist-share +
## continuity/disengagement + FUH + treatment-gap triangulation + self-harm caveat.
##
## TIER-2 CAUTION (built into the outputs): served/diagnosed CMD claims are a tiny
## fraction of true burden, so the provincial served-rate is a DETECTION & ACCESS
## gradient, NOT a prevalence/burden map (high served = better detection/access;
## low served = under-diagnosis / access desert). Framed as such in the report.
##
## Severe mental illness (F20-F29 psychosis, F30-F31 bipolar/mania) is OUT of
## scope here (covered by MNT-B-02 'JKN on Mental Health'); reported separately.
## Read references/bpjs_codebook.md for field gotchas (FKL15A NULL 2015-16 -> dx in
##   FKL16; casts; comorbidity=FKL15A+SDX; integer64+bit64; na.rm; save A$pt last).
## ==========================================================================
suppressPackageStartupMessages({
  library(DBI); library(RPostgres); library(bit64); library(dplyr); library(tidyr); library(lubridate)
})
## Run from the analysis/ folder: Rscript R/sql_engine/01_engine_depression_anxiety.R
## It writes data/frozen/depression_anxiety_jkn_aggregates.rds. Changes of 7 Nov 2026, NOT YET RUN against the database:
##   1. paths are relative to analysis/ and the password is read from PGPASSWORD only (it was an absolute path to the folder).
##   2. severity: FKL23 is coded 2 = mild, 3 = moderate, 4 = severe, and 1 is an outpatient label. The query counted codes 1 to 3 and
##      labelled them mild, moderate and severe, so code 2 was called moderate and code 4 (severe) was never counted.
##   3. comorbid_count: a missing diagnosis field is not a diagnosis (COALESCE per term), so no patient lands in "3+" by a NULL sum.
##   4. comorbid shares: the denominator is the patients whose hospital claims were scanned (A$meta$case_pids), not the whole cohort.
## Cost is FKL48 (verified amount, PI decision 7 Nov 2026) and was already FKL48 in the 5 Sep 2026 run; FKL47 is not read.
OUT <- "."; dir.create("data/frozen", recursive=TRUE, showWarnings=FALSE); dir.create("outputs", showWarnings=FALSE)
LOG <- file.path(OUT,"outputs","engine.log")
if (!nzchar(Sys.getenv("BPJS_DB_PASSWORD"))) stop("Set PGPASSWORD in the environment first (never write it in a file).")
lg <- function(...) cat(sprintf("[%s] ", format(Sys.time(),"%H:%M:%S")), ..., "\n", file=LOG, append=TRUE)
cat("", file=LOG)
con <- dbConnect(RPostgres::Postgres(),
  dbname=Sys.getenv("BPJS_DB_NAME"), host=Sys.getenv("BPJS_DB_HOST"),
  port=as.integer(Sys.getenv("BPJS_DB_PORT")), user=Sys.getenv("BPJS_DB_USER"),
  password=Sys.getenv("BPJS_DB_PASSWORD"))   # password from the environment only (or ~/.pgpass), never in a file
q  <- function(sql) dbGetQuery(con, sql); ex <- function(sql) dbExecute(con, sql)
lg("connected")

## ---- SQL fragments (SWAP POINTS) -------------------------------------------
## Common mental disorder (CMD) set: F32/F33 depression, F40/F41 anxiety/phobic,
## F43 reaction to severe stress & adjustment. Scans FKL15A/16/17A/18/SDX
## (FKL15A is 100% NULL in 2015-2016 -> dx lives in FKL16; verified in-DB).
CMD_RX <- "^F(32|33|40|41|43)"
CMD_RX_SDX <- "(^|[^A-Z])F(32|33|40|41|43)"
nc <- function(col) sprintf("CASE WHEN upper(left(trim(%s),3)) ~ '%s' THEN upper(left(trim(%s),3)) END", col, CMD_RX, col)
## GOTCHA (fixed 2026-08-11): PostgreSQL substring(x from 'pat') returns the FIRST
## CAPTURE GROUP when the pattern contains parentheses, not the whole match. The old
## pattern 'F(32|33|40|41|43)' therefore returned '43' instead of 'F43', so every case
## whose CMD diagnosis lived ONLY in SDX resolved to a bare 2-digit code that failed the
## grank() IN-lists and fell through to rank 9 (31,206 FKRTL claims). Use a NON-CAPTURING
## group so the whole match is returned.
DEP_DX_FKRTL <- sprintf("COALESCE(%s,%s,%s,%s, substring(upper(\"SDX\") from 'F(?:32|33|40|41|43)'))",
                        nc('"FKL15A"'), nc('"FKL16"'), nc('"FKL17A"'), nc('"FKL18"'))
DEP_DX_BOOL  <- sprintf("(upper(\"FKL15A\") ~ '%1$s' OR upper(\"FKL16\") ~ '%1$s' OR upper(\"FKL17A\") ~ '%1$s' OR upper(\"FKL18\") ~ '%1$s' OR upper(\"SDX\") ~ '%2$s')", CMD_RX, CMD_RX_SDX)
## primary-position only (CMD coded as the MAIN reason for the claim) - honest floor
DEP_PRIMARY <- sprintf("(upper(left(trim(\"FKL15A\"),3)) ~ '%s')", CMD_RX)
## finer subtype (F32/F33/F40/F41/F43) from the coalesced code
SUBTYPE <- sprintf("CASE
   WHEN upper(left(trim(coalesce(nullif(\"FKL15A\",''),\"FKL16\")),3))='F32' THEN 'Episode depresif (F32)'
   WHEN upper(left(trim(coalesce(nullif(\"FKL15A\",''),\"FKL16\")),3))='F33' THEN 'Depresi berulang (F33)'
   WHEN upper(left(trim(coalesce(nullif(\"FKL15A\",''),\"FKL16\")),3))='F40' THEN 'Gangguan fobik (F40)'
   WHEN upper(left(trim(coalesce(nullif(\"FKL15A\",''),\"FKL16\")),3))='F41' THEN 'Gangguan ansietas lain (F41)'
   WHEN upper(left(trim(coalesce(nullif(\"FKL15A\",''),\"FKL16\")),3))='F43' THEN 'Reaksi stres/penyesuaian (F43)'
   ELSE NULL END")
## diagnostic subgroup (3 clinical groups): depression, anxiety, stress/adjustment
grank <- function(code) sprintf("CASE WHEN %1$s IN ('F32','F33') THEN 1 WHEN %1$s IN ('F40','F41') THEN 2
   WHEN %1$s='F43' THEN 3 ELSE 9 END", code)
RANK_LAB <- c("Depresi (F32/F33)","Ansietas & Fobik (F40/F41)","Reaksi Stres/Penyesuaian (F43)")
## rank 9 = a CMD-positive claim whose code did not resolve to one of the five ICD-10
## stems. It must NEVER be folded into the F43 label (that silently duplicated the F43
## row in every grank table). Label it honestly; the level is only carried when it occurs.
UNCL_LAB <- "Tidak terklasifikasi"
glab <- function(r) ifelse(!is.na(r) & r>=1 & r<=3, RANK_LAB[r], UNCL_LAB)
gfac <- function(r) { lab <- glab(r)
  factor(lab, levels=c(RANK_LAB, if (any(lab==UNCL_LAB, na.rm=TRUE)) UNCL_LAB)) }

## psychiatric SPECIALIST flag: mental hospital (FKL09=18 Khusus Jiwa/RSJ) OR a
## psychiatric poli (FKL11 in 17/28/37/38/40 = JIW/JWD/PSI/JWA/PSK). Codebook-correct.
PSY_SPEC <- "(\"FKL09\"=18 OR \"FKL11\" IN (17,28,37,38,40))"
## visit typology
VTYPE <- sprintf("CASE
   WHEN \"FKL10\"=2 THEN 'Rawat inap gangguan mental'
   WHEN %s AND %s THEN 'Rawat jalan spesialis jiwa'
   WHEN %s THEN 'Rawat jalan mental (umum)'
   ELSE 'Kontak peserta (lain)' END", DEP_DX_BOOL, PSY_SPEC, DEP_DX_BOOL)
DEP_STRICT <- DEP_DX_BOOL

prov_lu <- tibble::tribble(~prov,~prov_name,~island,
 11,"Aceh","Sumatera",12,"Sumatera Utara","Sumatera",13,"Sumatera Barat","Sumatera",14,"Riau","Sumatera",
 15,"Jambi","Sumatera",16,"Sumatera Selatan","Sumatera",17,"Bengkulu","Sumatera",18,"Lampung","Sumatera",
 19,"Kep. Bangka Belitung","Sumatera",21,"Kepulauan Riau","Sumatera",31,"DKI Jakarta","Jawa",
 32,"Jawa Barat","Jawa",33,"Jawa Tengah","Jawa",34,"DI Yogyakarta","Jawa",35,"Jawa Timur","Jawa",36,"Banten","Jawa",
 51,"Bali","Bali-Nusra",52,"Nusa Tenggara Barat","Bali-Nusra",53,"Nusa Tenggara Timur","Bali-Nusra",
 61,"Kalimantan Barat","Kalimantan",62,"Kalimantan Tengah","Kalimantan",63,"Kalimantan Selatan","Kalimantan",
 64,"Kalimantan Timur","Kalimantan",65,"Kalimantan Utara","Kalimantan",71,"Sulawesi Utara","Sulawesi",
 72,"Sulawesi Tengah","Sulawesi",73,"Sulawesi Selatan","Sulawesi",74,"Sulawesi Tenggara","Sulawesi",
 75,"Gorontalo","Sulawesi",76,"Sulawesi Barat","Sulawesi",81,"Maluku","Maluku-Papua",82,"Maluku Utara","Maluku-Papua",
 91,"Papua Barat","Maluku-Papua",94,"Papua","Maluku-Papua",95,"Papua Barat Daya","Maluku-Papua",
 96,"Papua Selatan","Maluku-Papua",97,"Papua Tengah","Maluku-Papua",98,"Papua Pegunungan","Maluku-Papua")

## ===========================================================================
## Define case pids: scan reguler.fkrtl once, materialize the CMD visit universe
## into a TEMP table `mh` (restricted to the case pid set).
## ===========================================================================
lg("define case pids (reguler.fkrtl scan)")
ex("DROP TABLE IF EXISTS deppid")
ex(sprintf("CREATE TEMP TABLE deppid AS
  SELECT DISTINCT (\"PSTV01\"::bigint)::text pid
  FROM reguler.fkrtl WHERE year BETWEEN 2015 AND 2024 AND %s", DEP_DX_BOOL))
ex("CREATE INDEX ON deppid(pid)"); ex("ANALYZE deppid")
ncase <- as.numeric(q("SELECT count(*) n FROM deppid")$n); lg("case pids:", ncase)

lg("materialize deprtl (all fkrtl claims of cases)")
ex("DROP TABLE IF EXISTS deprtl")
ex("CREATE TEMP TABLE deprtl AS SELECT f.* FROM reguler.fkrtl f JOIN deppid p ON (f.\"PSTV01\"::bigint)::text=p.pid
    WHERE f.year BETWEEN 2015 AND 2024")
ex("CREATE INDEX ON deprtl((\"PSTV01\"::bigint))"); ex("ANALYZE deprtl")

fktp_tabs <- q("SELECT table_name FROM information_schema.tables
  WHERE table_schema='reguler' AND table_name LIKE 'fktp%' ORDER BY table_name")$table_name
lg("fktp tables:", paste(fktp_tabs, collapse=","))
## FKTP CMD case rows (FKP15 dx in the CMD set) for case pids AND all reguler pids
fktp_union <- paste(sprintf(
 "SELECT (\"PSTV01\"::bigint)::text pid, \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV03\"::date birth,
    \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov, \"PSTV10\"::int kab, NULL::int dyear,
    EXTRACT(YEAR FROM date_kap)::int yr, 'FKTP' src, 'fktp' lvl, date_kap::date d, date_kap::date dis,
    NULL::numeric cost, NULL::int fkl14, NULL::int own, NULL::int htype, NULL::int poli, NULL::int sev, NULL::text cbg,
    upper(left(trim(\"FKP15\"),3)) code, 'FKTP: layanan primer' vtype, true dep_strict, false psy, NULL::text subtype
  FROM reguler.%s WHERE EXTRACT(YEAR FROM date_kap) BETWEEN 2015 AND 2024
    AND upper(left(trim(\"FKP15\"),3)) ~ '%s'", fktp_tabs, CMD_RX), collapse="\n  UNION ALL\n  ")

lg("build temp mh")
ex("DROP TABLE IF EXISTS mh")
ex(sprintf("CREATE TEMP TABLE mh AS
WITH u AS (
  SELECT (\"PSTV01\"::bigint)::text pid, \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV03\"::date birth,
    \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov, \"PSTV10\"::int kab, \"PSTV18\"::int dyear,
    year::int yr, 'FKRTL' src,
    CASE WHEN \"FKL10\"=2 THEN 'fkrtl_inp' ELSE 'fkrtl_out' END lvl,
    \"FKL03\"::date d, \"FKL04\"::date dis,
    CASE WHEN \"FKL48\">0 THEN \"FKL48\"::numeric END cost, \"FKL14\"::int fkl14,
    \"FKL07\"::int own, \"FKL09\"::int htype, \"FKL11\"::int poli, \"FKL23\"::int sev, upper(trim(\"FKL19A\")) cbg,
    %s code, %s vtype, %s dep_strict, %s psy, %s subtype
  FROM deprtl WHERE %s
  UNION ALL
  %s
)
SELECT u.*, %s grank FROM u",
  DEP_DX_FKRTL, VTYPE, DEP_STRICT, PSY_SPEC, SUBTYPE, DEP_DX_BOOL, fktp_union, grank("code")))
ex("CREATE INDEX ON mh(pid)"); ex("CREATE INDEX ON mh(pid,d)"); ex("ANALYZE mh")
nmh <- q("SELECT count(*) n, count(DISTINCT pid) p FROM mh")
lg("mh rows:", as.numeric(nmh$n), " distinct pid:", as.numeric(nmh$p))
## GUARD: every CMD-positive row must resolve to one of the five ICD-10 stems. A non-zero
## count here means the dx-resolution regex is broken again (see the substring gotcha above).
n_uncl <- as.numeric(q("SELECT count(*) n FROM mh WHERE grank=9")$n)
lg("unresolved (grank=9) rows:", n_uncl, if (n_uncl>0) "  <-- WARNING: dx resolution incomplete" else "  OK")
if (n_uncl > 0) warning(sprintf("%d CMD rows did not resolve to F32/F33/F40/F41/F43 (grank=9)", n_uncl))
ex("DROP TABLE IF EXISTS mhpid"); ex("CREATE TEMP TABLE mhpid AS SELECT DISTINCT pid FROM mh")
ex("CREATE INDEX ON mhpid(pid)"); ex("ANALYZE mhpid")

A <- list()
A$meta <- list(built=as.character(Sys.time()),
  source="the BPJS Kesehatan sample database (BPJS_DB_NAME) schema reguler (sampel rumah tangga 1% - frame tak bias untuk tren & rate populasi)",
  case_def="Pasien gangguan mental umum (CMD) = >=1 klaim ICD-10 F32/F33 (depresi), F40/F41 (ansietas/fobik), atau F43 (reaksi stres/penyesuaian) pada FKL15A/16/17A/18/SDX, 2015-2024. FKTP: FKP15. FKL15A 100% kosong 2015-2016 sehingga dx diambil dari FKL16 (COALESCE).",
  spec_def="Spesialis jiwa = RS Khusus Jiwa (FKL09=18) ATAU poli jiwa (FKL11 in 17/28/37/38/40).",
  cost_def="Biaya = FKL48 (biaya verifikasi / verified-paid), scope klaim FKRTL berkode CMD (FKL15A/SDX). Tertimbang PSTV15. /1e9 = miliar IDR.",
  scope_note="Skizofrenia/psikosis (F20-F29) dan bipolar/mania (F30-F31) DI LUAR cakupan (dibahas di MNT-B-02); dilaporkan terpisah.",
  gap_note="Klaim = populasi TERLAYANI, bukan prevalensi. Riskesdas 2018 (>=15 th): depresi ~6,1%; gangguan mental emosional (SRQ-20, proxy ansietas/distres) ~9,8% -> patokan EKSTERNAL APPROKSIMATIF, bukan denominator. Triangulasi klaim x GBD-DALY x Riskesdas = langkah lanjutan (data belum ada).",
  tier2_note="Peta served-rate provinsi = gradien DETEKSI & AKSES, BUKAN prevalensi: served tinggi = deteksi/akses lebih baik; served rendah = under-diagnosis / gurun akses.",
  years="2015-2024", weight="PSTV15 (proyeksi nasional)", rank_lab=RANK_LAB, cost_field="FKL48",
  mh_rows=as.numeric(nmh$n), mh_pids=as.numeric(nmh$p), case_pids=ncase, fktp_tabs=fktp_tabs)

## ---- LAYER 0 cohort flow (STROBE) ------------------------------------------
lg("L0 cohort flow")
A$cohort_flow <- q(sprintf("SELECT
  (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.member) member_cohort,
  (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.fkrtl) any_fkrtl_claim,
  (SELECT count(DISTINCT pid) FROM mh WHERE dep_strict AND src='FKRTL' AND code IS NOT NULL) dep_dx_pts,
  (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM deprtl WHERE year BETWEEN 2015 AND 2024 AND %s) dep_primary_pts,
  (SELECT count(DISTINCT pid) FROM mh WHERE src='FKTP') fktp_dep_pts,
  (SELECT count(*) FROM mhpid) analytic_cohort",
  DEP_PRIMARY))

## out-of-scope severe mental illness (separate; NOT in this active denominator)
A$excluded_codes <- q("SELECT
  count(DISTINCT (\"PSTV01\"::bigint)::text) FILTER (WHERE upper(\"FKL15A\") ~ '^F2[0-9]' OR upper(\"FKL16\") ~ '^F2[0-9]' OR upper(\"SDX\") ~ '(^|[^A-Z])F2[0-9]') f2x_psychosis_pts,
  count(DISTINCT (\"PSTV01\"::bigint)::text) FILTER (WHERE upper(\"FKL15A\") ~ '^F3[01]' OR upper(\"FKL16\") ~ '^F3[01]' OR upper(\"SDX\") ~ '(^|[^A-Z])F3[01]') f30_31_bipolar_pts,
  count(DISTINCT (\"PSTV01\"::bigint)::text) FILTER (WHERE upper(\"FKL15A\") ~ '^Z133' OR upper(\"FKL16\") ~ '^Z133' OR upper(\"FKL15A\") ~ '^Z004') z_screen_pts
  FROM reguler.fkrtl WHERE year BETWEEN 2015 AND 2024")

## ---- PATIENT-LEVEL backbone ------------------------------------------------
lg("patient backbone")
pt <- q("SELECT pid, max(w) w, max(sex) sex, min(birth) birth, max(seg) seg, max(kelas) kelas,
  max(prov) prov, max(kab) kab, max(dyear) dyear, min(yr) first_yr, max(yr) last_yr,
  count(*) FILTER (WHERE lvl='fktp') n_fktp,
  count(*) FILTER (WHERE lvl='fkrtl_out') n_rjtl,
  count(*) FILTER (WHERE lvl='fkrtl_inp') n_ritl,
  bool_or(psy) any_psy, bool_or(lvl='fkrtl_inp') any_inp,
  sum(cost) total_cost, min(grank) primary_rank
  FROM mh GROUP BY pid")
lg("patients:", nrow(pt))
prim <- q(sprintf("SELECT (\"PSTV01\"::bigint)::text pid, bool_or(%s) any_primary FROM deprtl
  WHERE year BETWEEN 2015 AND 2024 GROUP BY 1", DEP_PRIMARY))
pt <- pt |> left_join(prim, by="pid") |>
  mutate(across(c(any_psy,any_inp,any_primary), ~coalesce(.x, FALSE)))
pt <- pt |> mutate(grp=gfac(primary_rank),
  age=first_yr-year(birth), age=ifelse(age<0|age>110,NA,age),
  age_kat=cut(age,c(-Inf,17,29,44,59,Inf),labels=c("<18","18-29","30-44","45-59",">=60")),
  sex_lab=recode(sex,`1`="Laki-laki",`2`="Perempuan",.default="Tidak diketahui"),
  seg_lab=recode(seg,`1`="Bukan Pekerja",`2`="PBI APBN",`3`="PBI APBD",`4`="PBPU (Mandiri)",`5`="PPU",.default="Missing"),
  pbi=case_when(seg %in% c(2,3)~"PBI (Disubsidi)", seg %in% c(1,4,5)~"Non-PBI", TRUE~"Missing"),
  kelas_lab=recode(kelas,`1`="Kelas I",`2`="Kelas II",`3`="Kelas III",.default="Missing"),
  visits_total=coalesce(n_fktp,0L)+coalesce(n_rjtl,0L)+coalesce(n_ritl,0L),
  any_fktp=n_fktp>0, any_fkrtl=(n_rjtl+n_ritl)>0,
  ## care setting: where the patient is managed
  care_path=case_when(any_fktp & any_fkrtl~"FKTP + FKRTL (rujukan)",
                      any_fktp & !any_fkrtl~"FKTP saja (primer)",
                      any_psy~"FKRTL spesialis jiwa",
                      !any_fktp & any_fkrtl~"FKRTL saja (non-spesialis)", TRUE~"Lainnya"),
  ## repeat-visit (ongoing-treatment / pharmacotherapy) proxy bands
  visit_band=cut(visits_total,c(-Inf,1,2,5,Inf),labels=c("1 kunjungan","2 kunjungan","3-5 kunjungan","6+ kunjungan")),
  ongoing=visits_total>=3,
  ## retention proxy: seen again in a later year than first dx (for first_yr<=2023)
  retained=(last_yr>first_yr))
A$strata_patient <- pt |> count(grp,wt=w,name="weighted") |>
  left_join(count(pt,grp,name="raw"),by="grp") |>
  mutate(pct_w=round(100*weighted/sum(weighted),1)) |> arrange(desc(weighted))

## ---- PILLAR A: prevalence / incidence / geo / demographics -----------------
lg("A prev/inc/geo")
A$prev_year <- q("WITH vr AS (SELECT pid, max(w) w, yr, min(grank) grank FROM mh GROUP BY pid, yr)
  SELECT yr, grank, count(*) raw_pts, round(sum(w)) wt_pts FROM vr GROUP BY yr,grank ORDER BY yr,grank") |>
  mutate(grp=gfac(grank))
A$prev_year_total <- A$prev_year |> group_by(yr) |>
  summarise(raw_pts=sum(raw_pts), wt_pts=sum(wt_pts), .groups="drop")
A$incidence <- pt |> filter(first_yr>=2016) |> count(first_yr,wt=w,name="wt_new") |>
  left_join(count(filter(pt,first_yr>=2016),first_yr,name="raw_new"),by="first_yr") |> rename(yr=first_yr)
## per-subgroup served per year (depression / anxiety / stress)
A$grp_year <- A$prev_year
A$geo_prov <- pt |> count(prov,wt=w,name="wt_pts") |> left_join(count(pt,prov,name="raw_pts"),by="prov") |>
  left_join(prov_lu,by="prov") |> mutate(prov_name=coalesce(prov_name,"Tidak diketahui"),
  island=coalesce(island,"Tidak diketahui"), pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts))
A$geo_island <- A$geo_prov |> filter(island!="Tidak diketahui") |> group_by(island) |>
  summarise(wt_pts=sum(wt_pts),raw_pts=sum(raw_pts),.groups="drop") |>
  mutate(pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts))
A$district_prev <- pt |> filter(!is.na(kab)) |> count(kab, wt=w, name="wt_pts") |>
  left_join(count(filter(pt,!is.na(kab)),kab,name="raw_pts"),by="kab") |> arrange(desc(wt_pts))
A$age_sex <- pt |> filter(!is.na(age_kat), sex %in% c(1,2)) |>
  count(age_kat, sex_lab, wt=w, name="wt_pts") |>
  left_join(count(filter(pt,!is.na(age_kat), sex %in% c(1,2)), age_kat, sex_lab, name="raw_pts"),
            by=c("age_kat","sex_lab"))
A$subtype_dist <- q("SELECT subtype, count(*) raw, round(sum(w)) wt FROM mh
  WHERE src='FKRTL' AND subtype IS NOT NULL GROUP BY subtype ORDER BY wt DESC") |>
  mutate(pct=round(100*wt/sum(wt),1))
## stable cohort (debias accrual)
A$stable_prev <- q("WITH fl AS (SELECT pid,min(yr) fy,max(yr) ly FROM mh GROUP BY pid),
  st AS (SELECT pid FROM fl WHERE fy<=2016 AND ly>=2023),
  py AS (SELECT m.pid,m.yr,max(m.w) w FROM mh m JOIN st USING(pid) GROUP BY m.pid,m.yr)
  SELECT yr, count(*) raw_pts, round(sum(w)) wt_pts FROM py GROUP BY yr ORDER BY yr")
A$stable_n <- as.numeric(q("WITH fl AS (SELECT pid,min(yr) fy,max(yr) ly FROM mh GROUP BY pid)
  SELECT count(*) n FROM fl WHERE fy<=2016 AND ly>=2023")$n)

## ===========================================================================
## THEME-SPECIFIC: care pathway (FKTP vs psychiatric specialist), pharmacotherapy
## proxy (repeat visits), continuity/disengagement, FUH, self-harm, treatment gap
## ===========================================================================
lg("Theme: care pathway / specialist share")
## where CMD is managed (patient level)
A$care_setting_mix <- pt |> count(care_path, wt=w, name="wt") |>
  left_join(count(pt, care_path, name="raw"), by="care_path") |>
  mutate(pct=round(100*wt/sum(wt),1)) |> arrange(desc(wt))
## specialist (psychiatric) vs general FKRTL share, per year (claim level)
A$specialist_year <- q("SELECT yr,
   count(*) FILTER (WHERE psy) raw_spec, count(*) tot_fkrtl,
   round(sum(w) FILTER (WHERE psy)) wt_spec, round(sum(w)) wt_fkrtl,
   round(100.0*count(*) FILTER (WHERE psy)/count(*),1) pct_spec
   FROM mh WHERE src='FKRTL' AND dep_strict GROUP BY yr ORDER BY yr")
A$specialist_summary <- list(
  n_spec_pts=sum(pt$any_psy), wt_spec_pts=round(sum(pt$w[pt$any_psy])),
  pct_spec_pts=round(100*mean(pt$any_psy),1),
  pct_fktp_any=round(100*mean(pt$any_fktp),1))

lg("Theme: pharmacotherapy proxy / continuity")
## repeat-visit (ongoing-treatment/pharmacotherapy) proxy: visits-per-patient bands
A$repeat_visits <- pt |> filter(!is.na(visit_band)) |> count(visit_band, wt=w, name="wt") |>
  left_join(count(filter(pt,!is.na(visit_band)), visit_band, name="raw"), by="visit_band") |>
  mutate(pct=round(100*wt/sum(wt),1))
A$repeat_summary <- list(
  median_visits=as.numeric(median(pt$visits_total, na.rm=TRUE)),
  pct_single=round(100*mean(pt$visits_total<=1, na.rm=TRUE),1),
  pct_ongoing=round(100*mean(pt$ongoing, na.rm=TRUE),1),
  wt_ongoing=round(sum(pt$w[pt$ongoing], na.rm=TRUE)))
## continuity: interval between successive CMD visits + disengagement + retention
A$continuity <- q("WITH g AS (SELECT pid, d - lag(d) OVER (PARTITION BY pid ORDER BY d) gap
     FROM mh WHERE dep_strict AND d IS NOT NULL)
  SELECT count(*) n_gaps, round(percentile_cont(0.5) WITHIN GROUP (ORDER BY gap)) median_gap,
   round(100.0*count(*) FILTER(WHERE gap>180)/count(*),1) pct_gap_gt180,
   round(100.0*count(*) FILTER(WHERE gap>365)/count(*),1) pct_gap_gt365
   FROM g WHERE gap IS NOT NULL AND gap>0")
A$retention_summary <- list(
  n_eligible=sum(pt$first_yr<=2023),
  pct_retained=round(100*mean(pt$retained[pt$first_yr<=2023]),1),
  n_single_year=sum(!pt$retained & pt$first_yr<=2023))
## FUH: follow-up after inpatient psychiatric discharge (HEDIS 7 & 30 day)
A$fuh <- q("WITH disch AS (
    SELECT pid, dis ddate FROM mh WHERE lvl='fkrtl_inp' AND dep_strict AND dis IS NOT NULL AND fkl14 IN (1,2)),
  fu AS (SELECT d.pid, d.ddate,
    bool_or(v.d > d.ddate AND v.d <= d.ddate + 7)  f7,
    bool_or(v.d > d.ddate AND v.d <= d.ddate + 30) f30
    FROM disch d LEFT JOIN mh v ON v.pid=d.pid AND v.dep_strict AND v.lvl IN ('fkrtl_out','fktp')
    GROUP BY d.pid, d.ddate)
  SELECT count(*) n_disch, round(100.0*count(*) FILTER(WHERE f7)/count(*),1) pct_fuh7,
    round(100.0*count(*) FILTER(WHERE f30)/count(*),1) pct_fuh30 FROM fu")
## self-harm (nearly invisible in claims) - X60-X84 intentional self-harm + R45.81 + Z91.5
A$selfharm <- q("SELECT
  count(*) FILTER (WHERE upper(\"FKL15A\") ~ '^X(6[0-9]|7[0-9]|8[0-4])' OR upper(\"FKL16\") ~ '^X(6[0-9]|7[0-9]|8[0-4])' OR upper(\"SDX\") ~ 'X(6[0-9]|7[0-9]|8[0-4])') x_selfharm_claims,
  count(DISTINCT (\"PSTV01\"::bigint)::text) FILTER (WHERE upper(\"FKL15A\") ~ '^X(6[0-9]|7[0-9]|8[0-4])' OR upper(\"FKL16\") ~ '^X(6[0-9]|7[0-9]|8[0-4])' OR upper(\"SDX\") ~ 'X(6[0-9]|7[0-9]|8[0-4])') x_selfharm_pts,
  count(*) FILTER (WHERE upper(\"FKL15A\") ~ '^R458' OR upper(\"FKL16\") ~ '^R458' OR upper(\"SDX\") ~ 'R458') r4581_ideation_claims
  FROM reguler.fkrtl WHERE year BETWEEN 2015 AND 2024")

## ---- PILLAR B: FKTP ---------------------------------------------------------
lg("B FKTP")
A$fktp_dx <- q("SELECT grank, count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKTP' GROUP BY grank ORDER BY wt DESC") |>
  mutate(grp=gfac(grank))
A$fktp_year <- q("SELECT yr, count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKTP' GROUP BY yr ORDER BY yr")
ptc <- pt |> mutate(grpc=case_when(any_fktp & any_fkrtl~"FKTP + FKRTL", any_fktp & !any_fkrtl~"FKTP saja",
                                   !any_fktp & any_fkrtl~"FKRTL saja", TRUE~"Lainnya"))
A$coverage <- ptc |> count(grpc, wt=w, name="wt") |> left_join(count(ptc, grpc, name="raw"), by="grpc") |>
  mutate(pct=round(100*wt/sum(wt),1)) |> arrange(desc(wt))

## ---- PILLAR C: FKRTL setting / LOS / severity ------------------------------
lg("C FKRTL")
A$util_year <- q("SELECT yr, lvl, count(*) raw_visits, round(sum(w)) wt_visits FROM mh GROUP BY yr,lvl ORDER BY yr,lvl") |>
  mutate(level=recode(lvl, fktp="FKTP (Primer)", fkrtl_out="FKRTL Rawat Jalan", fkrtl_inp="FKRTL Rawat Inap"))
A$los <- q("SELECT grank, count(*) n_inp, round(avg(los)::numeric,1) mean_los,
  percentile_cont(0.5) WITHIN GROUP (ORDER BY los) median_los,
  percentile_cont(0.25) WITHIN GROUP (ORDER BY los) q1, percentile_cont(0.75) WITHIN GROUP (ORDER BY los) q3
  FROM (SELECT grank,(dis-d) los FROM mh WHERE lvl='fkrtl_inp' AND dep_strict AND dis IS NOT NULL AND d IS NOT NULL
        AND (dis-d) BETWEEN 0 AND 365) z GROUP BY grank ORDER BY grank") |>
  mutate(grp=gfac(grank))
A$los_class <- q("SELECT kelas_rs, count(*) n_inp, round(avg(los)::numeric,1) mean_los,
  percentile_cont(0.5) WITHIN GROUP (ORDER BY los) median_los
  FROM (SELECT CASE WHEN htype=18 THEN 'RS Khusus Jiwa (RSJ)'
      WHEN htype IN (1,5,9) THEN 'RS Kelas A' WHEN htype IN (2,6,10) THEN 'RS Kelas B'
      WHEN htype IN (3,7,11) THEN 'RS Kelas C' WHEN htype IN (4,8,12) THEN 'RS Kelas D'
      WHEN htype=25 THEN 'Klinik' ELSE 'RS Lain' END kelas_rs,
      (dis-d) los FROM mh WHERE lvl='fkrtl_inp' AND dep_strict AND dis IS NOT NULL AND d IS NOT NULL AND (dis-d) BETWEEN 0 AND 365) z
  GROUP BY kelas_rs ORDER BY n_inp DESC")
## FKL23 (INA-CBG severity): 2 = mild (I), 3 = moderate (II), 4 = severe (III); 1 is an outpatient label, 9 unspecified.
## (The 5 Sep 2026 run used IN (1,2,3) with 1/2/3 = mild/moderate/severe, which dropped code 4 and mislabelled code 2 and 3.)
A$severity_inp <- q("SELECT sev, count(*) raw, round(sum(w)) wt FROM mh
  WHERE lvl='fkrtl_inp' AND dep_strict AND sev IN (2,3,4) GROUP BY sev ORDER BY sev") |>
  mutate(sev_lab=recode(sev,`2`="Ringan (kode 2)",`3`="Sedang (kode 3)",`4`="Berat (kode 4)"),
    pct=round(100*raw/sum(raw),1))
A$severity_other <- q("SELECT count(*) n FROM mh WHERE lvl='fkrtl_inp' AND dep_strict AND (sev IS NULL OR sev NOT IN (2,3,4))")
A$setting_split <- q("SELECT CASE WHEN lvl='fkrtl_inp' THEN 'Rawat Inap (RITL)' ELSE 'Rawat Jalan (RJTL)' END setting,
  count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKRTL' GROUP BY 1 ORDER BY wt DESC")
A$ownership <- q("SELECT CASE WHEN own=9 THEN 'Swasta' WHEN own BETWEEN 1 AND 8 THEN 'Publik' ELSE 'Lainnya' END owner,
  count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKRTL' GROUP BY 1 ORDER BY wt DESC")
A$emergency_year <- q("SELECT yr, count(*) FILTER(WHERE poli IN (7,14)) raw_igd, count(*) tot_fkrtl,
   round(sum(w) FILTER(WHERE poli IN (7,14))) wt_igd FROM mh WHERE src='FKRTL' GROUP BY yr ORDER BY yr") |>
  mutate(pct_igd=round(100*raw_igd/tot_fkrtl,1))

## ---- PILLAR D: referral & connectivity -------------------------------------
lg("D referral")
A$referral_rate_year <- q("SELECT year::int yr,
   round(100.0*count(*) FILTER(WHERE \"FKP02\" IS NOT NULL AND trim(\"FKP02\")<>'')/count(*),1) pct_via_fktp
   FROM deprtl WHERE year BETWEEN 2015 AND 2024 GROUP BY yr ORDER BY yr")
A$referrer_type <- q("SELECT \"FKL28\"::int code, count(*) raw FROM deprtl
   WHERE year BETWEEN 2015 AND 2024 AND \"FKL28\" IS NOT NULL AND \"FKL28\"<>98 GROUP BY 1 ORDER BY raw DESC") |>
  mutate(perujuk=recode(code,`1`="Puskesmas",`2`="Rumah Sakit",`3`="Klinik Pratama",`4`="Dokter Umum",
    `5`="Klinik Utama",`6`="Apotik",`7`="Dokter Gigi",`8`="Laboratorium",`9`="Pemerintah", .default="Lainnya"),
    pct=round(100*raw/sum(raw),1))
A$referral_geo <- q("SELECT
   count(*) FILTER(WHERE \"FKL05\"=\"FKL25\" AND \"FKL06\"=\"FKL26\") same_kab,
   count(*) FILTER(WHERE \"FKL05\"=\"FKL25\" AND \"FKL06\"<>\"FKL26\") cross_kab,
   count(*) FILTER(WHERE \"FKL05\"<>\"FKL25\") cross_prov, count(*) tot
   FROM deprtl WHERE year BETWEEN 2015 AND 2024 AND \"FKL25\" IS NOT NULL AND \"FKL25\"<>98")

## ---- PILLAR E: member <-> facility geography -------------------------------
lg("E member-faskes geo")
A$mf_geo <- q("SELECT count(*) tot,
   round(100.0*count(*) FILTER(WHERE \"PSTV09\"=\"PSTV13\")/count(*),1) same_prov,
   round(100.0*count(*) FILTER(WHERE \"PSTV10\"=\"PSTV14\")/count(*),1) same_kab
   FROM reguler.member m JOIN mhpid p ON (m.\"PSTV01\"::bigint)::text=p.pid
   WHERE \"PSTV09\" IS NOT NULL AND \"PSTV13\" IS NOT NULL")
A$mf_geo_prov <- q("SELECT \"PSTV09\"::int prov, count(*) members,
   round(100.0*count(*) FILTER(WHERE \"PSTV10\"=\"PSTV14\")/count(*),1) pct_same_kab
   FROM reguler.member m JOIN mhpid p ON (m.\"PSTV01\"::bigint)::text=p.pid
   WHERE \"PSTV09\" IS NOT NULL AND \"PSTV13\" IS NOT NULL GROUP BY 1 HAVING count(*)>=50")

## ---- PILLAR F: process / outcome / mortality -------------------------------
lg("F outcome/mortality")
A$mort_inhosp <- q("SELECT yr, count(*) raw_deaths, round(sum(w)) wt_deaths FROM mh
  WHERE src='FKRTL' AND fkl14=3 GROUP BY yr ORDER BY yr")
A$mort_overall <- list(n_pts=nrow(pt), deaths_pstv18=sum(!is.na(pt$dyear)),
  deaths_pstv18_wt=round(sum(pt$w[!is.na(pt$dyear)])),
  crude_pct=round(100*sum(!is.na(pt$dyear))/nrow(pt),2))
A$cfr_inp <- q("SELECT count(*) n_inp, count(*) FILTER(WHERE fkl14=3) n_death,
  round(100.0*count(*) FILTER(WHERE fkl14=3)/count(*),3) cfr_pct FROM mh WHERE lvl='fkrtl_inp' AND dep_strict")

## ---- PILLAR G: comorbidity (FKL15A + SDX) ----------------------------------
lg("G comorbidity")
N_DEP <- nrow(pt); A$n_dep_pts <- N_DEP
## Conditions are scanned in deprtl (hospital claims), so the share denominator is the patients that have such claims.
N_HOSP <- as.numeric(q("SELECT count(DISTINCT pid) n FROM mhpid JOIN (SELECT DISTINCT (\"PSTV01\"::bigint)::text pid FROM deprtl) d USING (pid)")$n)
A$n_hosp_pts <- N_HOSP
cmd <- function(rx) sprintf("count(DISTINCT CASE WHEN dx ~ '^%1$s' OR sdx ~ '(^|[^A-Z])%1$s' THEN pid END)", rx)
A$comorbid <- q(sprintf("SELECT %s ht, %s dm, %s ihd, %s stroke, %s substance, %s psychotic, %s bipolar, %s slp
  FROM (SELECT (f.\"PSTV01\"::bigint)::text pid, upper(f.\"FKL15A\") dx, upper(f.\"SDX\") sdx FROM deprtl f
        WHERE f.year BETWEEN 2015 AND 2024) f JOIN mhpid p USING (pid)",
   cmd('I1[0-5]'),cmd('E1[0-4]'),cmd('I2[0-5]'),cmd('I6'),cmd('F1[0-9]'),cmd('F2[0-9]'),cmd('F3[01]'),cmd('G47'))) |>
  tidyr::pivot_longer(everything(), names_to="key", values_to="n_pts") |>
  mutate(komorbid=recode(key, ht="Hipertensi (I10-15)", dm="Diabetes (E10-14)",
    ihd="Penyakit Jantung Iskemik (I20-25)", stroke="Stroke (I60-69)",
    substance="Gangguan Zat/Alkohol (F10-19)", psychotic="Psikosis/Skizofrenia (F20-29)",
    bipolar="Bipolar/Mania (F30-31)", slp="Gangguan Tidur (G47)"),
    n_pts=as.numeric(n_pts), pct=round(100*n_pts/N_HOSP,1)) |> arrange(desc(n_pts)) |> select(komorbid,n_pts,pct)
## Each term is COALESCEd to 0: a claim whose FKL15A and SDX are both empty gives NULL for a condition, and a NULL term made the whole
## sum NULL, which the CASE below filed under '3+' (impossible counts in the 5 Sep 2026 edition).
A$comorbid_count <- q("WITH c AS (
  SELECT (f.\"PSTV01\"::bigint)::text pid,
   coalesce(max((f.\"FKL15A\" ~ '^I1[0-5]' OR f.\"SDX\" ~ '(^|[^A-Z])I1[0-5]')::int),0)+
   coalesce(max((f.\"FKL15A\" ~ '^E1[0-4]' OR f.\"SDX\" ~ '(^|[^A-Z])E1[0-4]')::int),0)+
   coalesce(max((f.\"FKL15A\" ~ '^I2[0-5]' OR f.\"SDX\" ~ '(^|[^A-Z])I2[0-5]')::int),0)+
   coalesce(max((f.\"FKL15A\" ~ '^F1[0-9]' OR f.\"SDX\" ~ '(^|[^A-Z])F1[0-9]')::int),0)+
   coalesce(max((f.\"FKL15A\" ~ '^G47' OR f.\"SDX\" ~ '(^|[^A-Z])G47')::int),0) ncc
  FROM deprtl f JOIN mhpid p ON (f.\"PSTV01\"::bigint)::text=p.pid
  WHERE f.year BETWEEN 2015 AND 2024 GROUP BY 1)
  SELECT CASE WHEN ncc=0 THEN '0' WHEN ncc=1 THEN '1' WHEN ncc=2 THEN '2' ELSE '3+' END n_komorbid,
   count(*) n_pts FROM c GROUP BY 1 ORDER BY 1") |>
  mutate(n_pts=as.numeric(n_pts), pct=round(100*n_pts/sum(n_pts),1))
## depression <-> anxiety co-occurrence (mental-mental, G4)
A$dep_anx_overlap <- q("WITH f AS (SELECT (f.\"PSTV01\"::bigint)::text pid,
    max((upper(f.\"FKL15A\") ~ '^F3[23]' OR upper(f.\"FKL16\") ~ '^F3[23]' OR upper(f.\"SDX\") ~ '(^|[^A-Z])F3[23]')::int) dep,
    max((upper(f.\"FKL15A\") ~ '^F4[01]' OR upper(f.\"FKL16\") ~ '^F4[01]' OR upper(f.\"SDX\") ~ '(^|[^A-Z])F4[01]')::int) anx
    FROM deprtl f WHERE f.year BETWEEN 2015 AND 2024 GROUP BY 1)
  SELECT count(*) FILTER (WHERE dep=1) n_dep, count(*) FILTER (WHERE anx=1) n_anx,
   count(*) FILTER (WHERE dep=1 AND anx=1) n_both FROM f")

## ---- PILLAR H: economics (FKL48) -------------------------------------------
lg("H economics (FKL48)")
A$cost_year <- q("SELECT yr, count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil_idr,
  round(avg(cost)) mean_cost, percentile_cont(0.5) WITHIN GROUP (ORDER BY cost) median_cost
  FROM mh WHERE src='FKRTL' AND cost IS NOT NULL AND dep_strict GROUP BY yr ORDER BY yr")
A$cost_setting <- q("SELECT CASE WHEN lvl='fkrtl_inp' THEN 'Rawat inap mental'
   WHEN psy THEN 'Rawat jalan spesialis jiwa' ELSE 'Rawat jalan mental (umum)' END kategori,
   count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil_idr, round(avg(cost)) mean_cost
   FROM mh WHERE src='FKRTL' AND cost IS NOT NULL AND dep_strict GROUP BY 1 ORDER BY total_bil_idr DESC")
A$cbg_top <- q("SELECT cbg, count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil_idr, round(avg(cost)) mean_cost
  FROM mh WHERE src='FKRTL' AND cost IS NOT NULL AND dep_strict AND cbg IS NOT NULL AND cbg<>'' GROUP BY cbg ORDER BY total_bil_idr DESC LIMIT 15")
A$cost_group <- q("SELECT grank, count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil_idr, round(avg(cost)) mean_cost
  FROM mh WHERE src='FKRTL' AND cost IS NOT NULL AND dep_strict GROUP BY grank ORDER BY total_bil_idr DESC") |>
  mutate(grp=gfac(grank))
pcost <- q("SELECT pid, sum(cost*1.0) c, max(w) w FROM mh WHERE src='FKRTL' AND cost IS NOT NULL AND dep_strict GROUP BY pid")
pc <- pcost |> filter(!is.na(c) & c>0) |> arrange(desc(c)) |>
  mutate(wc=c*w, cum=cumsum(wc)/sum(wc), cump=cumsum(w)/sum(w))
A$pareto <- data.frame(top_pct=c(1,5,10,20),
  spend_share=sapply(c(.01,.05,.10,.20), function(p) round(100*pc$cum[which(pc$cump>=p)[1]],1)))
A$cost_total_bil <- round(sum(pc$wc)/1e9,2)

## ===========================================================================
## Table 1 - sample characteristics (FKTP / FKRTL / Overall / General Pop) ====
## ===========================================================================
lg("Table 1 + General Pop genm")
ex("DROP TABLE IF EXISTS genm")
ex("CREATE TEMP TABLE genm AS SELECT DISTINCT ON ((\"PSTV01\"::bigint)::text) (\"PSTV01\"::bigint)::text pid,
   \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov,
   (2024 - EXTRACT(YEAR FROM \"PSTV03\"::date))::int age
   FROM reguler.member ORDER BY (\"PSTV01\"::bigint)::text, member_year DESC NULLS LAST")
ex("ANALYZE genm")
gen <- q("SELECT chr, level, round(100.0*sum(w)/sum(sum(w)) OVER (PARTITION BY chr),1) pct, count(*) n FROM (
    SELECT w,'Jenis Kelamin' chr, CASE sex WHEN 1 THEN 'Laki-laki' WHEN 2 THEN 'Perempuan' END level FROM genm WHERE sex IN (1,2)
    UNION ALL SELECT w,'Kelompok Usia', CASE WHEN age<18 THEN '<18' WHEN age<30 THEN '18-29' WHEN age<45 THEN '30-44' WHEN age<60 THEN '45-59' ELSE '>=60' END FROM genm WHERE age BETWEEN 0 AND 110
    UNION ALL SELECT w,'Segmentasi (Membership)', CASE seg WHEN 1 THEN 'Bukan Pekerja' WHEN 2 THEN 'PBI APBN' WHEN 3 THEN 'PBI APBD' WHEN 4 THEN 'PBPU (Mandiri)' WHEN 5 THEN 'PPU' END FROM genm WHERE seg IN (1,2,3,4,5)
    UNION ALL SELECT w,'Kelas Rawat', CASE kelas WHEN 1 THEN 'Kelas I' WHEN 2 THEN 'Kelas II' WHEN 3 THEN 'Kelas III' END FROM genm WHERE kelas IN (1,2,3)
    UNION ALL SELECT w,'Pulau', CASE WHEN prov BETWEEN 11 AND 21 THEN 'Sumatera' WHEN prov BETWEEN 31 AND 36 THEN 'Jawa'
       WHEN prov BETWEEN 51 AND 53 THEN 'Bali-Nusra' WHEN prov BETWEEN 61 AND 65 THEN 'Kalimantan'
       WHEN prov BETWEEN 71 AND 76 THEN 'Sulawesi' WHEN prov>=81 THEN 'Maluku-Papua' END FROM genm WHERE prov IS NOT NULL
  ) z WHERE level IS NOT NULL GROUP BY chr, level")
A$genpop_dist <- gen |> rename(char=chr)
gp_n <- q("SELECT count(*) raw, round(sum(w)) wt FROM genm")
pt$island <- coalesce(prov_lu$island[match(pt$prov,prov_lu$prov)],"Tidak diketahui")
wdist <- function(df,var,lab){
  df |> filter(!is.na(.data[[var]]) & !.data[[var]] %in% c("Missing","Tidak diketahui")) |>
    count(level=as.character(.data[[var]]), wt=w, name="n") |>
    mutate(pct=round(100*n/sum(n),1), char=lab) |> select(char,level,pct) }
col_long <- function(df, with_grp){
  out <- bind_rows(wdist(df,"sex_lab","Jenis Kelamin"), wdist(df,"age_kat","Kelompok Usia"),
    wdist(df,"seg_lab","Segmentasi (Membership)"), wdist(df,"kelas_lab","Kelas Rawat"),
    wdist(df,"island","Pulau"))
  if(with_grp) out <- bind_rows(out, wdist(df,"grp","Kelompok Diagnostik"))
  out }
char_order <- c("Jenis Kelamin","Kelompok Usia","Segmentasi (Membership)","Kelas Rawat","Pulau","Kelompok Diagnostik")
o  <- col_long(pt,TRUE)    |> rename(Overall=pct)
ff <- col_long(filter(pt,any_fktp),TRUE)  |> rename(FKTP=pct)
fr <- col_long(filter(pt,any_fkrtl),TRUE) |> rename(FKRTL=pct)
gp <- gen |> transmute(char=chr, level, GeneralPop=pct)
A$table1 <- ff |> full_join(fr,by=c("char","level")) |> full_join(o,by=c("char","level")) |>
  full_join(gp,by=c("char","level")) |>
  mutate(char=factor(char,levels=char_order)) |> arrange(char, desc(Overall)) |>
  select(char,level,FKTP,FKRTL,Overall,GeneralPop)
A$table1_n <- data.frame(kolom=c("FKTP","FKRTL","Overall","GeneralPop"),
  wt=c(round(sum(pt$w[pt$any_fktp])), round(sum(pt$w[pt$any_fkrtl])), round(sum(pt$w)), as.numeric(gp_n$wt)),
  raw=c(sum(pt$any_fktp), sum(pt$any_fkrtl), nrow(pt), as.numeric(gp_n$raw)))

## ===========================================================================
## Pillar I - equity & representation vs general pop + treatment-gap =========
## TIER-2: served-rate = DETECTION/ACCESS gradient, not burden. Equity read as
## ACCESS inequity (who reaches diagnosis+care), not who is sicker.
## ===========================================================================
lg("I equity + treatment gap")
A$genpop_prov <- q("SELECT prov, count(*) raw, round(sum(w)) wt FROM genm WHERE prov IS NOT NULL GROUP BY prov")
A$genpop_seg  <- q("SELECT seg, count(*) raw, round(sum(w)) wt FROM genm WHERE seg IN (1,2,3,4,5) GROUP BY seg")
A$served_rate_prov <- A$geo_prov |> select(prov, prov_name, island, dep_wt=wt_pts) |>
  left_join(A$genpop_prov |> select(prov, genpop_wt=wt), by="prov") |>
  filter(!is.na(genpop_wt) & genpop_wt>0 & !is.na(prov_name)) |>
  mutate(rate_per100k=round(dep_wt/genpop_wt*1e5,0)) |> arrange(desc(rate_per100k))
seg_lab_map <- c(`1`="Bukan Pekerja",`2`="PBI APBN",`3`="PBI APBD",`4`="PBPU (Mandiri)",`5`="PPU")
dep_seg <- pt |> filter(seg %in% 1:5) |> count(seg, wt=w, name="dep_wt")
A$ses_gradient <- dep_seg |> left_join(A$genpop_seg |> select(seg, genpop_wt=wt), by="seg") |>
  mutate(segmen=seg_lab_map[as.character(seg)],
         pbi=ifelse(seg %in% c(2,3),"PBI (disubsidi)","Non-PBI"),
         rate_per1000=round(dep_wt/genpop_wt*1000,2)) |> arrange(desc(rate_per1000))
A$repr_index <- A$table1 |> filter(!is.na(GeneralPop) & GeneralPop>0) |>
  mutate(repr=round(Overall/GeneralPop,2)) |> select(char,level,Overall,GeneralPop,repr)
A$served_rate_island <- A$served_rate_prov |> group_by(island) |>
  summarise(dep_wt=sum(dep_wt), genpop_wt=sum(genpop_wt), .groups="drop") |>
  mutate(rate_per100k=round(dep_wt/genpop_wt*1e5,0)) |> arrange(desc(rate_per100k))
## DJSN member denominators per year (national), for served-per-100k
denom <- data.frame(yr=2015:2024,
  jkn=c(156.79,171.94,187.98,208.05,224.15,222.46,235.72,248.77,267.31,277.86)*1e6)
## TREATMENT GAP triangulation: served-per-100k vs external approximate benchmarks
## (Riskesdas 2018 >=15y: depression ~6.1% ; mental-emotional/SRQ-20 ~9.8%). Labelled
## EXTERNAL/APPROXIMATE; exact claims x GBD-DALY x Riskesdas triangulation = future step.
served24 <- A$prev_year_total$wt_pts[A$prev_year_total$yr==2024]
served24_100k <- round(served24 / denom$jkn[denom$yr==2024] * 1e5)
A$treatment_gap <- data.frame(
  benchmark = c("Terlayani JKN 2024 (CMD, per 100k)",
                "Riskesdas 2018: depresi (per 100k, >=15 th)",
                "Riskesdas 2018: gangguan mental emosional / SRQ-20 (per 100k, >=15 th)"),
  per100k   = c(served24_100k, 6100, 9800),
  note      = c("served (numerator klaim JKN)", "benchmark eksternal (approx)", "benchmark eksternal (approx)"))
A$gap_ratio_depr <- round(6100 / served24_100k, 1)
A$gap_ratio_mee  <- round(9800 / served24_100k, 1)

## ---- save A$pt LAST (after island col + all derived cols) ------------------
A$pt <- pt
saveRDS(A, file.path(OUT,"data","frozen","depression_anxiety_jkn_aggregates.rds"))
lg("SAVED bundle. DONE.")
dbDisconnect(con)
cat("\n== HEADLINES ==\n")
print(A$cohort_flow); print(A$strata_patient)
cat("served 2024 (wt):", served24, " per100k:", served24_100k, "\n")
cat("treatment gap (depr ratio, mee ratio):", A$gap_ratio_depr, A$gap_ratio_mee, "\n")
cat("specialist summary:\n"); print(A$specialist_summary)
cat("repeat/continuity:\n"); print(A$repeat_summary); print(A$continuity); print(A$retention_summary)
cat("FUH:\n"); print(A$fuh)
cat("self-harm:\n"); print(A$selfharm)
cat("care setting mix:\n"); print(A$care_setting_mix)
cat("cost total (miliar FKL48):", A$cost_total_bil, "\n"); print(A$cost_year[A$cost_year$yr==2024,])
cat("subtype:\n"); print(A$subtype_dist); print(A$pareto)
cat("dep/anx overlap:\n"); print(A$dep_anx_overlap)
cat("DONE\n")
