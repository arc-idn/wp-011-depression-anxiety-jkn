## ==========================================================================
## MNT-B-05  Comorbidity (Tables 34 and 35) from raw hospital claims.
##
## Why this file exists: the engine counted the five conditions of Table 35 inside PostgreSQL. A patient whose diagnosis
## fields were empty gave a NULL term, the sum of the five terms became NULL, and the CASE that bins the sum filed that
## patient under "3+" (the 5 Sep 2026 edition shows 925 patients there although the five conditions are recorded only 7,503
## times in Table 34, which allows at most 724). A missing field is not a diagnosis: here it counts as "no hit".
## The engine also divided the Table 34 shares by all 14,150 cohort patients although conditions were scanned only in the
## 11,683 patients that have hospital claims; the denominator here is the patients with a hospital claim.
##
## Input: the hospital claims of the case patients written by R/00_extract.R (columns pid, fkl15a, sdx).
## Definition (same as the engine): a claim hits a condition when its main diagnosis FKL15A starts with the ICD-10 code or its
## secondary-diagnosis text SDX contains the code at a word start (both upper-cased, as in the engine's per-condition query;
## the engine's count query did not upper-case, a difference that matters only for lower-case source text). A patient carries a
## condition when any hospital claim 2015-2024 hits it. Table 34 lists eight conditions; Table 35 counts the first five of them
## (hypertension, diabetes, ischaemic heart disease, substance use, sleep disorder), as the engine did.
## Output: list(comorbid = Table 34, comorbid_count = Table 35, n_hosp = patients with a hospital claim).
## ==========================================================================
COMORB <- data.frame(
  rx       = c("I1[0-5]", "E1[0-4]", "I2[0-5]", "I6", "F1[0-9]", "F2[0-9]", "F3[01]", "G47"),
  komorbid = c("Hipertensi (I10-15)", "Diabetes (E10-14)", "Penyakit Jantung Iskemik (I20-25)", "Stroke (I60-69)",
               "Gangguan Zat/Alkohol (F10-19)", "Psikosis/Skizofrenia (F20-29)", "Bipolar/Mania (F30-31)",
               "Gangguan Tidur (G47)"),
  counted  = c(TRUE, TRUE, TRUE, FALSE, TRUE, FALSE, FALSE, TRUE),
  stringsAsFactors = FALSE)

comorbidity_from_claims <- function(cl) {
  dx <- toupper(cl$fkl15a); sdx <- toupper(cl$sdx)
  ## claim-by-condition hits; grepl() on a missing value is FALSE, which is the "missing is not a diagnosis" rule
  hit <- vapply(COMORB$rx, function(rx) grepl(paste0("^", rx), dx, perl = TRUE) |
                                         grepl(paste0("(^|[^A-Z])", rx), sdx, perl = TRUE), logical(nrow(cl)))
  pat <- rowsum(hit * 1L, cl$pid) > 0                       # patient-by-condition
  n_hosp <- nrow(pat)
  per <- data.frame(komorbid = COMORB$komorbid, n_pts = as.numeric(colSums(pat)), stringsAsFactors = FALSE)
  per$pct <- round(100 * per$n_pts / n_hosp, 1)
  per <- per[order(-per$n_pts), ]; rownames(per) <- NULL    # order() is stable: ties keep the engine's condition order
  ncc <- rowSums(pat[, COMORB$counted, drop = FALSE])
  bin <- ifelse(ncc >= 3, "3+", as.character(ncc))
  cnt <- data.frame(n_komorbid = c("0", "1", "2", "3+"), stringsAsFactors = FALSE)
  cnt$n_pts <- as.numeric(vapply(cnt$n_komorbid, function(b) sum(bin == b), numeric(1)))
  cnt$pct   <- round(100 * cnt$n_pts / sum(cnt$n_pts), 1)
  ## identity that the engine's table broke: the count table cannot hold more condition records than Table 34 does
  stopifnot(sum(ncc) == sum(per$n_pts[match(COMORB$komorbid[COMORB$counted], per$komorbid)]))
  list(comorbid = per, comorbid_count = cnt, n_hosp = n_hosp)
}
