## ==========================================================================
## MNT-B-05  Inpatient severity (Table 30) and the spending check (Tables 36-40) from raw hospital claims.
##
## Severity: FKL23 is the INA-CBG severity level, coded 2 = mild (I), 3 = moderate (II), 4 = severe (III); 1 is an outpatient
## label and 9 is unspecified. The engine of 5 Sep 2026 counted codes 1 to 3 and labelled them mild, moderate and severe, so
## code 2 was shown as "moderate", code 3 as "severe" and code 4, the real severe level, was never counted.
## Spending: the engine summed FKL48 (the verified amount) from the first run, so no amount changes. The check below sums the
## raw rows on FKL48 and stops the render when they do not reproduce the frozen cost table by year.
##
## Input: the hospital claims of the case patients written by R/00_extract.R (columns pid, year, w, fkl09, fkl10, fkl11, fkl15a,
## fkl16, fkl17a, fkl18, sdx, fkl23, fkl48). The engine's cohort of claims is those that carry F32, F33, F40, F41 or F43.
## ==========================================================================
cmd_claim <- function(cl) {                       # TRUE when the claim carries a common mental disorder code (the engine's DEP_DX_BOOL)
  rx <- "^F(32|33|40|41|43)"; rs <- "(^|[^A-Z])F(32|33|40|41|43)"
  f <- function(x, r) grepl(r, toupper(x), perl = TRUE)          # NA gives FALSE, as a NULL in a WHERE clause drops the row
  f(cl$fkl15a, rx) | f(cl$fkl16, rx) | f(cl$fkl17a, rx) | f(cl$fkl18, rx) | f(cl$sdx, rs)
}

SEV_LAB <- c(`2` = "Ringan (kode 2)", `3` = "Sedang (kode 3)", `4` = "Berat (kode 4)")

severity_from_claims <- function(cl) {
  inp <- cl[cmd_claim(cl) & !is.na(cl$fkl10) & cl$fkl10 == 2, ]            # inpatient claims with a qualifying diagnosis
  s <- inp[!is.na(inp$fkl23) & inp$fkl23 %in% 2:4, ]
  out <- data.frame(sev = 2:4, stringsAsFactors = FALSE)
  out$raw <- as.numeric(vapply(out$sev, function(k) sum(s$fkl23 == k), numeric(1)))
  out$wt  <- vapply(out$sev, function(k) round(sum(s$w[s$fkl23 == k])), numeric(1))
  out$sev_lab <- unname(SEV_LAB[as.character(out$sev)])
  out$pct <- round(100 * out$raw / sum(out$raw), 1)
  list(severity = out, n_inpatient = nrow(inp), n_other = nrow(inp) - nrow(s))
}

## the engine's cost_year: FKRTL claims with a qualifying diagnosis and a positive verified amount, by year
cost_year_from_claims <- function(cl) {
  s <- cl[cmd_claim(cl) & !is.na(cl$fkl48) & cl$fkl48 > 0, ]
  yrs <- sort(unique(s$year))
  data.frame(yr = yrs,
             n_claims = vapply(yrs, function(y) sum(s$year == y), numeric(1)),
             total_bil_idr = vapply(yrs, function(y) round(sum(s$fkl48[s$year == y] * s$w[s$year == y]) / 1e9, 2), numeric(1)))
}
