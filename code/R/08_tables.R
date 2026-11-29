# Step 8. Tables of the paper, one function per table. Each writes the data it shows to outputs/tables/<name>.csv (and the workbook) through gx() of R/04_house.R and
# returns the pipe table that its chunk in the text prints. The title of each table is its caption in the text. The file names T01 to T47 are the table numbers of the
# edition before, so the companion files can be compared one to one. Reads the objects of R/03_load.R and R/06_numbers.R.

# Table 1. Anchor gate structure and result. Reads GATE; writes outputs/tables/T01_gate.csv.
t_gate_summary <- function() {
  gs <- data.frame(
    Block = c("Sample integrity, fit set","Sample integrity, held-out set",
              "Province-coding assertions","Weight-projection diagnostic"),
    Checks = c(GATE$n_fit, GATE$n_holdout, nrow(GATE$assertions), nrow(GATE$projection)),
    Passed = c(GATE$n_fit_pass, GATE$n_holdout_pass, sum(GATE$assertions$pass), NA),
    Gated  = c("Yes, tolerance zero","Yes, tolerance zero","Yes, exact booleans","No, reported only"))
  gx(gs, "T01_gate")
}

# Table 2. Two readings of one published table, and which one the publication used. Reads values typed in this chunk; writes
# outputs/tables/T02_reading.csv.
t_reading <- function() {
  rc <- data.frame(
    Segment = T2$Segment, `Raw sample count` = T2$raw, `Weighted, rescaled` = T2$weighted, `Published in Table 5` = T2$weighted, check.names = FALSE)
  rc$`Raw share (%)` <- round(100*rc$`Raw sample count`/sum(rc$`Raw sample count`),2)
  rc$`Weighted share (%)` <- round(100*rc$`Weighted, rescaled`/sum(rc$`Weighted, rescaled`),2)
  gx(rc, "T02_reading")
}

# Table 3. The held-out anchors, none of which informed the reading. Reads GATE; writes outputs/tables/T03_holdout.csv.
t_holdout <- function() {
  hd <- GATE$anchors |> filter(role=="holdout") |>
    transmute(Anchor=anchor_id, Table=table, `Printed page`=printed_page, Quantity=what,
              Published=published, Reproduced=reproduced, Gap=abs_diff)
  gx(hd, "T03_holdout")
}

# Table 4. Corruption probe, raw reading substituted for weighted. Reads PROBE; writes outputs/tables/T04_probe.csv.
t_probe <- function() {
  pb <- PROBE$anchors |> mutate(outcome=ifelse(pass,"accepted","rejected")) |>
    count(outcome, name="Anchors") |> rename(Outcome=outcome)
  pb$`What this shows` <- ifelse(pb$Outcome=="accepted",
    "Genuinely raw in the publication, so unchanged by the corruption",
    "Weighted in the publication, so the raw reading misses them")
  gx(pb, "T04_probe")
}

# Table 5. Province-coding assertions, exact booleans. Reads GATE; writes outputs/tables/T05_assertions.csv.
t_assertions <- function() {
  as1 <- GATE$assertions |> transmute(ID=id, Assertion=assertion, Evidence=evidence,
          Holds=ifelse(pass,"yes","no"))
  gx(as1, "T05_assertions")
}

# Table 6. The province-definition mismatch between numerator and denominator. Reads values typed in this chunk; writes
# outputs/tables/T06_prov_mismatch.csv.
t_prov_mismatch <- function() {
  pm <- data.frame(
    Measure = c("Patients in the cohort",
                "Patients whose max-of-claims province differs from their member-record province",
                "Share of the cohort (%)",
                "Largest single disagreement pair, across the whole sample data",
                "Second largest pair, across the whole sample data",
                "Papua Barat served rate per 100,000, using the province of the claims",
                "Papua Barat served rate per 100,000, using the member-record province",
                "Largest provincial numerator change with the member-record province (%)"),
    Value = c(f(cf$analytic_cohort, 0), as.character(PM$n), sprintf("%.2f", PM$pct), sprintf("code 91 to 94, %s patients", f(PM$pair1, 0)), sprintf("code 94 to 91, %s patients", f(PM$pair2, 0)),
              as.character(PM$pb_old), as.character(PM$pb_new), sprintf("%.1f, Gorontalo", PM$max_chg)))
  gx(pm, "T06_prov_mismatch")
}

# Table 7. Weighted projection against published provincial membership, 2019. Reads GATE; writes
# outputs/tables/T07_projection.csv.
t_projection <- function() {
  pj <- GATE$projection
  pjs <- data.frame(
    Measure = c("Provinces compared","Median ratio of projected to published","Lowest ratio","Highest ratio",
                "Provinces within 15 per cent","Provinces projecting more than published"),
    Value = c(nrow(pj), round(median(pj$ratio),3),
              sprintf("%.3f", min(pj$ratio)), sprintf("%.3f", max(pj$ratio)),
              sum(abs(pj$ratio-1) <= .15), sum(pj$ratio > 1)))
  gx(pjs, "T07_projection")
}

# Table 8. The twelve provinces where projection and publication disagree most. Reads GATE; writes
# outputs/tables/T08_projection_detail.csv.
t_projection_detail <- function() {
  pjd <- GATE$projection |> arrange(desc(abs(ratio-1))) |> head(12) |>
    transmute(`Province code`=prov, Quantity=what, `Published 2019`=published,
              `Projected from sample`=projected, Ratio=ratio)
  gx(pjd, "T08_projection_detail")
}

# Table 9. Cohort assembly, unit is unique sampled people. Reads cf; writes outputs/tables/T09_cohort.csv.
t_cohort_flow <- function() {
  flow <- data.frame(
    Step = c("Sampled members, all years",
             "Members with at least one hospital claim",
             "Hospital patients with a common mental disorder diagnosis",
             "Of whom, diagnosis in the primary position only",
             "Patients with a common mental disorder diagnosis at primary care",
             "Analytic cohort, union of the routes above"),
    `Sampled people` = c(cf$member_cohort, cf$any_fkrtl_claim, cf$dep_dx_pts, cf$dep_primary_pts,
                         cf$fktp_dep_pts, cf$analytic_cohort), check.names=FALSE)
  flow$`Per cent of members` <- round(100*flow$`Sampled people`/cf$member_cohort, 3)
  gx(flow, "T09_cohort")
}

# Table 10. What the case definition excludes and how large each exclusion is. Reads A$excluded_codes, cf; writes
# outputs/tables/T10_excluded.csv.
t_excluded <- function() {
  ex <- data.frame(
    Group = c("Psychosis and schizophrenia (F20 to F29)","Bipolar and mania (F30, F31)",
              "Mental-health screening codes (Z)","Common mental disorder cohort, for comparison"),
    `Sampled patients` = c(A$excluded_codes$f2x_psychosis_pts, A$excluded_codes$f30_31_bipolar_pts,
                           A$excluded_codes$z_screen_pts, cf$analytic_cohort),
    `In this cohort` = c("No","No","No","Yes"), check.names=FALSE)
  gx(ex, "T10_excluded")
}

# Table 11. Diagnostic composition, highest-priority group per patient, unit is unique patients. Reads A$strata_patient; writes
# outputs/tables/T11_strata.csv.
t_strata <- function() {
  sp <- A$strata_patient |> trdf() |> transmute(`Diagnostic group`=grp, `Sampled patients`=raw,
          `Weighted patients`=weighted, `Share (%)`=pct_w)
  gx(sp, "T11_strata", dec = 1)
}

# Table 12. Specific diagnoses recorded, unit is claims. Reads A$subtype_dist; writes outputs/tables/T12_subtype.csv.
t_subtype <- function() {
  st <- A$subtype_dist |> trdf() |> transmute(`Diagnosis`=subtype, `Sampled claims`=raw,
          `Weighted claims`=wt, `Share of claims (%)`=pct)
  gx(st, "T12_subtype", dec = 1)
}

# Table 13. Depression and anxiety overlap within patients, unit is unique patients. Reads A$dep_anx_overlap; writes
# outputs/tables/T13_overlap.csv.
t_overlap <- function() {
  ov <- A$dep_anx_overlap
  ovt <- data.frame(
    Group = c("Patients with any depression code","Patients with any anxiety code",
              "Patients with both","Both, as a share of patients with either (%)"),
    Value = c(ov$n_dep, ov$n_anx, ov$n_both,
              round(100*ov$n_both/(ov$n_dep + ov$n_anx - ov$n_both),1)))
  gx(ovt, "T13_overlap", dec = 1)
}

# Table 14. Cohort characteristics against the general JKN population, weighted column percentages. Reads A$table1; writes
# outputs/tables/T14_table1.csv.
t_table1 <- function() {
  t1 <- A$table1 |> trdf(c("char","level")) |>
    rename(Characteristic=char, Level=level, `Primary care (%)`=FKTP, `Hospital (%)`=FKRTL,
           `All patients (%)`=Overall, `JKN members (%)`=GeneralPop)
  gx(t1, "T14_table1", dec = 1)
}

# Table 15. Served prevalence by year, unit is unique patients. Reads pv, DEN; writes outputs/tables/T15_prevalence.csv.
t_prev_table <- function() {
  pvt <- pv |> transmute(Year=yr, `Sampled patients`=raw_pts, `Weighted patients`=wt_pts,
          `JKN members`=DEN$jkn[match(yr,DEN$yr)], `Per 100,000`=rate)
  pvt$`Change on previous year (%)` <- c(NA, round(100*(pvt$`Per 100,000`[-1]/head(pvt$`Per 100,000`,-1)-1),1))
  gx(pvt, "T15_prevalence", dec = 1)
}

# Table 16. Served rate against community benchmarks, unit is per 100,000 people. Reads A$treatment_gap; writes
# outputs/tables/T16_gap.csv.
# The bundle stores these labels in Indonesian; translate them explicitly rather
# than leaving source strings in a presented table.
t_gap <- function() {
  GAP_EN <- c(
    "Terlayani JKN 2024 (CMD, per 100k)"="Served by JKN in 2024, common mental disorder",
    "Riskesdas 2018: depresi (per 100k, >=15 th)"="Riskesdas 2018 depression, age 15 and over",
    "Riskesdas 2018: gangguan mental emosional / SRQ-20 (per 100k, >=15 th)"="Riskesdas 2018 mental-emotional disorder, SRQ-20, age 15 and over",
    "served (numerator klaim JKN)"="Served, this study, claims numerator",
    "benchmark eksternal (approx)"="External community benchmark, approximate")
  gapc <- function(x){ h <- x %in% names(GAP_EN); x[h] <- unname(GAP_EN[x[h]]); x }
  tg <- A$treatment_gap |> transmute(Benchmark=gapc(benchmark), `Per 100,000`=per100k, Note=gapc(note))
  gx(tg, "T16_gap", dec = 0)
}

# Table 17. Psychiatric specialist share of hospital claims by year, unit is claims. Reads sy; writes
# outputs/tables/T17_specialist.csv.
t_spec_table <- function() {
  syt <- sy |> transmute(Year=yr, `Specialist claims`=raw_spec, `All hospital claims`=tot_fkrtl,
          `Weighted specialist`=wt_spec, `Weighted all`=wt_fkrtl, `Specialist share (%)`=pct_spec)
  gx(syt, "T17_specialist", dec = 1)
}

# Table 18. The pathway each patient actually used, unit is unique patients. Reads A$care_setting_mix; writes
# outputs/tables/T18_care_mix.csv.
t_care_mix <- function() {
  cm <- A$care_setting_mix |> trdf() |> transmute(`Care pathway`=care_path, `Sampled patients`=raw,
          `Weighted patients`=wt, `Share (%)`=pct) |> arrange(desc(`Share (%)`))
  gx(cm, "T18_care_mix", dec = 1)
}

# Table 19. Which levels of care each patient touched, unit is unique patients. Reads A$coverage; writes
# outputs/tables/T19_coverage.csv.
t_coverage <- function() {
  cv <- A$coverage |> trdf() |> transmute(`Levels used`=grpc, `Sampled patients`=raw,
          `Weighted patients`=wt, `Share (%)`=pct) |> arrange(desc(`Share (%)`))
  gx(cv, "T19_coverage", dec = 1)
}

# Table 20. Common mental disorder patients seen at primary care by year, unit is unique patients. Reads A$fktp_year; writes
# outputs/tables/T20_fktp_year.csv.
t_fktp_year <- function() {
  fy <- A$fktp_year |> mutate(rate=per100k(wt, yr)) |>
    transmute(Year=yr, `Sampled primary-care patients`=raw, Weighted=wt, `Per 100,000 members`=rate)
  gx(fy, "T20_fktp_year", dec = 1)
}

# Table 21. Diagnoses recorded at primary care, unit is unique patients. Reads A$fktp_dx; writes outputs/tables/T21_fktp_dx.csv.
t_fktp_dx <- function() {
  fd <- A$fktp_dx |> trdf(c("grp")) |> transmute(`Diagnostic group`=grp, `Sampled patients`=raw,
          `Weighted patients`=wt)
  fd$`Share (%)` <- round(100*fd$`Sampled patients`/sum(fd$`Sampled patients`),1)
  gx(fd, "T21_fktp_dx", dec = 1)
}

# Table 22. Recorded referral share by year. Reads A$referral_rate_year; writes outputs/tables/T22_referral.csv.
t_referral <- function() {
  rr <- A$referral_rate_year |> transmute(Year=yr, `Recorded as referred via primary care (%)`=pct_via_fktp)
  gx(rr, "T22_referral", dec = 1)
}

# Table 23. Type of referring facility where a referrer is recorded, unit is referred claims. Reads A$referrer_type; writes
# outputs/tables/T23_referrer.csv.
t_referrer <- function() {
  rt <- A$referrer_type |> filter(raw >= 50) |> trdf(c("perujuk")) |>
    transmute(`Referring facility type`=perujuk, `Sampled referrals`=raw, `Share (%)`=pct)
  gx(rt, "T23_referrer", dec = 1)
}

# Table 24. Distribution of lifetime visit counts, unit is unique patients. Reads pt; writes outputs/tables/T24_visit_band.csv.
t_visit_band <- function() {
  vb <- pt |> mutate(band=cut(visits_total, breaks=c(0,1,2,4,9,Inf),
                              labels=c("1 visit","2 visits","3 to 4","5 to 9","10 or more"))) |>
    count(band, name="Sampled patients") |>
    mutate(`Share (%)`=round(100*`Sampled patients`/sum(`Sampled patients`),1)) |>
    rename(`Visits across the decade`=band)
  gx(vb, "T24_visit_band", dec = 1)
}

# Table 25. Visit frequency and spacing, unit as stated per row. Reads A$continuity, A$repeat_summary; writes
# outputs/tables/T25_continuity.csv.
t_repeat_summary <- function() {
  rs <- data.frame(
    Measure = c("Median visits per patient","Patients with exactly one visit (%)",
                "Patients reaching three or more visits (%)","Weighted patients reaching three or more",
                "Median days between consecutive visits","Gaps longer than 180 days (%)",
                "Gaps longer than 365 days (%)"),
    Value = c(A$repeat_summary$median_visits, A$repeat_summary$pct_single, A$repeat_summary$pct_ongoing,
              A$repeat_summary$wt_ongoing, A$continuity$median_gap,
              A$continuity$pct_gap_gt180, A$continuity$pct_gap_gt365))
  gx(rs, "T25_continuity", dec = 1)
}

# Table 26. Year-to-year retention, unit is unique patients. Reads A$retention_summary; writes outputs/tables/T26_retention.csv.
t_retention <- function() {
  rt2 <- data.frame(
    Measure = c("Patients eligible for a later-year observation",
                "Seen again in any later year (%)","Appearing in exactly one calendar year"),
    Value = c(A$retention_summary$n_eligible, A$retention_summary$pct_retained,
              A$retention_summary$n_single_year))
  gx(rt2, "T26_retention", dec = 1)
}

# Table 27. Follow-up after psychiatric hospitalisation, unit is discharges. Reads A$fuh; writes outputs/tables/T27_fuh.csv.
t_fuh <- function() {
  fh <- data.frame(
    Measure = c("Psychiatric inpatient discharges observed",
                "With an outpatient mental-health contact within 7 days (%)",
                "Within 30 days (%)"),
    Value = c(A$fuh$n_disch, A$fuh$pct_fuh7, A$fuh$pct_fuh30))
  gx(fh, "T27_fuh", dec = 1)
}

# Table 28. Self-harm and suicidal-ideation coding, unit as stated per row. Reads A$selfharm, cf; writes
# outputs/tables/T28_selfharm.csv.
t_selfharm <- function() {
  sh <- data.frame(
    Measure = c("Claims carrying an intentional self-harm code (X60 to X84)",
                "Patients carrying one","Claims carrying a suicidal-ideation code (R45.81)",
                "Cohort size, for comparison"),
    Value = c(A$selfharm$x_selfharm_claims, A$selfharm$x_selfharm_pts,
              A$selfharm$r4581_ideation_claims, cf$analytic_cohort))
  gx(sh, "T28_selfharm")
}

# Table 29. Care setting and facility ownership, unit is hospital claims. Reads A$ownership, A$setting_split; writes
# outputs/tables/T29_setting.csv.
t_setting <- function() {
  st <- A$setting_split |> trdf() |> transmute(Setting=setting, `Sampled claims`=raw, `Weighted claims`=wt)
  st$`Share (%)` <- round(100*st$`Sampled claims`/sum(st$`Sampled claims`),2)
  ow <- A$ownership |> trdf() |> transmute(Setting=paste("Facility owner:", ifelse(owner == "Private", "Private and other", owner)), `Sampled claims`=raw, `Weighted claims`=wt)
  ow$`Share (%)` <- round(100*ow$`Sampled claims`/sum(ow$`Sampled claims`),2)
  gx(bind_rows(st, ow), "T29_setting", dec = 2)
}

# Table 30. Recorded severity of inpatient episodes, unit is inpatient episodes. Reads A$severity_inp; writes
# outputs/tables/T30_severity.csv.
t_severity <- function() {
  sv <- A$severity_inp |> trdf(c("sev_lab")) |> transmute(`Recorded severity`=sev_lab,
          `Sampled episodes`=raw, `Weighted episodes`=wt, `Share (%)`=pct)
  gx(sv, "T30_severity", dec = 1)
}

# Table 31. Inpatient length of stay by diagnostic group, unit is inpatient episodes. Reads A$los; writes
# outputs/tables/T31_los.csv.
t_los <- function() {
  lt <- A$los |> trdf(c("grp")) |> transmute(`Diagnostic group`=grp, `Inpatient episodes`=n_inp,
          `Mean stay (days)`=mean_los, `Median stay`=median_los, `Lower quartile`=q1, `Upper quartile`=q3)
  gx(lt, "T31_los", dec = 1)
}

# Table 32. Length of stay by hospital class, unit is inpatient episodes. Reads A$los_class; writes
# outputs/tables/T32_los_class.csv.
t_los_class <- function() {
  lc <- A$los_class |> trdf() |> transmute(`Hospital class`=kelas_rs, `Inpatient episodes`=n_inp,
          `Mean stay (days)`=mean_los, `Median stay`=median_los) |> arrange(desc(`Inpatient episodes`))
  gx(lc, "T32_los_class", dec = 1)
}

# Table 33. Mortality in the cohort, unit as stated per row. Reads A$cfr_inp, A$mort_overall; writes
# outputs/tables/T33_mortality.csv.
t_mortality <- function() {
  mo <- A$mort_overall
  mt <- data.frame(
    Measure = c("Patients in the cohort","Recorded deaths, any cause","Weighted deaths",
                "Crude all-cause mortality across the decade (%)",
                "In-hospital deaths during a mental-health admission",
                "Inpatient case fatality (%)"),
    Value = c(mo$n_pts, mo$deaths_pstv18, mo$deaths_pstv18_wt, mo$crude_pct,
              A$cfr_inp$n_death, A$cfr_inp$cfr_pct))
  gx(mt, "T33_mortality", dec = 2)
}

# Table 34. Recorded comorbidity, unit is unique patients. Reads A$comorbid, pt; writes outputs/tables/T34_comorbid.csv.
t_comorbid <- function() {
  cm2 <- A$comorbid |> trdf(c("komorbid")) |> transmute(Condition=komorbid,
          `Sampled patients`=n_pts, `Share of patients with a hospital claim (%)`=pct)
  gx(cm2, "T34_comorbid", dec = 1)
}

# Table 35. Comorbidity count, unit is unique patients. Reads A$comorbid_count; writes outputs/tables/T35_comorbid_count.csv.
t_comorbid_count <- function() {
  cc <- A$comorbid_count |> transmute(`Number of comorbidities`=n_komorbid, `Sampled patients`=n_pts, `Share (%)`=pct)
  gx(cc, "T35_comorbid_count", dec = 1)
}

# Table 36. Mental-health spending by year, unit is claims. Reads A$cost_year; writes outputs/tables/T36_cost_year.csv.
t_cost_year <- function() {
  cy <- A$cost_year |> transmute(Year=yr, Claims=n_claims, `Total (billion IDR)`=total_bil_idr,
          `Mean claim (IDR)`=mean_cost, `Median claim (IDR)`=median_cost)
  gx(cy, "T36_cost_year", dec = 0)
}

# Table 37. Where mental-health spending goes, unit is claims. Reads A$cost_setting; writes
# outputs/tables/T37_cost_category.csv.
t_cost_setting <- function() {
  cst <- A$cost_setting |> trdf(c("kategori")) |> transmute(Category=kategori, Claims=n_claims,
          `Total (billion IDR)`=total_bil_idr, `Mean claim (IDR)`=mean_cost) |>
    arrange(desc(`Total (billion IDR)`))
  cst$`Share of spend (%)` <- round(100*cst$`Total (billion IDR)`/sum(cst$`Total (billion IDR)`),1)
  gx(cst, "T37_cost_category", dec = 0)
}

# Table 38. Spending by diagnostic group, unit is claims. Reads A$cost_group; writes outputs/tables/T38_cost_group.csv.
t_cost_group <- function() {
  cg <- A$cost_group |> trdf(c("grp")) |> transmute(`Diagnostic group`=grp, Claims=n_claims,
          `Total (billion IDR)`=total_bil_idr, `Mean claim (IDR)`=mean_cost) |>
    arrange(desc(`Total (billion IDR)`))
  gx(cg, "T38_cost_group", dec = 0)
}

# Table 39. Ten costliest case-mix packages, unit is claims. Reads A$cbg_top; writes outputs/tables/T39_cbg.csv.
t_cbg <- function() {
  cb <- A$cbg_top |> head(10) |> transmute(`INA-CBG package`=cbg, Claims=n_claims,
          `Total (billion IDR)`=total_bil_idr, `Mean claim (IDR)`=mean_cost)
  gx(cb, "T39_cbg", dec = 0)
}

# Table 40. Concentration of spending, unit is patients. Reads A$pareto; writes outputs/tables/T40_pareto.csv.
t_pareto <- function() {
  pr <- A$pareto |> transmute(`Top share of patients (%)`=top_pct, `Share of total spend (%)`=spend_share)
  gx(pr, "T40_pareto", dec = 1)
}

# Table 41. Representation of each group among served patients against its share of members. Reads A$repr_index; writes
# outputs/tables/T41_representation.csv.
t_repr <- function() {
  ri <- A$repr_index |> trdf(c("char","level")) |>
    transmute(Characteristic=char, Level=level, `Patients (%)`=Overall,
              `JKN members (%)`=GeneralPop, `Representation ratio`=repr) |>
    arrange(`Representation ratio`)
  gx(ri, "T41_representation", dec = 2)
}

# Table 42. Served rate by membership segment, unit is unique patients. Reads A$ses_gradient; writes outputs/tables/T42_ses.csv.
t_ses <- function() {
  sgt <- A$ses_gradient |> trdf(c("segmen","pbi")) |> transmute(Segment=segmen, Group=pbi,
          `Weighted patients`=dep_wt, `Weighted members`=genpop_wt, `Per 1,000 members`=rate_per1000) |>
    arrange(desc(`Per 1,000 members`))
  gx(sgt, "T42_ses", dec = 2)
}

# Table 43. Served rate by province, unit is unique patients. Reads A$served_rate_prov; writes outputs/tables/T43_province.csv.
t_prov <- function() {
  sp2 <- A$served_rate_prov |> filter(prov_name!="Tidak diketahui") |> trdf(c("island")) |>
    transmute(Province=prov_name, Island=island, `Weighted patients`=dep_wt,
              `Weighted members`=genpop_wt, `Per 100,000`=rate_per100k) |> arrange(desc(`Per 100,000`))
  gx(sp2, "T43_province", dec = 0)
}

# Table 44. Served rate by island group, unit is unique patients. Reads A$served_rate_island; writes
# outputs/tables/T44_island.csv.
t_island <- function() {
  il <- A$served_rate_island |> trdf(c("island")) |>
    transmute(Island=island, `Weighted patients`=dep_wt, `Weighted members`=genpop_wt,
              `Per 100,000`=rate_per100k) |> arrange(desc(`Per 100,000`))
  gx(il, "T44_island", dec = 0)
}

# Table 45. District-level coverage of the sample, unit is districts. Reads A$district_prev; writes
# outputs/tables/T45_district.csv.
t_district <- function() {
  dd <- A$district_prev
  ddt <- data.frame(
    Measure = c("Districts with at least one sampled patient","Districts with fewer than 10 sampled patients",
                "Median sampled patients per district","Sampled patients in the largest district"),
    Value = c(sum(dd$raw_pts>0), sum(dd$raw_pts<10), median(dd$raw_pts), max(dd$raw_pts)))
  gx(ddt, "T45_district")
}

# Table 46. Data-quality defects identified during this rebuild. Reads values typed in this chunk; writes
# outputs/tables/T46_defects.csv.
t_defects <- function() {
  df <- data.frame(
    Defect = c("Visit-band summary table collapsed to a single row",
               "Papua and Papua Barat transposed in the 2017-2018 release wave",
               "Patient province taken as the largest code across the claims of the patient",
               "Self-harm coding almost absent",
               "Inpatient severity: the severe level was never counted and the labels were shifted",
               "Referral linkage field incomplete",
               "Denominator series without a source",
               "Comorbidity count placed patients with empty fields under three or more conditions",
               "Comorbidity shares divided by patients whose claims were not scanned",
               "Primary-care tables labelled as patients count claims",
               "Series computed over all hospital claims shown as series of the cohort"),
    `What was wrong` = c(
      "The summary table of visit bands reports one band, 1 visit, holding all 14,150 patients at 100 per cent, which is not a distribution",
      "The weighted membership of code 91 is 2.94 times the published figure of Papua Barat and the weighted membership of code 94 is 0.33 times the published figure of Papua; with the two codes swapped, both fall within 6 per cent",
      "The numerically largest province code across the claims of a patient is used, so a member who moved is assigned the larger code and 94 beats 91",
      "An intentional self-harm code appears for 14 patients and a suicidal-ideation code on 25 claims among all hospital claims of the sample over ten years",
      "FKL23 is coded 2 mild, 3 moderate and 4 severe, and 1 is an outpatient label; the count took codes 1 to 3 and called them mild, moderate and severe, so code 2 was labelled moderate, code 3 severe, code 4 was never counted, and 139 of the 2,056 inpatient episodes were left out",
      "The field is incomplete, and the derived referral share is a lower bound and not a rate",
      "Ten population figures had no source, and five are anchored to Statistik JKN, Table 2.1",
      "A claim with both diagnosis fields empty gave a missing term, the sum became missing, and the count table filed the patient under three or more; the table held more condition records than the table of conditions holds",
      "Conditions are read in hospital claims, which 11,683 of the 14,150 patients have, but the shares were divided by 14,150",
      "The year table and the diagnosis table of primary care count claims (rows of the primary-care files), but were headed patients",
      "The referral series, the table of referring facilities and the counts of self-harm are computed over hospital claims of any diagnosis, and the overlap of depression and anxiety codes over hospital patients; the series were presented as if each series covered the 14,150 patients"),
    `Handled how` = c(
      "Recomputed from the patient table, and the summary table of visit bands is not used; the defect is stated in the table note",
      "Asserted by the gate, and separately asserted that no member's latest record comes from that wave, so the denominator is unaffected",
      "The size of the error is quantified against the member-record province and published, and the map is not silently re-derived",
      "Reported as a boundary on the data; no conclusion about suicidality is drawn",
      "Labels corrected by code, and the severe level is counted from the raw hospital claims; no finding is built on the severity code",
      "Series reported but set aside; no conclusion about referral is drawn",
      "Five years anchored and cited; five stated as unverifiable",
      "A missing field counts as no diagnosis, and the table is computed from the raw hospital claims",
      "Shares are over the 11,683 patients with a hospital claim",
      "Headings and text state claims; the numbers are unchanged",
      "Headings, notes and text state the scope of each series; the numbers are unchanged"),
    check.names=FALSE)
  gx(df, "T46_defects")
}

# Table 47. Reproducibility record. Reads pt, GATE, PROBE, PUB; writes outputs/tables/T47_reproducibility.csv.
t_repro <- function() {
  rp <- data.frame(
    Component = c("Engine","Aggregate tables","Variable contract","Provenance lock","Published anchors",
                  "Anchor gate","Corruption probe","Determinism check","Paper source","Environment lock"),
    Location = c("R/sql_engine/01_engine_depression_anxiety.R","data/frozen/depression_anxiety_jkn_aggregates.rds",
                 "VARIABLE_CONTRACT.md (project data folder)","PROVENANCE_LOCK.md (project data folder)","data/published_values.csv",
                 "R/sql_engine/02_anchor_gate.R","R/sql_engine/02_anchor_gate.R with the probe option",
                 "Comparison of two runs of the engine",
                 "report_depression_anxiety_EN.qmd and sections/","Not produced"),
    Status = c("Run on 5 September 2026 with a recorded hash that matches the provenance lock; the copy in the folder reads paths relative to the folder and the password from the environment, and carries the corrections of 7 November 2026, which have not been run against the database",
               sprintf("%d objects, %s sampled patients", N_OBJ, fmt(nrow(pt))),
               "Written on 13 August 2026 by reading the engine against the codebook of the PSTV, FKL and FKP variables",
               "Records the one step that cannot be completed on the machine that holds the analysis",
               sprintf("%d values with table and printed page, from two publications", nrow(PUB)),
               sprintf("%s, %d of %d reproduced at zero tolerance, plus %d province assertions",
                       GATE$gate, GATE$n_pass, GATE$n_anchors, nrow(GATE$assertions)),
               sprintf("Rejects %d of %d anchors under the raw reading", sum(!PROBE$anchors$pass), PROBE$n_anchors),
               "63 of 64 aggregate tables identical to the previous run, and only the build timestamp differs",
               "Every number of the text is computed from the aggregate tables or the raw hospital claims, or is an external figure with its source in R/06_numbers.R",
               "An R environment lockfile could not be produced on the machine that holds the analysis, and the gap is declared"))
  gx(rp, "T47_reproducibility")
}

# Headline numbers of the paper, from the register (the headline box of the earlier edition)
t_headline <- function() {
  d <- data.frame(
    Number = c(N$rate24$text, paste0(N$rate_fold$text, "x"), paste0(N$gap_dep$text, "x"), N$spec24$text, N$cm_prim$text, N$visit_single$text, N$fuh30$text, paste0(N$ses_ratio$text, "x")),
    `What the number measures` = c("Served patients per 100,000 members, 2024", "Rise in the served rate since 2015", "Served rate below the Riskesdas estimate of depression",
                                   "Share of hospital claims delivered by a psychiatric specialist, 2024", "Share of patients seen only in primary care", "Share of patients with exactly one visit in ten years",
                                   "Share of inpatient discharges followed by an outpatient contact within 30 days", "Served rate of self-paying members against centrally subsidised members"),
    Section = c("@sec-rq1-trend", "@sec-rq1-trend", "@sec-rq1-gap", "@sec-rq3-levels", "@sec-rq3-levels", "@sec-rq4-visits", "@sec-rq4-fuh", "@sec-rq7-segment"), check.names = FALSE)
  addXL("headline", d)
  knitr::kable(d, format = "pipe", align = c("r", "l", "l"), row.names = FALSE)
}

