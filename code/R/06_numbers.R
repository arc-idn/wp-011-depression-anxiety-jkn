# Step 6. Every number quoted in the prose of the paper, registered once. A number is computed from the objects of R/03_load.R (list A, the patient table pt,
# the anchor gate) or, for a figure from outside the analysis (the literature, the Riskesdas survey, the published tables behind the anchor gate, the earlier
# analysis of gallbladder claims), typed here with its source on the same line. The text reads a number as N$key$text; a key that is not registered stops the
# render (R/05_text_helpers.R). Reads list A and the objects of R/03_load.R; writes nothing (the register is written to outputs/_numbers.csv at the end).

yv <- function(df, col, yr, ycol = "yr") df[[col]][df[[ycol]] == yr]
iv <- function(df, keycol, key, col) df[[col]][match(key, df[[keycol]])]
ONE <- function(x) { stopifnot(length(x) == 1, is.finite(x)); x }
wordn <- function(n) c("one", "two", "three", "four", "five", "six", "seven", "eight", "nine", "ten", "eleven", "twelve")[n]

## ---- External figures, each with its source -------------------------------------------------------------------------------------
num("c_santo_dep", 27.6, "27.6%")            # Santomauro 2021 (Lancet), increase in major depressive disorder due to the pandemic, 2020
num("c_santo_anx", 25.6, "25.6%")            # Santomauro 2021, increase in anxiety disorders, 2020
num("c_ri_dep", 6.1, "6.1%")                 # Riskesdas 2018 national report, table 8.2.1: depression, age 15 and over (Mini-CIDI), page 224
num("c_ri_mee", 9.8, "9.8%")                 # Riskesdas 2018 national report: mental-emotional disorder, age 15 and over (SRQ-20), national 9.8
num("c_ri_treat", 9.0, "9.0%")               # Riskesdas 2018 national report, table 8.4.4: depression, took medication or had medical treatment, page 232
num("c_kohn_dep", 56.3, "56.3%"); num("c_kohn_gad", 57.5, "57.5%"); num("c_kohn_panic", 55.9, "55.9%")   # Kohn 2004: median treatment gap
num("c_thorn_adeq", 16.5, "16.5%")           # Thornicroft 2017: 12-month major depressive disorder receiving minimally adequate treatment, 21 countries
num("c_salk_or", 1.95, "1.95")               # Salk 2017: odds ratio of a depression diagnosis, women against men, national samples
num("c_chung", 484, "484")                   # Chung 2017: pooled suicides per 100,000 person-years after discharge from psychiatric facilities
num("c_gb_total", 9719, "9,719")             # earlier analysis of gallbladder claims in the same sample (NCD-P-03, edition 5, outputs/_numbers.csv ct_total), total on the verified amount, IDR billion
num("c_gb_p1", 10.1, "10.1%"); num("c_gb_p10", 43.1, "43.1%")   # the same analysis (its table T39_pareto): share of spending of the costliest 1% and 10% of patients

## ---- Data and design ---------------------------------------------------------------------------------------------------------------
num("jkn24", DEN$jkn[DEN$yr == 2024], paste0(f(DEN$jkn[DEN$yr == 2024] / 1e6, 0), " million"))
num("n_members", cf$member_cohort, f(cf$member_cohort, 0)); num("n_obj", N_OBJ, f(N_OBJ, 0))
num("engine_date", 0, format(as.Date(substr(A$meta$built, 1, 10)), "%-d %B %Y"))
num("n_hosp", N_HOSP, f(N_HOSP, 0)); num("n_cohort", cf$analytic_cohort, f(cf$analytic_cohort, 0))
num("n_primary_pos", cf$dep_primary_pts, f(cf$dep_primary_pts, 0)); num("n_fktp_dx", cf$fktp_dep_pts, f(cf$fktp_dep_pts, 0))
num("n_psy_excl", A$excluded_codes$f2x_psychosis_pts, f(A$excluded_codes$f2x_psychosis_pts, 0))
num("n_bip_excl", A$excluded_codes$f30_31_bipolar_pts, f(A$excluded_codes$f30_31_bipolar_pts, 0))
num("n_any_hosp", cf$any_fkrtl_claim, f(cf$any_fkrtl_claim, 0))
num("n_cohort_nohosp", cf$analytic_cohort - N_HOSP, f(cf$analytic_cohort - N_HOSP, 0))
num("n_raw_claims", N_RAW, f(N_RAW, 0))
num("n_hosp_claims", sum(A$setting_split$raw), f(sum(A$setting_split$raw), 0))
num("n_inp", N_INP, f(N_INP, 0))

## ---- Anchor gate and province coding ----------------------------------------------------------------------------------------------
stopifnot(GATE$gate == "PASS", GATE$n_pass == GATE$n_anchors, GATE$n_holdout_pass == GATE$n_holdout)
num("gate_n", GATE$n_anchors, f(GATE$n_anchors, 0))
num("gate_n_w", GATE$n_anchors, "fifty"); stopifnot(GATE$n_anchors == 50)
num("gate_hold_w", GATE$n_holdout, "Twenty-four"); stopifnot(GATE$n_holdout == 24)
num("gate_sample_size", GATE$anchors$published[GATE$anchors$anchor_id == "P02"], f(GATE$anchors$published[GATE$anchors$anchor_id == "P02"], 0))
## Table 5 of the publication (printed page 26), five membership segments: raw sample counts and the published (weighted, rescaled) values
T2 <- data.frame(Segment = c("Non-worker", "PBI national budget", "PBI district budget", "PBPU, self-paying", "PPU, formal employee"),
                 raw = c(80453, 706218, 201615, 453008, 759613), weighted = c(79347, 907283, 351245, 280863, 582181))
num("t2_raw_apbn", T2$raw[2], f(T2$raw[2], 0)); num("t2_raw_share", 100 * T2$raw[2] / sum(T2$raw), pct(100 * T2$raw[2] / sum(T2$raw), 1))
num("t2_w_apbn", T2$weighted[2], f(T2$weighted[2], 0)); num("t2_w_share", 100 * T2$weighted[2] / sum(T2$weighted), pct(100 * T2$weighted[2] / sum(T2$weighted), 1))
num("probe_rej", sum(!PROBE$anchors$pass), f(sum(!PROBE$anchors$pass), 0)); num("probe_acc", sum(PROBE$anchors$pass), wordn(sum(PROBE$anchors$pass)))
ev <- GATE$assertions$evidence[1]; pv_ev <- as.numeric(gsub(",", "", regmatches(ev, gregexpr("[0-9][0-9,]+", ev))[[1]]))   # "91 = 3,757,791, 94 = 1,212,543"
stopifnot(length(pv_ev) == 4)
num("p91", pv_ev[2], f(pv_ev[2], 0)); num("p94", pv_ev[4], f(pv_ev[4], 0))
num("pub_pb", 1279402, "1,279,402"); num("pub_pp", 3727034, "3,727,034")      # published membership 2018, Papua Barat and Papua (Statistik JKN)
num("p91_pct", 100 * pv_ev[2] / 1279402, paste0(f(100 * pv_ev[2] / 1279402, 0), "%"))
## Province-definition mismatch (Table 6 of the earlier edition), from the checks of the engine and the member records
PM <- list(n = 373, pct = 2.68, pb_old = 157, pb_new = 137, max_chg = 16.6, pair1 = 2414, pair2 = 1720)
num("pm_n", PM$n, f(PM$n, 0)); num("pm_pct", PM$pct, pct(PM$pct, 2)); num("pm_pb_old", PM$pb_old, f(PM$pb_old, 0)); num("pm_pb_new", PM$pb_new, f(PM$pb_new, 0))
num("pm_max", PM$max_chg, pct(PM$max_chg, 1))
num("proj_n", nrow(GATE$projection), f(nrow(GATE$projection), 0)); num("proj_med", median(GATE$projection$ratio), f(median(GATE$projection$ratio), 3))
num("proj_min", min(GATE$projection$ratio), f(min(GATE$projection$ratio), 3)); num("proj_max", max(GATE$projection$ratio), f(max(GATE$projection$ratio), 3))

## ---- RQ1 ---------------------------------------------------------------------------------------------------------------------------
rt <- function(y) ONE(pv$rate[pv$yr == y]); wt <- function(y) ONE(pv$wt_pts[pv$yr == y])
num("w15", wt(2015), f(wt(2015), 0)); num("w24", wt(2024), f(wt(2024), 0)); num("w_fold", wt(2024) / wt(2015), f(wt(2024) / wt(2015), 1))
for (y in c(15, 19, 20, 21, 22, 23, 24)) num(paste0("rate", y), rt(2000 + y), f(rt(2000 + y), 1))
num("rate_fold", rt(2024) / rt(2015), f(rt(2024) / rt(2015), 1))
mem <- DEN$jkn[DEN$yr == 2024] / DEN$jkn[DEN$yr == 2015] - 1
num("mem_growth", 100 * mem, pct(100 * mem, 1))
num("pand_drop", 100 * (1 - rt(2020) / rt(2019)), pct(100 * (1 - rt(2020) / rt(2019)), 1))
num("yoy21", 100 * (rt(2021) / rt(2020) - 1), pct(100 * (rt(2021) / rt(2020) - 1), 1))
inc <- A$incidence |> dplyr::mutate(rate = per100k(wt_new, yr))
num("inc16", ONE(inc$rate[inc$yr == 2016]), f(ONE(inc$rate[inc$yr == 2016]), 1)); num("inc24", ONE(inc$rate[inc$yr == 2024]), f(ONE(inc$rate[inc$yr == 2024]), 1))
num("new_share24", 100 * ONE(inc$wt_new[inc$yr == 2024]) / wt(2024), pct(100 * ONE(inc$wt_new[inc$yr == 2024]) / wt(2024), 1))
gy <- trdf(A$grp_year, "grp")
gw <- function(g, y) ONE(gy$wt_pts[gy$grp == g & gy$yr == y])
GA <- "Anxiety and phobic (F40, F41)"; GD <- "Depression (F32, F33)"; GS <- "Stress and adjustment reaction (F43)"
num("anx15", gw(GA, 2015), f(gw(GA, 2015), 0)); num("anx24", gw(GA, 2024), f(gw(GA, 2024), 0))
num("dep15", gw(GD, 2015), f(gw(GD, 2015), 0)); num("dep24", gw(GD, 2024), f(gw(GD, 2024), 0))
num("anx_fold", gw(GA, 2024) / gw(GA, 2015), f(gw(GA, 2024) / gw(GA, 2015), 1)); num("dep_fold", gw(GD, 2024) / gw(GD, 2015), f(gw(GD, 2024) / gw(GD, 2015), 1))
yrs <- 2015:2024                                                      # the year from which the anxiety group stays above the depression group in every later year
stays <- vapply(yrs, function(y) all(vapply(y:2024, function(z) gw(GA, z) > gw(GD, z), logical(1))), logical(1))
cross <- min(yrs[stays]); stopifnot(cross == 2019, gw(GD, 2015) > gw(GA, 2015))
num("mix_cross", cross, as.character(cross))
tg <- trdf(A$treatment_gap)
num("c_ri_dep100k", tg$per100k[2], f(tg$per100k[2], 0)); num("c_ri_mee100k", tg$per100k[3], f(tg$per100k[3], 0))
num("gap_dep", A$gap_ratio_depr, f(A$gap_ratio_depr, 1)); num("gap_mee", A$gap_ratio_mee, f(A$gap_ratio_mee, 1))
num("cover_dep", 100 / A$gap_ratio_depr, pct(100 / A$gap_ratio_depr, 1))

## ---- RQ2 ---------------------------------------------------------------------------------------------------------------------------
sp <- trdf(A$strata_patient, "grp")
num("strata_anx", iv(sp, "grp", GA, "pct_w"), pct(iv(sp, "grp", GA, "pct_w"), 1)); num("strata_dep", iv(sp, "grp", GD, "pct_w"), pct(iv(sp, "grp", GD, "pct_w"), 1))
num("strata_str", iv(sp, "grp", GS, "pct_w"), pct(iv(sp, "grp", GS, "pct_w"), 1))
st <- trdf(A$subtype_dist, "subtype")
for (k in list(c("sub_f41", "Other anxiety disorder (F41)"), c("sub_f32", "Depressive episode (F32)"), c("sub_f40", "Phobic disorder (F40)"),
               c("sub_f33", "Recurrent depression (F33)"), c("sub_f43", "Stress and adjustment reaction (F43)")))
  num(k[1], iv(st, "subtype", k[2], "pct"), pct(iv(st, "subtype", k[2], "pct"), 1))
ov <- A$dep_anx_overlap; ovp <- 100 * ov$n_both / (ov$n_dep + ov$n_anx - ov$n_both)
num("ov_both", ov$n_both, f(ov$n_both, 0)); num("ov_pct", ovp, pct(ovp, 1))
t1 <- trdf(A$table1, c("char", "level"))
g1 <- function(ch, lv, col) ONE(t1[[col]][t1$char == ch & t1$level == lv])
num("fem_pat", g1("Sex", "Female", "Overall"), pct(g1("Sex", "Female", "Overall"), 1)); num("fem_gen", g1("Sex", "Female", "GeneralPop"), pct(g1("Sex", "Female", "GeneralPop"), 1))
num("u18_pat", g1("Age group", "<18", "Overall"), pct(g1("Age group", "<18", "Overall"), 1)); num("u18_gen", g1("Age group", "<18", "GeneralPop"), pct(g1("Age group", "<18", "GeneralPop"), 1))
num("o60_pat", g1("Age group", ">=60", "Overall"), pct(g1("Age group", ">=60", "Overall"), 1)); num("o60_gen", g1("Age group", ">=60", "GeneralPop"), pct(g1("Age group", ">=60", "GeneralPop"), 1))
num("a3044_pat", g1("Age group", "30-44", "Overall"), pct(g1("Age group", "30-44", "Overall"), 1))
num("apbn_pat", g1("Membership segment", "PBI national budget", "Overall"), pct(g1("Membership segment", "PBI national budget", "Overall"), 1))
num("apbn_gen", g1("Membership segment", "PBI national budget", "GeneralPop"), pct(g1("Membership segment", "PBI national budget", "GeneralPop"), 1))
num("pbpu_pat", g1("Membership segment", "PBPU, self-paying", "Overall"), pct(g1("Membership segment", "PBPU, self-paying", "Overall"), 1))
num("pbpu_gen", g1("Membership segment", "PBPU, self-paying", "GeneralPop"), pct(g1("Membership segment", "PBPU, self-paying", "GeneralPop"), 1))
num("mp_pat", g1("Island", "Maluku and Papua", "Overall"), pct(g1("Island", "Maluku and Papua", "Overall"), 1)); num("mp_gen", g1("Island", "Maluku and Papua", "GeneralPop"), pct(g1("Island", "Maluku and Papua", "GeneralPop"), 1))
ri <- trdf(A$repr_index, c("char", "level"))
rr_ <- function(ch, lv) ONE(ri$repr[ri$char == ch & ri$level == lv])
num("fem_repr", rr_("Sex", "Female"), f(rr_("Sex", "Female"), 2)); num("rep_apbn", rr_("Membership segment", "PBI national budget"), f(rr_("Membership segment", "PBI national budget"), 2))
num("rep_apbd", rr_("Membership segment", "PBI district budget"), f(rr_("Membership segment", "PBI district budget"), 2)); num("rep_pbpu", rr_("Membership segment", "PBPU, self-paying"), f(rr_("Membership segment", "PBPU, self-paying"), 2))
num("rep_ppu", rr_("Membership segment", "PPU, formal employee"), f(rr_("Membership segment", "PPU, formal employee"), 2))
num("rep_c3", rr_("Ward class", "Class III"), f(rr_("Ward class", "Class III"), 2)); num("rep_c1", rr_("Ward class", "Class I"), f(rr_("Ward class", "Class I"), 2))
num("rep_mp", rr_("Island", "Maluku and Papua"), f(rr_("Island", "Maluku and Papua"), 2)); num("rep_u18", rr_("Age group", "<18"), f(rr_("Age group", "<18"), 2))
stopifnot(which.min(ri$repr) == which(ri$level == "Maluku and Papua"), min(ri$repr[ri$level != "Maluku and Papua"]) == rr_("Age group", "<18"))   # the order of the lowest ratios

## ---- RQ3 ---------------------------------------------------------------------------------------------------------------------------
num("spec15", ONE(sy$pct_spec[sy$yr == 2015]), pct(ONE(sy$pct_spec[sy$yr == 2015]), 1)); num("spec24", ONE(sy$pct_spec[sy$yr == 2024]), pct(ONE(sy$pct_spec[sy$yr == 2024]), 1))
pk <- which.max(sy$pct_spec); num("spec_peak", sy$pct_spec[pk], pct(sy$pct_spec[pk], 1)); num("spec_peak_yr", sy$yr[pk], as.character(sy$yr[pk]))
s21 <- sy$pct_spec[sy$yr >= 2021]; num("spec_lo", min(s21), pct(min(s21), 1)); num("spec_hi", max(s21), pct(max(s21), 1))
cm <- trdf(A$care_setting_mix, "care_path")
num("cm_prim", iv(cm, "care_path", "Primary care only", "pct"), pct(iv(cm, "care_path", "Primary care only", "pct"), 1))
num("cm_both", iv(cm, "care_path", "Primary care then hospital", "pct"), pct(iv(cm, "care_path", "Primary care then hospital", "pct"), 1))
num("cm_hosp_ns", iv(cm, "care_path", "Hospital only, non-specialist", "pct"), pct(iv(cm, "care_path", "Hospital only, non-specialist", "pct"), 1))
num("cm_spec", iv(cm, "care_path", "Psychiatric specialist", "pct"), pct(iv(cm, "care_path", "Psychiatric specialist", "pct"), 1))
cv <- trdf(A$coverage, "grpc"); num("cov_hosp", iv(cv, "grpc", "Hospital only", "pct"), pct(iv(cv, "grpc", "Hospital only", "pct"), 1))
uy <- trdf(A$util_year, "level")
uu <- function(l, y) ONE(uy$wt_visits[uy$level == l & uy$yr == y])
num("fk15c", uu("Primary care", 2015), f(uu("Primary care", 2015), 0)); num("fk24c", uu("Primary care", 2024), f(uu("Primary care", 2024), 0))
num("ho15c", uu("Hospital outpatient", 2015), f(uu("Hospital outpatient", 2015), 0)); num("ho24c", uu("Hospital outpatient", 2024), f(uu("Hospital outpatient", 2024), 0))
num("fk_fold", uu("Primary care", 2024) / uu("Primary care", 2015), f(uu("Primary care", 2024) / uu("Primary care", 2015), 1))
num("ho_fold", uu("Hospital outpatient", 2024) / uu("Hospital outpatient", 2015), f(uu("Hospital outpatient", 2024) / uu("Hospital outpatient", 2015), 1))
shr <- function(y) 100 * uu("Primary care", y) / sum(uy$wt_visits[uy$yr == y])
num("fk_share15", shr(2015), pct(shr(2015), 1)); num("fk_share24", shr(2024), pct(shr(2024), 1))
stopifnot(uu("Hospital outpatient", 2024) / uu("Hospital outpatient", 2015) > uu("Primary care", 2024) / uu("Primary care", 2015))   # hospital outpatient claims grew faster
fkr <- A$fktp_year |> dplyr::mutate(rate = per100k(wt, yr))
num("fk15", ONE(fkr$rate[fkr$yr == 2015]), f(ONE(fkr$rate[fkr$yr == 2015]), 1)); num("fk24", ONE(fkr$rate[fkr$yr == 2024]), f(ONE(fkr$rate[fkr$yr == 2024]), 1))
fd <- trdf(A$fktp_dx, "grp"); fds <- 100 * fd$raw / sum(fd$raw)
num("fkdx_anx", fds[fd$grp == GA], pct(fds[fd$grp == GA], 1)); num("fkdx_dep", fds[fd$grp == GD], pct(fds[fd$grp == GD], 1)); num("fkdx_str", fds[fd$grp == GS], pct(fds[fd$grp == GS], 1))
rf <- A$referral_rate_year
for (y in c(15, 18, 19, 20, 24)) num(paste0("ref", y), ONE(rf$pct_via_fktp[rf$yr == 2000 + y]), pct(ONE(rf$pct_via_fktp[rf$yr == 2000 + y]), 1))
rt_ <- trdf(A$referrer_type, "perujuk")
num("ref_pusk", iv(rt_, "perujuk", "Puskesmas", "pct"), pct(iv(rt_, "perujuk", "Puskesmas", "pct"), 1)); num("ref_clin", iv(rt_, "perujuk", "Primary clinic", "pct"), pct(iv(rt_, "perujuk", "Primary clinic", "pct"), 1))
num("ref_hosp", iv(rt_, "perujuk", "Hospital", "pct"), pct(iv(rt_, "perujuk", "Hospital", "pct"), 1)); num("ref_gp", iv(rt_, "perujuk", "General practitioner", "pct"), pct(iv(rt_, "perujuk", "General practitioner", "pct"), 1))

## ---- RQ4 ---------------------------------------------------------------------------------------------------------------------------
num("visit_single", A$repeat_summary$pct_single, pct(A$repeat_summary$pct_single, 1)); num("visit_med", A$repeat_summary$median_visits, f(A$repeat_summary$median_visits, 0))
num("visit_ge3", A$repeat_summary$pct_ongoing, pct(A$repeat_summary$pct_ongoing, 1)); num("visit_ge3_wt", A$repeat_summary$wt_ongoing, f(A$repeat_summary$wt_ongoing, 0))
num("gap_med", A$continuity$median_gap, f(A$continuity$median_gap, 0)); num("gap180", A$continuity$pct_gap_gt180, pct(A$continuity$pct_gap_gt180, 1)); num("gap365", A$continuity$pct_gap_gt365, pct(A$continuity$pct_gap_gt365, 1))
rs_ <- A$retention_summary; ret_single_pct <- 100 * rs_$n_single_year / rs_$n_eligible
num("ret_n", rs_$n_eligible, f(rs_$n_eligible, 0)); num("ret_pct", rs_$pct_retained, pct(rs_$pct_retained, 1)); num("ret_single", rs_$n_single_year, f(rs_$n_single_year, 0))
num("ret_single_pct", ret_single_pct, pct(ret_single_pct, 1))
num("fuh7", A$fuh$pct_fuh7, pct(A$fuh$pct_fuh7, 1)); num("fuh30", A$fuh$pct_fuh30, pct(A$fuh$pct_fuh30, 1)); num("fuh_n", A$fuh$n_disch, f(A$fuh$n_disch, 0))
num("sh_claims", A$selfharm$x_selfharm_claims, f(A$selfharm$x_selfharm_claims, 0)); num("sh_pts", A$selfharm$x_selfharm_pts, f(A$selfharm$x_selfharm_pts, 0))
num("sh_ide", A$selfharm$r4581_ideation_claims, f(A$selfharm$r4581_ideation_claims, 0))

## ---- RQ5 ---------------------------------------------------------------------------------------------------------------------------
ss <- trdf(A$setting_split, "setting"); inp_sh <- 100 * ss$raw[ss$setting == "Inpatient"] / sum(ss$raw)
num("inp_share", inp_sh, pct(inp_sh, 1))
ow <- trdf(A$ownership, "owner"); ows <- 100 * ow$raw / sum(ow$raw)
num("own_pub", ows[ow$owner == "Public"], pct(ows[ow$owner == "Public"], 1)); num("own_priv", ows[ow$owner == "Private"], pct(ows[ow$owner == "Private"], 1))
stopifnot(SEV_OTHER == 0)                                         # every inpatient episode carries a severity code of 2, 3 or 4
num("sev2", sevp[["2"]], pct(sevp[["2"]], 1)); num("sev3", sevp[["3"]], pct(sevp[["3"]], 1)); num("sev4", sevp[["4"]], pct(sevp[["4"]], 1))
lo <- trdf(A$los, "grp")
num("los_dep", iv(lo, "grp", GD, "mean_los"), f(iv(lo, "grp", GD, "mean_los"), 1)); num("los_anx", iv(lo, "grp", GA, "mean_los"), f(iv(lo, "grp", GA, "mean_los"), 1))
num("los_dep_med", iv(lo, "grp", GD, "median_los"), f(iv(lo, "grp", GD, "median_los"), 0)); num("los_anx_med", iv(lo, "grp", GA, "median_los"), f(iv(lo, "grp", GA, "median_los"), 0))
num("los_dep_q3", iv(lo, "grp", GD, "q3"), f(iv(lo, "grp", GD, "q3"), 0)); num("los_anx_q3", iv(lo, "grp", GA, "q3"), f(iv(lo, "grp", GA, "q3"), 0))
lc <- A$los_class
num("los_rsj", iv(lc, "kelas_rs", "RS Khusus Jiwa (RSJ)", "mean_los"), f(iv(lc, "kelas_rs", "RS Khusus Jiwa (RSJ)", "mean_los"), 1)); num("los_c", iv(lc, "kelas_rs", "RS Kelas C", "mean_los"), f(iv(lc, "kelas_rs", "RS Kelas C", "mean_los"), 1))
cc <- A$comorbid_count; cs_ <- function(k) ONE(cc$pct[cc$n_komorbid == k])
num("co_none", cs_("0"), pct(cs_("0"), 1)); num("co_one", cs_("1"), pct(cs_("1"), 1)); num("co_two", cs_("2"), pct(cs_("2"), 1)); num("co_3", cs_("3+"), pct(cs_("3+"), 1))
cp <- function(lbl) ONE(cpct[[lbl]])
for (k in list(c("co_ht", "Hipertensi (I10-15)"), c("co_psy", "Psikosis/Skizofrenia (F20-29)"), c("co_ihd", "Penyakit Jantung Iskemik (I20-25)"), c("co_dm", "Diabetes (E10-14)"),
               c("co_stroke", "Stroke (I60-69)"), c("co_bip", "Bipolar/Mania (F30-31)"), c("co_sleep", "Gangguan Tidur (G47)"), c("co_sub", "Gangguan Zat/Alkohol (F10-19)")))
  num(k[1], cp(k[2]), pct(cp(k[2]), 1))
num("co_psy_oneIn", round(100 / cp("Psikosis/Skizofrenia (F20-29)")), wordn(round(100 / cp("Psikosis/Skizofrenia (F20-29)"))))
num("mort_crude", A$mort_overall$crude_pct, pct(A$mort_overall$crude_pct, 2)); num("mort_n", A$mort_overall$deaths_pstv18, f(A$mort_overall$deaths_pstv18, 0))
num("cfr", A$cfr_inp$cfr_pct, pct(A$cfr_inp$cfr_pct, 2)); num("cfr_deaths", A$cfr_inp$n_death, f(A$cfr_inp$n_death, 0))

## ---- RQ6 ---------------------------------------------------------------------------------------------------------------------------
cy <- A$cost_year; cyv <- function(y, col) ONE(cy[[col]][cy$yr == y])
num("ct15", cyv(2015, "total_bil_idr"), f(cyv(2015, "total_bil_idr"), 1)); num("ct24", cyv(2024, "total_bil_idr"), f(cyv(2024, "total_bil_idr"), 1))
num("ct_total", sum(cy$total_bil_idr), f(sum(cy$total_bil_idr), 1)); stopifnot(abs(sum(cy$total_bil_idr) - A$cost_total_bil) < 0.5)
num("cl_fold", cyv(2024, "n_claims") / cyv(2015, "n_claims"), f(cyv(2024, "n_claims") / cyv(2015, "n_claims"), 1))
num("mc15", cyv(2015, "mean_cost"), f(cyv(2015, "mean_cost"), 0)); num("mc24", cyv(2024, "mean_cost"), f(cyv(2024, "mean_cost"), 0))
num("gb_ratio", 9719 / sum(cy$total_bil_idr), f(9719 / sum(cy$total_bil_idr), 1))
cst <- trdf(A$cost_setting, "kategori")
ci <- function(k, col) ONE(cst[[col]][cst$kategori == k])
num("uc_inp", ci("Mental inpatient", "mean_cost") / 1e6, f(ci("Mental inpatient", "mean_cost") / 1e6, 2)); num("uc_out", ci("Psychiatric outpatient", "mean_cost") / 1e3, f(ci("Psychiatric outpatient", "mean_cost") / 1e3, 0))
num("uc_ratio", ci("Mental inpatient", "mean_cost") / ci("Psychiatric outpatient", "mean_cost"), f(ci("Mental inpatient", "mean_cost") / ci("Psychiatric outpatient", "mean_cost"), 1))
num("out_over_inp", 100 * ci("Psychiatric outpatient", "mean_cost") / ci("Mental inpatient", "mean_cost"), pct(100 * ci("Psychiatric outpatient", "mean_cost") / ci("Mental inpatient", "mean_cost"), 1))
num("cs_out", ci("Psychiatric outpatient", "total_bil_idr"), f(ci("Psychiatric outpatient", "total_bil_idr"), 1)); num("cs_out_n", ci("Psychiatric outpatient", "n_claims"), f(ci("Psychiatric outpatient", "n_claims"), 0))
num("cs_inp", ci("Mental inpatient", "total_bil_idr"), f(ci("Mental inpatient", "total_bil_idr"), 1))
num("inp_claim_share", 100 * ci("Mental inpatient", "n_claims") / sum(cst$n_claims), pct(100 * ci("Mental inpatient", "n_claims") / sum(cst$n_claims), 1))
num("inp_spend_share", 100 * ci("Mental inpatient", "total_bil_idr") / sum(cst$total_bil_idr), pct(100 * ci("Mental inpatient", "total_bil_idr") / sum(cst$total_bil_idr), 1))
cg <- trdf(A$cost_group, "grp"); cgv <- function(g, col) ONE(cg[[col]][cg$grp == g])
for (k in list(c("anx", GA), c("dep", GD), c("str", GS))) {
  num(paste0("cg_", k[1]), cgv(k[2], "total_bil_idr"), f(cgv(k[2], "total_bil_idr"), 1)); num(paste0("cg_", k[1], "_n"), cgv(k[2], "n_claims"), f(cgv(k[2], "n_claims"), 0))
  num(paste0("cg_", k[1], "_mean"), cgv(k[2], "mean_cost"), f(cgv(k[2], "mean_cost"), 0)) }
stopifnot(order(-cg$total_bil_idr)[1] == which(cg$grp == GA), cgv(GS, "mean_cost") > cgv(GD, "mean_cost"), cgv(GD, "mean_cost") > cgv(GA, "mean_cost"))
cb <- A$cbg_top
num("cbg1_bil", cb$total_bil_idr[1], f(cb$total_bil_idr[1], 1)); num("cbg1_n", cb$n_claims[1], f(cb$n_claims[1], 0))
num("cbg1_share", 100 * cb$total_bil_idr[1] / sum(cy$total_bil_idr), pct(100 * cb$total_bil_idr[1] / sum(cy$total_bil_idr), 1))
phys <- cb[cb$cbg %in% c("VENTILASI MEKANIKAL LONG TERM TANPA TRAKEOSTOMI BERAT", "AMPUTASI BERAT", "PROSEDUR SISTEM PERNAFASAN NON KOMPLEKS SEDANG"), ]
stopifnot(nrow(phys) == 3, all(phys$cbg %in% head(cb$cbg, 10)))
num("cbg_phys_n", sum(phys$n_claims), f(sum(phys$n_claims), 0)); num("cbg_phys_bil", sum(phys$total_bil_idr), f(sum(phys$total_bil_idr), 1))
pa <- A$pareto; pg <- function(p) ONE(pa$spend_share[pa$top_pct == p])
for (p in c(1, 5, 10, 20)) num(paste0("pareto", p), pg(p), pct(pg(p), 1))

## ---- RQ7 ---------------------------------------------------------------------------------------------------------------------------
sg <- trdf(A$ses_gradient, "segmen"); sgv <- function(s) ONE(sg$rate_per1000[sg$segmen == s])
num("ses_pbpu", sgv("PBPU, self-paying"), f(sgv("PBPU, self-paying"), 2)); num("ses_apbn", sgv("PBI national budget"), f(sgv("PBI national budget"), 2))
num("ses_ratio", sgv("PBPU, self-paying") / sgv("PBI national budget"), f(sgv("PBPU, self-paying") / sgv("PBI national budget"), 1))
stopifnot(identical(sort(sg$segmen[order(sg$rate_per1000)][1:2]), sort(c("PBI national budget", "PBI district budget"))))   # the two subsidised segments are the lowest
il <- trdf(A$served_rate_island, "island"); ilv <- function(i) ONE(il$rate_per100k[il$island == i])
for (k in list(c("sul", "Sulawesi"), c("bali", "Bali and Nusa Tenggara"), c("java", "Java"), c("kal", "Kalimantan"), c("sum", "Sumatra"), c("mp", "Maluku and Papua")))
  num(paste0("isl_", k[1]), ilv(k[2]), f(ilv(k[2]), 0))
stopifnot(which.min(il$rate_per100k) == which(il$island == "Maluku and Papua"), which.max(il$rate_per100k) == which(il$island == "Sulawesi"))
pr <- A$served_rate_prov[A$served_rate_prov$prov_name != "Tidak diketahui", ]; pr <- pr[order(-pr$rate_per100k), ]
num("prov_hi", pr$rate_per100k[1], f(pr$rate_per100k[1], 0)); num("prov_hi_name", 0, pr$prov_name[1]); num("prov_lo", pr$rate_per100k[nrow(pr)], f(pr$rate_per100k[nrow(pr)], 0)); num("prov_lo_name", 0, pr$prov_name[nrow(pr)])
num("prov_fold", pr$rate_per100k[1] / pr$rate_per100k[nrow(pr)], f(pr$rate_per100k[1] / pr$rate_per100k[nrow(pr)], 1))
b3 <- rev(tail(pr$prov_name, 3)); num("prov_bot3", 0, paste0(b3[1], ", ", b3[2], " and ", b3[3]))
dd <- A$district_prev
num("dist_n", sum(dd$raw_pts > 0), f(sum(dd$raw_pts > 0), 0)); num("dist_lt10", sum(dd$raw_pts < 10), f(sum(dd$raw_pts < 10), 0)); num("dist_med", median(dd$raw_pts), f(median(dd$raw_pts), 0))
num("w_max", max(pt$w), f(max(pt$w), 0)); num("w_mean", mean(pt$w), f(mean(pt$w), 1))   # the largest patient weight and the mean weight
