# Step 7. Figures of the paper, one function per figure. Each returns the ggplot that its chunk in the text prints; the title, the note and the source of each
# figure are written in its caption in the text. Reads the objects of R/03_load.R and R/06_numbers.R, the chart theme and the colours of R/04_house.R; every figure
# also writes the numbers it shows to outputs/tables/<name>.csv (the F files of the earlier edition keep their names). The axes are black lines on every chart (theme_arc).

# ---- Conceptual framework: no data ----------------------------------------------------------------------------------------------
# the pathway of a person with depression, anxiety or a stress reaction in JKN and what claims record at each step; reads nothing; writes outputs/tables/framework_fig1.csv.
f_framework <- function() {
  wrap <- function(x, w = 17) vapply(x, function(s) paste(strwrap(s, w), collapse = "\n"), "")
  step <- c("Symptoms in the community", "Contact with primary care (FKTP)", "Referral or direct access to a hospital (FKRTL)", "Hospital care: clinic, psychiatric specialist, admission", "Care over the years")
  seen <- c("Not recorded: only the person who reaches a covered service appears", "Diagnosis in a primary-care claim; capitation, so no fee per visit",
            "Referral number and type of the referring facility", "Diagnoses, level and type of facility, case-mix group, stay and verified amount", "Years with a claim, outpatient contact after discharge, death in hospital, cost")
  hyp  <- c("H1, H2", "H3", "H3, H7", "H5, H6", "H4")
  xmin <- 1 + (0:4) * 19.8; w <- 17.8
  top  <- data.frame(x0 = xmin, x1 = xmin + w, y0 = 46, y1 = 66, lab = wrap(step), tag = hyp)
  mid  <- data.frame(x0 = xmin, x1 = xmin + w, y0 = 18, y1 = 38, lab = wrap(seen))
  out  <- data.frame(x0 = 1, x1 = 99, y0 = 1, y1 = 15.5,
    lab = "Outside claims: people with symptoms who do not seek care, depression recorded as a physical complaint, medicines dispensed, psychotherapy and care paid out of pocket or outside JKN, contact after discharge outside claims, deaths outside hospital")
  addXL("framework_fig1", rbind(data.frame(row = "pathway", label = step), data.frame(row = "recorded in claims", label = seen), data.frame(row = "outside claims", label = out$lab)))
  sz <- 3.5
  ggplot2::ggplot() +
    ggplot2::geom_rect(data = top, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5) +
    ggplot2::geom_text(data = top, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = lab), size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::geom_text(data = top, ggplot2::aes(x = (x0 + x1) / 2, y = 69.5, label = tag), size = sz, fontface = "bold", colour = "black") +
    ggplot2::geom_segment(data = top[-5, ], ggplot2::aes(x = x1, xend = x1 + 2, y = 56, yend = 56), colour = "black", linewidth = 0.5,
                          arrow = grid::arrow(length = grid::unit(2.2, "mm"), type = "closed")) +
    ggplot2::geom_segment(data = top, ggplot2::aes(x = (x0 + x1) / 2, xend = (x0 + x1) / 2, y = y0, yend = 38), colour = "black", linewidth = 0.4, linetype = "22") +
    ggplot2::geom_rect(data = mid, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5) +
    ggplot2::geom_text(data = mid, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = lab), size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::geom_rect(data = out, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5, linetype = "22") +
    ggplot2::geom_text(data = out, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = vapply(lab, function(s) paste(strwrap(s, 80), collapse = "\n"), "")),
                       size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::scale_x_continuous(limits = c(0, 100), expand = c(0, 0)) + ggplot2::scale_y_continuous(limits = c(0, 72), expand = c(0, 0)) +
    ggplot2::theme_void() + ggplot2::theme(plot.background = ggplot2::element_rect(fill = "white", colour = NA), plot.margin = ggplot2::margin(4, 4, 4, 4))
}

# Figure: The sampling weight over-projects in most provinces and under-projects in a few. Reads GATE; black axes, report
# palette; writes outputs/tables/F25_projection.csv with the plotted numbers.
f_projection <- function() {
  pjf <- GATE$projection
  addXL("F25_projection", pjf)
  ggplot(pjf, aes(x=reorder(factor(prov), ratio), y=ratio)) +
    geom_hline(yintercept=1, colour=SLATE) +
    geom_col(fill=NAVY, width=.7) +
    scale_y_continuous(limits=c(0,1.45), expand=expansion(mult=c(0,.04))) +
    labs(x="Province code", y="Projected over published") + th(10)
}

# Figure: Anxiety, not depression, is the larger served group. Reads A$strata_patient; black axes, report palette; writes
# outputs/tables/F01_strata.csv with the plotted numbers.
f_strata <- function() {
  d <- A$strata_patient |> trdf() |> mutate(grp=factor(grp, levels=rev(grp)))
  addXL("F01_strata", d)
  ggplot(d, aes(pct_w, grp)) + geom_col(fill=NAVY, width=.6) +
    geom_text(aes(label=sprintf("%.1f%%  (n=%s)", pct_w, fmt(raw))), hjust=-0.05, size=3.6, colour=NAVY) +
    scale_x_continuous(limits=c(0,82), expand=expansion(mult=c(0,.02))) +
    labs(x="Per cent of cohort", y=NULL) + th()
}

# Figure: Served common mental disorder per 100,000 JKN members, 2015 to 2024. Reads pv; black axes, report palette; writes
# outputs/tables/F02_prevalence.csv with the plotted numbers.
f_prev <- function() {
  addXL("F02_prevalence", pv)
  ggplot(pv, aes(yr, rate)) +
    annotate("rect", xmin=2019.6, xmax=2021.4, ymin=-Inf, ymax=Inf, fill=SLATE, alpha=.09) +
    annotate("text", x=2020.5, y=max(pv$rate)*.97, label="COVID-19", size=3.3, colour=SLATE) +
    geom_line(colour=NAVY, linewidth=1.1) + geom_point(colour=NAVY, size=2.6) +
    geom_text(aes(label=sprintf("%.1f", rate)), vjust=-1.05, size=3.3, colour=NAVY) +
    scale_x_continuous(breaks=2015:2024) +
    scale_y_continuous(limits=c(0,NA), expand=expansion(mult=c(0,.14))) +
    labs(x=NULL, y="Patients per 100,000 members") + th()
}

# Figure: Anxiety is pulling away from depression in the served population. Reads A$grp_year; black axes, report palette; writes
# outputs/tables/F16_group_by_year.csv with the plotted numbers.
f_mix_time <- function() {
  gy <- A$grp_year |> trdf(c("grp"))
  addXL("F16_group_by_year", gy)
  ggplot(gy, aes(yr, wt_pts/1000, colour=grp)) +
    geom_line(linewidth=1.05) + geom_point(size=2) +
    scale_colour_manual(values=c(NAVY, TEAL, AMBER)) + scale_x_continuous(breaks=2015:2024) +
    scale_y_continuous(limits=c(0,NA), expand=expansion(mult=c(0,.1))) +
    labs(x=NULL, y="Weighted patients (thousands)") + th() + guides(colour=guide_legend(nrow=2))
}

# Figure: First-ever common mental disorder claims per 100,000 members. Reads A$incidence; black axes, report palette; writes
# outputs/tables/F03_incidence.csv with the plotted numbers.
f_incidence <- function() {
  inc <- A$incidence |> mutate(rate=per100k(wt_new, yr))
  addXL("F03_incidence", inc)
  ggplot(inc, aes(yr, rate)) + geom_col(fill=BLUE, width=.68) +
    geom_text(aes(label=sprintf("%.1f", rate)), vjust=-0.6, size=3.2, colour=NAVY) +
    scale_x_continuous(breaks=2016:2024) +
    scale_y_continuous(limits=c(0,NA), expand=expansion(mult=c(0,.14))) +
    labs(x=NULL, y="New patients per 100,000") + th()
}

# Figure: Served common mental disorder peaks in the thirties and forties, not in old age. Reads A$age_sex; black axes, report
# palette; writes outputs/tables/F17_age_sex.csv with the plotted numbers.
f_agesex <- function() {
  asx <- A$age_sex |> trdf(c("sex_lab")) |> group_by(sex_lab) |> mutate(pct=100*wt_pts/sum(wt_pts)) |> ungroup()
  addXL("F17_age_sex", asx)
  ggplot(asx, aes(age_kat, pct, fill=sex_lab)) +
    geom_col(position=position_dodge(width=.72), width=.66) +
    geom_text(aes(label=sprintf("%.1f", pct)), position=position_dodge(width=.72), vjust=-0.5, size=3, colour=NAVY) +
    scale_fill_manual(values=c(NAVY, TEAL)) +
    scale_y_continuous(limits=c(0,NA), expand=expansion(mult=c(0,.14))) +
    labs(x="Age group", y="Per cent within sex") + th()
}

# Figure: The share of hospital mental-health claims handled by a psychiatric specialist has risen every period. Reads sy; black
# axes, report palette; writes outputs/tables/F04_specialist_share.csv with the plotted numbers.
f_spec <- function() {
  addXL("F04_specialist_share", sy)
  ggplot(sy, aes(yr, pct_spec)) +
    geom_col(fill=AMBER, width=.66) +
    geom_text(aes(label=sprintf("%.1f", pct_spec)), vjust=-0.6, size=3.3, colour=NAVY) +
    geom_text(aes(label=sprintf("n=%s", fmt(raw_spec)), y=pct_spec*.5), size=2.2, colour="white") +
    scale_x_continuous(breaks=2015:2024) +
    scale_y_continuous(limits=c(0,100), expand=expansion(mult=c(0,.04))) +
    labs(x=NULL, y="Psychiatric specialist share of hospital claims (%)") + th()
}

# Figure: Fewer than one patient in five is managed in primary care alone. Reads A$care_setting_mix; black axes, report palette;
# writes outputs/tables/F05_care_mix.csv with the plotted numbers.
f_care_mix <- function() {
  cmf <- A$care_setting_mix |> trdf() |> arrange(pct) |> mutate(care_path=factor(care_path, levels=care_path))
  addXL("F05_care_mix", cmf)
  ggplot(cmf, aes(pct, care_path)) + geom_col(fill=NAVY, width=.58) +
    geom_text(aes(label=sprintf("%.1f%%", pct)), hjust=-0.08, size=3.8, colour=NAVY) +
    scale_x_continuous(limits=c(0,46), expand=expansion(mult=c(0,.02))) +
    labs(x="Per cent of cohort", y=NULL) + th()
}

# Figure: Hospital outpatient volume dominates and grows fastest. Reads A$util_year; black axes, report palette; writes
# outputs/tables/F06_utilisation.csv with the plotted numbers.
f_util <- function() {
  uf <- A$util_year |> trdf(c("level"))
  addXL("F06_utilisation", uf)
  ggplot(uf, aes(yr, wt_visits/1000, colour=level)) +
    geom_line(linewidth=1) + geom_point(size=2) +
    scale_colour_manual(values=c(NAVY, TEAL, AMBER)) + scale_x_continuous(breaks=2015:2024) +
    scale_y_continuous(limits=c(0,NA), expand=expansion(mult=c(0,.08))) +
    labs(x=NULL, y="Weighted visits (thousands)") + th()
}

# Figure: Primary-care contact for common mental disorder per 100,000 members. Reads A$fktp_year; black axes, report palette;
# writes outputs/tables/F18_fktp_rate.csv with the plotted numbers.
f_fktp_rate <- function() {
  fyf <- A$fktp_year |> mutate(rate=per100k(wt, yr))
  addXL("F18_fktp_rate", fyf)
  ggplot(fyf, aes(yr, rate)) + geom_col(fill=PLUM, width=.66) +
    geom_text(aes(label=sprintf("%.1f", rate)), vjust=-0.6, size=3.2, colour=NAVY) +
    scale_x_continuous(breaks=2015:2024) +
    scale_y_continuous(limits=c(0,NA), expand=expansion(mult=c(0,.14))) +
    labs(x=NULL, y="Patients per 100,000 members") + th()
}

# Figure: The modal patient is seen once and never again. Reads pt; black axes, report palette; writes
# outputs/tables/F07_visit_band.csv with the plotted numbers.
f_visit_band <- function() {
  vbf <- pt |> mutate(band=cut(visits_total, breaks=c(0,1,2,4,9,Inf),
                               labels=c("1","2","3-4","5-9","10+"))) |>
    count(band, name="n") |> mutate(pct=100*n/sum(n))
  addXL("F07_visit_band", vbf)
  ggplot(vbf, aes(band, pct)) + geom_col(fill=TEAL, width=.6) +
    geom_text(aes(label=sprintf("%.1f%%", pct)), vjust=-0.6, size=3.8, colour=NAVY) +
    geom_text(aes(label=sprintf("n=%s", fmt(n)), y=pct*.5), size=3, colour="white") +
    scale_y_continuous(limits=c(0,50), expand=expansion(mult=c(0,.06))) +
    labs(x="Visits across the decade", y="Per cent of cohort") + th()
}

# Figure: Two thirds of patients appear in a single calendar year and never return. Reads A$retention_summary; black axes,
# report palette; writes outputs/tables/F19_retention.csv with the plotted numbers.
f_retention <- function() {
  ret <- data.frame(
    Group=factor(c("Seen again in a later year","Seen in one calendar year only"),
                 levels=c("Seen again in a later year","Seen in one calendar year only")),
    n=c(round(A$retention_summary$n_eligible*A$retention_summary$pct_retained/100),
        A$retention_summary$n_single_year))
  ret$pct <- 100*ret$n/sum(ret$n)
  addXL("F19_retention", ret)
  ggplot(ret, aes(x="", y=pct, fill=Group)) + geom_col(width=.45) + coord_flip() +
    geom_text(aes(label=sprintf("%.1f%%", pct)), position=position_stack(vjust=.5), colour="white", size=4.2) +
    scale_fill_manual(values=c(TEAL, RED)) +
    labs(x=NULL, y="Per cent of patients") + th() + theme(axis.text.y=element_blank())
}

# Figure: Seven in ten psychiatric discharges have no outpatient contact within a month. Reads A$fuh; black axes, report
# palette; writes outputs/tables/F08_fuh.csv with the plotted numbers.
f_fuh <- function() {
  fhf <- data.frame(window=factor(c("Within 7 days","Within 30 days","No contact within 30 days"),
                                  levels=c("Within 7 days","Within 30 days","No contact within 30 days")),
                    pct=c(A$fuh$pct_fuh7, A$fuh$pct_fuh30 - A$fuh$pct_fuh7, 100 - A$fuh$pct_fuh30))
  addXL("F08_fuh", fhf)
  ggplot(fhf, aes(x="", y=pct, fill=window)) + geom_col(width=.5) + coord_flip() +
    geom_text(aes(label=sprintf("%.1f%%", pct)), position=position_stack(vjust=.5), colour="white", size=4) +
    scale_fill_manual(values=c(GREEN, TEAL, RED)) +
    labs(x=NULL, y="Per cent of discharges") + th() + theme(axis.text.y=element_blank())
}

# Figure: N per cent of the inpatient episodes with a recorded severity are coded mild. Reads A$severity_inp; black axes, report
# palette; writes outputs/tables/F20_severity.csv with the plotted numbers.
f_severity <- function() {
  svf <- A$severity_inp |> trdf(c("sev_lab"))
  addXL("F20_severity", svf)
  ggplot(svf, aes(x=factor(sev_lab, levels=sev_lab), y=pct)) + geom_col(fill=SLATE, width=.5) +
    geom_text(aes(label=sprintf("%.1f%%  (n=%s)", pct, fmt(raw))), vjust=-0.6, size=3.6, colour=NAVY) +
    scale_y_continuous(limits=c(0,95), expand=expansion(mult=c(0,.06))) +
    labs(x=NULL, y="Per cent of episodes") + th()
}

# Figure: Depression admissions run twice as long as anxiety admissions. Reads A$los; black axes, report palette; writes
# outputs/tables/F09_los.csv with the plotted numbers.
f_los <- function() {
  lf <- A$los |> trdf(c("grp")) |> arrange(mean_los) |> mutate(grp=factor(grp, levels=grp))
  addXL("F09_los", lf)
  ggplot(lf, aes(mean_los, grp)) + geom_col(fill=BLUE, width=.55) +
    geom_text(aes(label=sprintf("%.1f days  (n=%s)", mean_los, fmt(n_inp))), hjust=-0.04, size=3.4, colour=NAVY) +
    scale_x_continuous(limits=c(0,11.5), expand=expansion(mult=c(0,.02))) +
    labs(x="Mean days", y=NULL) + th()
}

# Figure: N of the patients with a hospital claim carry none of the five tracked conditions. Reads A$comorbid_count; black axes,
# report palette; writes outputs/tables/F21_comorbid_count.csv with the plotted numbers.
f_comorbid_count <- function() {
  ccf <- A$comorbid_count
  addXL("F21_comorbid_count", ccf)
  ggplot(ccf, aes(factor(n_komorbid, levels=n_komorbid), pct)) +
    geom_col(fill=BLUE, width=.58) +
    geom_text(aes(label=sprintf("%.1f%%", pct)), vjust=-0.6, size=3.8, colour=NAVY) +
    scale_y_continuous(limits=c(0,68), expand=expansion(mult=c(0,.06))) +
    labs(x="Number of comorbidities", y="Per cent of patients") + th()
}

# Figure: One patient in N with a hospital claim also carries a psychosis code. Reads A$comorbid; black axes, report palette;
# writes outputs/tables/F10_comorbid.csv with the plotted numbers.
f_comorbid <- function() {
  cmf <- A$comorbid |> trdf(c("komorbid")) |> arrange(pct) |> mutate(komorbid=factor(komorbid, levels=komorbid))
  addXL("F10_comorbid", cmf)
  ggplot(cmf, aes(pct, komorbid)) + geom_col(fill=TEAL, width=.62) +
    geom_text(aes(label=sprintf("%.1f%%", pct)), hjust=-0.08, size=3.4, colour=NAVY) +
    scale_x_continuous(limits=c(0,36), expand=expansion(mult=c(0,.02))) +
    labs(x="Per cent of patients with a hospital claim", y=NULL) + th()
}

# Figure: Total spend on common mental disorders, billion rupiah. Reads A$cost_year; black axes, report palette; writes
# outputs/tables/F11_cost_year.csv with the plotted numbers.
f_cost <- function() {
  addXL("F11_cost_year", A$cost_year)
  p1 <- ggplot(A$cost_year, aes(yr, total_bil_idr)) + geom_col(fill=GREEN, width=.66) +
    geom_text(aes(label=fmt(total_bil_idr)), vjust=-0.6, size=3.1, colour=NAVY) +
    scale_x_continuous(breaks=2015:2024) + scale_y_continuous(limits=c(0,NA), expand=expansion(mult=c(0,.16))) +
    labs(x=NULL, y=NULL) + th(11)
  p2 <- ggplot(A$cost_year, aes(yr, median_cost/1e3)) +
    geom_line(colour=AMBER, linewidth=1.1) + geom_point(colour=AMBER, size=2.2) +
    scale_x_continuous(breaks=2015:2024) + scale_y_continuous(limits=c(0,NA), expand=expansion(mult=c(0,.12))) +
    labs(x=NULL, y=NULL) + th(11)
  p1 / p2
}

# Figure: One admission costs what twenty-five outpatient contacts cost. Reads A$cost_setting; black axes, report palette;
# writes outputs/tables/F22_unit_cost.csv with the plotted numbers.
f_unit_cost <- function() {
  uc <- A$cost_setting |> trdf(c("kategori")) |> arrange(mean_cost) |>
    mutate(kategori=factor(kategori, levels=kategori))
  addXL("F22_unit_cost", uc)
  ggplot(uc, aes(mean_cost/1e6, kategori)) + geom_col(fill=AMBER, width=.55) +
    geom_text(aes(label=sprintf("%.2f m  (n=%s)", mean_cost/1e6, fmt(n_claims))), hjust=-0.05, size=3.4, colour=NAVY) +
    scale_x_continuous(limits=c(0,6.6), expand=expansion(mult=c(0,.02))) +
    labs(x="Million IDR per claim", y=NULL) + th()
}

# Figure: Spending by diagnostic group tracks volume, not severity. Reads A$cost_group; black axes, report palette; writes
# outputs/tables/F23_cost_group.csv with the plotted numbers.
f_cost_group <- function() {
  cgf <- A$cost_group |> trdf(c("grp")) |> arrange(total_bil_idr) |> mutate(grp=factor(grp, levels=grp))
  addXL("F23_cost_group", cgf)
  ggplot(cgf, aes(total_bil_idr, grp)) + geom_col(fill=GREEN, width=.55) +
    geom_text(aes(label=sprintf("%s bn  (n=%s claims)", fmt(total_bil_idr), fmt(n_claims))), hjust=-0.04, size=3.3, colour=NAVY) +
    scale_x_continuous(limits=c(0,max(cgf$total_bil_idr)*1.5), expand=expansion(mult=c(0,.02))) +
    labs(x="Billion IDR", y=NULL) + th()
}

# Figure: The costliest one per cent of patients absorb a sixth of all mental-health spending. Reads A$pareto; black axes,
# report palette; writes outputs/tables/F12_pareto.csv with the plotted numbers.
f_pareto <- function() {
  addXL("F12_pareto", A$pareto)
  ggplot(A$pareto, aes(factor(top_pct), spend_share)) + geom_col(fill=PLUM, width=.55) +
    geom_text(aes(label=sprintf("%.1f%%", spend_share)), vjust=-0.6, size=4, colour=NAVY) +
    scale_y_continuous(limits=c(0,84), expand=expansion(mult=c(0,.06))) +
    labs(x="Top share of patients (%)", y="Share of spend (%)") + th()
}

# Figure: Subsidised members and class III wards are the most under-represented among served patients. Reads A$repr_index; black
# axes, report palette; writes outputs/tables/F13_representation.csv with the plotted numbers.
f_repr <- function() {
  rf <- A$repr_index |> trdf(c("char","level")) |>
    filter(char %in% c("Membership segment","Ward class","Island")) |>
    arrange(repr) |> mutate(lab=paste0(level, "  (", char, ")"), lab=factor(lab, levels=lab))
  addXL("F13_representation", rf)
  ggplot(rf, aes(repr, lab, fill=repr>1)) + geom_col(width=.66) + geom_vline(xintercept=1, colour=SLATE) +
    scale_fill_manual(values=c(RED, TEAL), guide="none") +
    geom_text(aes(label=sprintf("%.2f", repr), hjust=ifelse(repr>1,-0.2,1.2), colour=repr>1), size=3.3) +
    scale_colour_manual(values=c(`TRUE`=NAVY, `FALSE`="white"), guide="none") +
    scale_x_continuous(limits=c(0,2.4), expand=expansion(mult=c(0,.02))) +
    labs(x="Representation ratio", y=NULL) + th(11)
}

# Figure: Self-paying members reach mental-health care at three and a half times the subsidised rate. Reads A$ses_gradient;
# black axes, report palette; writes outputs/tables/F14_ses.csv with the plotted numbers.
f_ses <- function() {
  sgf <- A$ses_gradient |> trdf(c("segmen")) |> arrange(rate_per1000) |> mutate(segmen=factor(segmen, levels=segmen))
  addXL("F14_ses", sgf)
  ggplot(sgf, aes(rate_per1000, segmen, fill=tr(pbi))) + geom_col(width=.62) +
    scale_fill_manual(values=c(NAVY, AMBER)) +
    geom_text(aes(label=sprintf("%.2f", rate_per1000)), hjust=-0.12, size=3.5, colour=NAVY) +
    scale_x_continuous(limits=c(0,9), expand=expansion(mult=c(0,.02))) +
    labs(x="Patients per 1,000 members", y=NULL) + th()
}

# Figure: Maluku and Papua are served at a quarter of the Sulawesi rate. Reads A$served_rate_island; black axes, report palette;
# writes outputs/tables/F24_island.csv with the plotted numbers.
f_island <- function() {
  ilf <- A$served_rate_island |> trdf(c("island")) |> arrange(rate_per100k) |>
    mutate(island=factor(island, levels=island))
  addXL("F24_island", ilf)
  ggplot(ilf, aes(rate_per100k, island)) + geom_col(fill=TEAL, width=.6) +
    geom_text(aes(label=fmt(rate_per100k)), hjust=-0.12, size=3.6, colour=NAVY) +
    scale_x_continuous(limits=c(0,560), expand=expansion(mult=c(0,.02))) +
    labs(x="Patients per 100,000 members", y=NULL) + th()
}

# Figure: Provincial served rates span more than thirteenfold and must be read as detection, not burden. Reads
# A$served_rate_prov; black axes, report palette; writes outputs/tables/F15_province.csv with the plotted numbers.
f_prov <- function() {
  pp <- A$served_rate_prov |> filter(prov_name!="Tidak diketahui") |> trdf(c("island")) |>
    arrange(rate_per100k) |> mutate(prov_name=factor(prov_name, levels=prov_name))
  addXL("F15_province", pp)
  ggplot(pp, aes(rate_per100k, prov_name, fill=island)) + geom_col(width=.68) +
    scale_fill_manual(values=PAL) + scale_x_continuous(expand=expansion(mult=c(0,.05))) +
    labs(x="Patients per 100,000 members", y=NULL) + th(11)
}

