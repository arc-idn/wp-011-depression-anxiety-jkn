# Depression and anxiety in Indonesia’s National Health Insurance, 2015-2024

ARC Working Paper No. 11, version 1 (29 November 2026). ARC Research Center, Mental Health. ARC Working Papers, Volume 1, Issue 2 (Disease in JKN claims, 2015 to 2024).

- Paper page: https://arcinstitute.or.id/working-papers/11/
- Version 1 PDF: attached to the release [v1](https://github.com/arc-idn/wp-011-depression-anxiety-jkn/releases/tag/v1) (ARC-WP-011-v1.pdf)
- Licences: paper text and tables CC BY 4.0 (`LICENSE-text`), code MIT (`LICENSE`)

## The question

Depression and anxiety are leading contributors to the global burden of mental disorders (Santomauro et al., 2021). The 2018 national survey found depression in 6.1% of people aged 15 years and older. Among people with depression, 9.0% took medication or received medical treatment (Badan Penelitian dan Pengembangan Kesehatan, 2019). The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), pays for most health care. Little is known from JKN claims about how many people the scheme serves for depression, anxiety and stress reactions, where the patients are treated, whether the patients stay in care, what the care costs and which members are missing. The analysis described depression, anxiety and stress reactions in JKN claims from 2015 to 2024. Seven questions cover the number served and the comparison with community estimates, patient characteristics, level of care, continuity, admission and comorbidity, cost, and inequality.

<details><summary>Abstract</summary>

Background. Depression and anxiety are leading contributors to the global burden of mental disorders (Santomauro et al., 2021). The 2018 national survey found depression in 6.1% of people aged 15 years and older. Among people with depression, 9.0% took medication or received medical treatment (Badan Penelitian dan Pengembangan Kesehatan, 2019). The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), pays for most health care. Little is known from JKN claims about how many people the scheme serves for depression, anxiety and stress reactions, where the patients are treated, whether the patients stay in care, what the care costs and which members are missing. The analysis described depression, anxiety and stress reactions in JKN claims from 2015 to 2024. Seven questions cover the number served and the comparison with community estimates, patient characteristics, level of care, continuity, admission and comorbidity, cost, and inequality.

Methods. The analysis used the regular sample of the BPJS Kesehatan Sample Data, about one per cent of households, weighted to national projections. A patient was a member with at least one claim coded ICD-10 F32, F33, F40, F41 or F43 in primary care or in hospital. The cohort had 14,150 patients among 2,590,751 sampled members. The analysis described served patients and new patients per 100,000 members, diagnostic group and level of care. Measures also included visits per patient, retention, outpatient contact within 7 and 30 days of inpatient discharge, and comorbidity among 11,683 patients with a hospital claim. The analysis examined hospital spending based on the verified amount and inequality by membership segment, ward class, island and province. An anchor gate compared the sample with 50 published aggregates. The descriptive analysis compares the exhibits with seven hypotheses in the framework.

Findings. The weighted number of served patients rose from 50,011 in 2015 to 388,325 in 2024. The served rate rose from 31.9 to 139.8 per 100,000 members and was then 43.6 times lower than the Riskesdas estimate of depression. Anxiety and phobic disorders account for 57.3% of patients. Psychiatric specialists account for 86.0% of hospital claims, and 18.0% of patients are treated in primary care alone. Of the patients, 42.2% have one visit in ten years, and 68.1% of patients who could be observed appear in only one calendar year. Of inpatient discharges, 30.0% are followed by an outpatient contact within 30 days. Inpatient admissions account for 2.4% of hospital claims, and the mean stay is 8.3 days for depression against 4.1 for anxiety. Hospital claims cost IDR 2,207.6 billion based on the verified amount, with the costliest 1% of patients accounting for 17.2% of spending. The served rate is 7.54 per 1,000 self-paying members against 2.10 among centrally subsidised members, and 123 per 100,000 members in Maluku and Papua against 477 in Sulawesi. The sample reproduced all 50 published aggregates.

Interpretation. JKN claims describe a small and growing group of patients treated mainly in hospital specialist clinics. Most patients are seen once, and claims cannot show who needs care and is missing. The served rate is a floor under the disease because people who do not seek care or whose diagnosis is not coded are absent. Primary care carries a minority of claims, outpatient contact after discharge is incomplete, and access is lower for centrally subsidised members and in the east. Recorded comorbidity, mortality and follow-up are lower bounds because claims hold no contact outside the scheme and no record of dispensed medicines. Linking claims to dispensing records, death records, a community survey and data on district service supply would allow monitoring of continuity, the treatment gap and access.

Keywords: depression; anxiety; stress reaction; national health insurance; claims data; treatment gap; continuity of care; health care costs; health inequality; Indonesia; JKN

</details>

## This repository is the paper

This working paper is published as an open repository. Its text, the code that produces every number in it, and the aggregate tables that passed a disclosure check are here, so anyone can read, rerun, question and improve the analysis. Contributions take the place of peer review: open an issue to report an error or ask a question, or open a pull request with a correction. An ARC editor reviews and merges, and a merged contribution makes its author a co-author of the next version. Each tagged release `vK` is version K of the paper on the ARC website. See `CONTRIBUTING.md`.

## What is in the repository

| Folder | Contents |
|---|---|
| `paper/` | The Quarto source of the paper: `report_depression_anxiety_EN.qmd` with its chapters in `paper/sections/`, `_quarto.yml` and the reference list. The links `paper/R` point to the code it runs. |
| `code/` | The analysis code (16 scripts in R, with the style files of the render; 20 files in all). |
| `outputs/` | 4 aggregate tables behind the paper's exhibits that passed the disclosure check below. |
| `.env.example` | The names of the environment variables the code reads (paths and database settings). |

Paths to local folders and names of ARC machines in comments of the code and of the Quarto source were replaced by placeholders or environment variables; the analysis itself is unchanged.

**Not in the repository:** the restricted microdata and every file derived from individual records; 71 tables that did not pass the disclosure check (listed below); figure images, which the render draws again; workbooks that combine many tables; map boundary files; and internal working notes.

## Data access

**BPJS Kesehatan Sample Data (restricted).** The claims come from the BPJS Kesehatan Sample Data (Data Sampel BPJS Kesehatan), a sample of members of Indonesia's national health insurance scheme (JKN) with their primary care (FKTP) and hospital (FKRTL) claims, released by BPJS Kesehatan to registered researchers. Researchers apply to BPJS Kesehatan through its JKN data portal (linked from https://www.bpjs-kesehatan.go.id) or by a written request with a research proposal to the agency's public information office (PPID). The data are released under BPJS Kesehatan's terms of use, so ARC cannot share the files, and no row of them is in this repository.

## How to reproduce the paper

1. Obtain the data through the route above. Keep the files outside this repository, or under `data/`, which git ignores.
2. Install Quarto (1.4 or later); R (4.3 or later) with the packages the code loads (`DBI`, `RPostgres`, `bit64`, `dplyr`, `ggplot2`, `gt`, `jsonlite`, `knitr`, `lubridate`, `tibble`, `tidyr`, `writexl`).
3. Copy `.env.example` to `.Renviron` in the repository folder (or export the variables) and fill in the values.
4. If you work from a PostgreSQL copy of the sample, run the extraction scripts first; they read the connection settings from the `BPJS_DB_*` variables: `code/R/00_extract.R`, `code/R/sql_engine/01_engine_depression_anxiety.R`, `code/R/sql_engine/02_anchor_gate.R`.
5. The render reads intermediate files written by the analysis steps (`depression_anxiety_jkn_aggregates.rds`); these hold results computed from individual records and are not in the repository, so they are rebuilt from the data by the code.
6. Render the paper from the `paper/` folder: `cd paper && quarto render report_depression_anxiety_EN.qmd`. The header comment of `report_depression_anxiety_EN.qmd` describes the order of the steps. The render writes the tables behind the exhibits to `paper/outputs/`, which git ignores.
7. Compare the result with the version 1 PDF and with the tables in `outputs/`. If a number differs, open an issue.

On Windows, git may check out the folder links in `paper/` (`paper/R`) as small text files; copy the folders of the same name from `code/` into `paper/` instead.

**Round 3 suppression.** The published edition carries further suppression from the third independent disclosure review (29 November 2026) that the paper source does not make by itself: cells withheld so that a small cell cannot be recovered by subtraction, groups merged, sentences reworded, and figure bars and labels removed. After every render, `paper/disclosure/round3/apply_round3.py` applies these edits to the rendered page, before the disclosure gate (`paper/_quarto.yml`). A rerun reproduces the published exhibits only through these steps. The step fails closed: if the rerun's page no longer matches the page the suppression was written for, the render stops and the page is renamed `<name>.NOT-FOR-PUBLICATION.html`. Nothing from a rerun is republished without that review: compare the page with the published version at https://arcinstitute.or.id/working-papers/11/ and update the suppression first.

## Disclosure control in the code

No count of people, claims, episodes or deaths under 10 may reach the paper, and the code enforces the rule each time
the paper is rendered, not only in this version:

- `code/R/sdc.R` is sourced by the number register: a registered count of 1 to 9 prints as "fewer than 10" in the text
  (numbers that are not counts of people, such as medians of days or numbers of checks, are listed in `SDC_KEEP`), and
  `sdc_fold()` folds the categories of a bar chart that hold fewer than 10 into a larger category;
- `paper/disclosure/gate.py` runs after every render (post-render step in `paper/_quarto.yml`). In every table it
  writes a count under 10 as `<10`, a value computed from it as `n<10`, and a further cell as `withheld` where a total
  or another printed number would reveal the hidden count by subtraction; it then stops the render with an error when a
  count under 10 is still written in the text or in a figure label. The phrases it accepts (proportions, category labels,
  definitions) are listed in `paper/disclosure/allow.json`;
- `.github/workflows/disclosure.yml` runs the same gate on every push and pull request (`gate.py --tree .`).

The gate needs Python 3 with `beautifulsoup4` (`pip install -r paper/disclosure/requirements.txt`).

## Disclosure check of the tables

Every table of the analysis was checked before it entered `outputs/`, and anything the check could not verify was left out. A table is kept only when it holds aggregates, with no row-level or person-level column; when every row that carries a number also carries the raw number of people it describes and that number is 10 or more; when every count cell is 10 or more; when no share implies a group of fewer than 10 people; and when no cell can be recovered by subtracting it from a total or from another published number of the paper or of another table.

<details><summary>Tables in outputs/ (4)</summary>

- `outputs/tables/T09_cohort.csv`
- `outputs/tables/T18_care_mix.csv`
- `outputs/tables/T19_coverage.csv`
- `outputs/tables/framework_fig1.csv`

</details>

<details><summary>Tables available on request under the data owner's terms (71)</summary>

These tables were withheld because the check could not verify them; they are available on request under the data owner's terms (partnership@arcinstitute.or.id).

- `_numbers.csv`
- `tables/F01_strata.csv`
- `tables/F02_prevalence.csv`
- `tables/F03_incidence.csv`
- `tables/F04_specialist_share.csv`
- `tables/F05_care_mix.csv`
- `tables/F06_utilisation.csv`
- `tables/F07_visit_band.csv`
- `tables/F08_fuh.csv`
- `tables/F09_los.csv`
- `tables/F10_comorbid.csv`
- `tables/F11_cost_year.csv`
- `tables/F12_pareto.csv`
- `tables/F13_representation.csv`
- `tables/F14_ses.csv`
- `tables/F15_province.csv`
- `tables/F16_group_by_year.csv`
- `tables/F17_age_sex.csv`
- `tables/F18_fktp_rate.csv`
- `tables/F19_retention.csv`
- `tables/F20_severity.csv`
- `tables/F21_comorbid_count.csv`
- `tables/F22_unit_cost.csv`
- `tables/F23_cost_group.csv`
- `tables/F24_island.csv`
- `tables/F25_projection.csv`
- `tables/T01_gate.csv`
- `tables/T02_reading.csv`
- `tables/T03_holdout.csv`
- `tables/T04_probe.csv`
- `tables/T05_assertions.csv`
- `tables/T06_prov_mismatch.csv`
- `tables/T07_projection.csv`
- `tables/T08_projection_detail.csv`
- `tables/T10_excluded.csv`
- `tables/T11_strata.csv`
- `tables/T12_subtype.csv`
- `tables/T13_overlap.csv`
- `tables/T14_table1.csv`
- `tables/T15_prevalence.csv`
- `tables/T16_gap.csv`
- `tables/T17_specialist.csv`
- `tables/T20_fktp_year.csv`
- `tables/T21_fktp_dx.csv`
- `tables/T22_referral.csv`
- `tables/T23_referrer.csv`
- `tables/T24_visit_band.csv`
- `tables/T25_continuity.csv`
- `tables/T26_retention.csv`
- `tables/T27_fuh.csv`
- `tables/T28_selfharm.csv`
- `tables/T29_setting.csv`
- `tables/T30_severity.csv`
- `tables/T31_los.csv`
- `tables/T32_los_class.csv`
- `tables/T33_mortality.csv`
- `tables/T34_comorbid.csv`
- `tables/T35_comorbid_count.csv`
- `tables/T36_cost_year.csv`
- `tables/T37_cost_category.csv`
- `tables/T38_cost_group.csv`
- `tables/T39_cbg.csv`
- `tables/T40_pareto.csv`
- `tables/T41_representation.csv`
- `tables/T42_ses.csv`
- `tables/T43_province.csv`
- `tables/T44_island.csv`
- `tables/T45_district.csv`
- `tables/T46_defects.csv`
- `tables/T47_reproducibility.csv`
- `tables/headline.csv`

</details>

## How to cite

ARC Research Center, Mental Health (2026). *Depression and anxiety in Indonesia’s National Health Insurance, 2015-2024* (ARC Working Paper No. 11, version 1). ARC Institute. https://arcinstitute.or.id/working-papers/11/

`CITATION.cff` holds the same reference in a form GitHub and reference managers read.

## Licences

The code in `code/` is released under the MIT licence (`LICENSE`). The paper text in `paper/` and the tables in `outputs/` are released under the Creative Commons Attribution 4.0 International licence (`LICENSE-text`). The data themselves belong to their owners and are not covered by either licence.
