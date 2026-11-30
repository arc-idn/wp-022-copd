# Chronic Obstructive Pulmonary Disease in National Health Insurance, 2015-2024

ARC Working Paper No. 22, version 1 (29 November 2026). ARC Research Center, Non-Communicable Diseases. ARC Working Papers, Volume 1, Issue 2 (Disease in JKN claims, 2015 to 2024).

- Paper page: https://arcinstitute.or.id/working-papers/22/
- Version 1 PDF: attached to the release [v1](https://github.com/arc-idn/wp-022-copd/releases/tag/v1) (ARC-WP-022-v1.pdf)
- Licences: paper text and tables CC BY 4.0 (`LICENSE-text`), code MIT (`LICENSE`)

## The question

Chronic obstructive pulmonary disease (COPD) is a leading chronic respiratory disease worldwide, with tobacco smoking as the main risk factor (Adeloye et al., 2022; Safiri et al., 2022). Little is known from JKN claims about how many patients with COPD the scheme serves, how the patients move between primary care and hospital, how often the patients are admitted, readmitted or die in hospital, what the care costs and whether the care reaches every membership segment and province. The study described patients with COPD served by JKN from 2015 to 2024.

<details><summary>Abstract</summary>

Background. Chronic obstructive pulmonary disease (COPD) is a leading chronic respiratory disease worldwide, with tobacco smoking as the main risk factor (Adeloye et al., 2022; Safiri et al., 2022). Little is known from JKN claims about how many patients with COPD the scheme serves, how the patients move between primary care and hospital, how often the patients are admitted, readmitted or die in hospital, what the care costs and whether the care reaches every membership segment and province. The study described patients with COPD served by JKN from 2015 to 2024.

Methods. The analysis used the regular sample of the BPJS Kesehatan Sample Data, a one per cent sample of households. The sample included 77,508 patients with a claim coded J40 to J44 in primary care or in hospital, weighted to 6.2 million patients in the national projection of JKN members. The analysis counted patients served each year and calculated the rate per 100,000 members. The study described patients by age, sex, diagnostic group and province, as well as levels of care, admissions, readmissions within 30 days and deaths in hospital. The analysis also described conditions recorded in hospital claims, referrals to hospital and the verified amount of hospital claims. The analysis compared cumulative rates by membership segment and province. A separate comparison examined the rate of patients served by province alongside smoking among adults in the Riskesdas of 2018 and the National Health Survey of 2023.

Findings. The weighted number of patients served rose from 459,408 in 2015 to 1,315,927 in 2024, and the rate rose from 293 to 474 per 100,000 members. Of the patients, 52.1% were seen in hospital only, 26.0% in primary care only and 21.9% at both levels. Only 4.2% of the hospital patients had a claim for a pulmonary function test. In the sample, 5.2% of the admissions were followed by readmission within 30 days, and 4.5% of the admissions ended in death, with a share of 8.5% at 75 years or more. Among hospital patients, 34.1% had hypertension recorded and 16.5% carried three or more of five conditions. The verified amount of hospital claims was IDR 2,448.3 billion in 2024 against IDR 1,583.3 billion in 2019. The costliest 10% of patients accounted for 50.8% of the amount. The cumulative rate per 1,000 members was 41.3 among non-workers against 11.9 in the subsidised segment of regional budgets. Smoking was 57.8% among men and 1.3% among women in 2023, and the rate of patients served by province showed no rank correlation with smoking (-0.02).

Interpretation. JKN serves a growing number of patients with COPD, most of them in hospital, and the claims show a diagnosis that rarely rests on a lung function test, a heavy load of other chronic disease and hospital spending that rose after 2021, but the claims cannot show how much of the COPD in the community goes undiagnosed. The number served is a lower bound of the COPD in the community, the cohort includes patients coded as bronchitis not specified, who are 42.4% of the weighted patients, and the admissions count every admission with a COPD code. Lung function test results, each patient’s smoking status and return to primary care, and annual membership counts by segment and province would show whether care matches need.

Keywords: chronic obstructive pulmonary disease; national health insurance; claims data; hospital admission; health care costs; smoking; health inequality; Indonesia; JKN

</details>

## This repository is the paper

This working paper is published as an open repository. Its text, the code that produces every number in it, and the aggregate tables that passed a disclosure check are here, so anyone can read, rerun, question and improve the analysis. Contributions take the place of peer review: open an issue to report an error or ask a question, or open a pull request with a correction. An ARC editor reviews and merges, and a merged contribution makes its author a co-author of the next version. Each tagged release `vK` is version K of the paper on the ARC website. See `CONTRIBUTING.md`.

## What is in the repository

| Folder | Contents |
|---|---|
| `paper/` | The Quarto source of the paper: `report_copd_EN.qmd` with its chapters in `paper/sections/`, `_quarto.yml` and the reference list. The links `paper/R` point to the code it runs. |
| `code/` | The analysis code (18 scripts in R, Python, with the style files of the render; 23 files in all). |
| `outputs/` | 10 aggregate tables behind the paper's exhibits that passed the disclosure check below. |
| `.env.example` | The names of the environment variables the code reads (paths and database settings). |

Paths to local folders and names of ARC machines in comments of the code and of the Quarto source were replaced by placeholders or environment variables; the analysis itself is unchanged.

**Not in the repository:** the restricted microdata and every file derived from individual records; 88 tables that did not pass the disclosure check (listed below); figure images, which the render draws again; workbooks that combine many tables; map boundary files; and internal working notes.

## Data access

**BPJS Kesehatan Sample Data (restricted).** The claims come from the BPJS Kesehatan Sample Data (Data Sampel BPJS Kesehatan), a sample of members of Indonesia's national health insurance scheme (JKN) with their primary care (FKTP) and hospital (FKRTL) claims, released by BPJS Kesehatan to registered researchers. Researchers apply to BPJS Kesehatan through its JKN data portal (linked from https://www.bpjs-kesehatan.go.id) or by a written request with a research proposal to the agency's public information office (PPID). The data are released under BPJS Kesehatan's terms of use, so ARC cannot share the files, and no row of them is in this repository.

**Indonesia Health Survey 2023 (SKI 2023) and Riskesdas (restricted).** The survey microdata are released by the Ministry of Health's Health Policy Agency (BKPK) on request through its data service (https://layanandata.kemkes.go.id), under the Ministry's terms of use. No row of the survey files is in this repository.

## How to reproduce the paper

1. Obtain the data through the route above. Keep the files outside this repository, or under `data/`, which git ignores.
2. Install Quarto (1.4 or later); R (4.3 or later) with the packages the code loads (`DBI`, `RPostgres`, `bit64`, `dplyr`, `ggplot2`, `ggrepel`, `gt`, `haven`, `jsonlite`, `knitr`, `lubridate`, `ragg`, `rmapshaper`, `sf`, `svglite`, `tibble`, `tidyr`, `writexl`); Python 3.
3. Copy `.env.example` to `.Renviron` in the repository folder (or export the variables) and fill in the values; `ARC_DATAVERSE` points to the folder that holds the data files.
4. If you work from a PostgreSQL copy of the sample, run the extraction scripts first; they read the connection settings from the `BPJS_DB_*` variables: `code/R/00_extract_comorbid.R`, `code/R/engine_copd.R`.
5. The render reads intermediate files written by the analysis steps (`copd_riskesdas.rds`); these hold results computed from individual records and are not in the repository, so they are rebuilt from the data by the code.
6. Render the paper from the `paper/` folder: `cd paper && quarto render report_copd_EN.qmd`. The header comment of `report_copd_EN.qmd` describes the order of the steps. The render writes the tables behind the exhibits to `paper/outputs/`, which git ignores.
7. Compare the result with the version 1 PDF and with the tables in `outputs/`. If a number differs, open an issue.

On Windows, git may check out the folder links in `paper/` (`paper/R`) as small text files; copy the folders of the same name from `code/` into `paper/` instead.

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

<details><summary>Tables in outputs/ (10)</summary>

- `outputs/age_dist.csv`
- `outputs/geo_island.csv`
- `outputs/sex_dist.csv`
- `outputs/tables/03_prevalensi_terlayani_thn.csv`
- `outputs/tables/05_geo_pulau.csv`
- `outputs/tables/07_distribusi_usia.csv`
- `outputs/tables/08_distribusi_seks.csv`
- `outputs/tables/09_severitas_cbg.csv`
- `outputs/tables/39_merokok_urban.csv`
- `outputs/tables/framework_fig1.csv`

</details>

<details><summary>Tables available on request under the data owner's terms (88)</summary>

These tables were withheld because the check could not verify them; they are available on request under the data owner's terms (partnership@arcinstitute.or.id).

- `_numbers.csv`
- `age_sex.csv`
- `cbg_sev_dist.csv`
- `cbg_top.csv`
- `cfr_age.csv`
- `cfr_exac.csv`
- `cfr_inp.csv`
- `cohort_flow.csv`
- `cost_inp_year.csv`
- `cost_setting.csv`
- `cost_year.csv`
- `coverage.csv`
- `district_prev.csv`
- `emergency_year.csv`
- `exac_admit_year.csv`
- `exac_prev_year.csv`
- `fktp_dx.csv`
- `fktp_year.csv`
- `genpop_dist.csv`
- `genpop_prov.csv`
- `genpop_seg.csv`
- `geo_prov.csv`
- `incidence.csv`
- `los.csv`
- `los_class.csv`
- `mf_geo.csv`
- `mort_inhosp.csv`
- `mort_pstv18.csv`
- `ownership.csv`
- `pareto.csv`
- `prev_year.csv`
- `prev_year_total.csv`
- `readmit.csv`
- `readmit_year.csv`
- `referral_geo.csv`
- `referral_rate_year.csv`
- `referrer_type.csv`
- `repr_index.csv`
- `served_rate_island.csv`
- `served_rate_prov.csv`
- `served_rate_year.csv`
- `ses_gradient.csv`
- `setting_split.csv`
- `smoking_national.csv`
- `smoking_prov.csv`
- `smoking_urban.csv`
- `spiro_year.csv`
- `stable_prev.csv`
- `strata_patient.csv`
- `table1.csv`
- `table1_n.csv`
- `tables/01_cohort_flow.csv`
- `tables/02_diagnostic_strata.csv`
- `tables/04_insidensi_terlayani.csv`
- `tables/06_geo_provinsi.csv`
- `tables/10_spirometri_proxy.csv`
- `tables/11_admisi_eksaserbasi.csv`
- `tables/12_los_kelompok.csv`
- `tables/13_setting_rj_ri.csv`
- `tables/14_utilisasi_level.csv`
- `tables/15_kepemilikan_igd.csv`
- `tables/16_readmisi_30hr.csv`
- `tables/17_readmisi_overall.csv`
- `tables/18_cfr_usia.csv`
- `tables/19_cfr_tahun.csv`
- `tables/20_cfr_jenis_admisi.csv`
- `tables/21_komorbiditas.csv`
- `tables/22_multimorbiditas.csv`
- `tables/23_top_sdx.csv`
- `tables/24_rujukan_tahun.csv`
- `tables/25_geografi_rujukan.csv`
- `tables/26_biaya_tahun.csv`
- `tables/27_biaya_kategori.csv`
- `tables/28_cbg_top.csv`
- `tables/29_pareto_biaya.csv`
- `tables/30_ekuitas_segmen.csv`
- `tables/31_served_rate_pulau.csv`
- `tables/32_served_rate_provinsi.csv`
- `tables/33_indeks_representasi.csv`
- `tables/34_tabel1_karakteristik.csv`
- `tables/35_merokok_nasional.csv`
- `tables/36_merokok_provinsi.csv`
- `tables/37_merokok_seks.csv`
- `tables/38_snapshot_2024.csv`
- `tables/40_geo_vs_smoking.csv`
- `tables/41_levels_of_care.csv`
- `top_sdx.csv`
- `util_year.csv`

</details>

## How to cite

ARC Research Center, Non-Communicable Diseases (2026). *Chronic Obstructive Pulmonary Disease in National Health Insurance, 2015-2024* (ARC Working Paper No. 22, version 1). ARC Institute. https://arcinstitute.or.id/working-papers/22/

`CITATION.cff` holds the same reference in a form GitHub and reference managers read.

## Licences

The code in `code/` is released under the MIT licence (`LICENSE`). The paper text in `paper/` and the tables in `outputs/` are released under the Creative Commons Attribution 4.0 International licence (`LICENSE-text`). The data themselves belong to their owners and are not covered by either licence.
