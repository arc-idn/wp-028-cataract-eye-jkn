# Cataract and eye disease in National Health Insurance, 2015-2024

ARC Working Paper No. 28, version 1 (29 November 2026). ARC Research Center, Non-Communicable Diseases. ARC Working Papers, Volume 1, Issue 2 (Disease in JKN claims, 2015 to 2024).

- Paper page: https://arcinstitute.or.id/working-papers/28/
- Version 1 PDF: attached to the release [v1](https://github.com/arc-idn/wp-028-cataract-eye-jkn/releases/tag/v1) (ARC-WP-028-v1.pdf)
- Licences: paper text and tables CC BY 4.0 (`LICENSE-text`), code MIT (`LICENSE`)

## The question

Cataract is the leading cause of blindness among adults aged 50 years and older, with 15.2 million blind people in 2020 (GBD 2019 Blindness and Vision Impairment Collaborators & Vision Loss Expert Group of the Global Burden of Disease Study, 2021). Untreated cataract was the commonest cause of blindness in all 15 Indonesian provinces surveyed between 2013 and 2017 (Rif’ati et al., 2021). The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), pays for eye care. Little is known from JKN claims about how many people the scheme serves for eye disease, how much cataract surgery the scheme delivers, what the care costs or whether the people served are spread equally across membership segments and provinces. The analysis described patients served by JKN from 2015 to 2024 and addressed eight research questions on patient numbers and profiles, geography, cataract surgery, care delivery, quality markers and other diseases, costs and equity.

<details><summary>Abstract</summary>

Background. Cataract is the leading cause of blindness among adults aged 50 years and older, with 15.2 million blind people in 2020 (GBD 2019 Blindness and Vision Impairment Collaborators & Vision Loss Expert Group of the Global Burden of Disease Study, 2021). Untreated cataract was the commonest cause of blindness in all 15 Indonesian provinces surveyed between 2013 and 2017 (Rif’ati et al., 2021). The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), pays for eye care. Little is known from JKN claims about how many people the scheme serves for eye disease, how much cataract surgery the scheme delivers, what the care costs or whether the people served are spread equally across membership segments and provinces. The analysis described patients served by JKN from 2015 to 2024 and addressed eight research questions on patient numbers and profiles, geography, cataract surgery, care delivery, quality markers and other diseases, costs and equity.

Methods. The analysis used the regular sample of the BPJS Kesehatan Sample Data, weighted to national projections. The sample included 275,245 patients with an eye code H00 to H59 or a cataract operation (164,471 with a hospital claim, 249,790 with a primary-care claim and 139,016 with both). The analysis described patients served per 100,000 members and compared patients with all members by age, sex, segment and province. From 2017, when the operation package can be identified, the analysis described the cataract surgical rate per million members, day-case share, second operations and referral. The analysis also described retinopathy detection among people with diabetes, deaths, other diseases, the amount verified by BPJS Kesehatan and spending concentration. The analysis assessed equity across membership segments with a representation index, the inverse care law ratio and a concentration index of the surgery rate. The analysis is descriptive and examines the exhibits against six hypotheses stated in the framework.

Findings. JKN served 4,740,268 weighted patients in 2024, or 1,706 per 100,000 members, compared with 1,683,405 patients and 1,074 in 2015. Other eye disease and refractive error made up 79.3% of patients, and the cataract groups made up 18.2%. Women made up 56.0% of patients, compared with 48.8% of members. Of the weighted patients, 41.4% were seen in primary care only. The cataract surgical rate was 2,428 operations per million members in 2024, below the reference of 3,000. The share of day-case operations rose from 74.3% in 2017 to 87.6% in 2024, and 48.1% of operated patients had two or more operations. The verified amount of hospital eye care was IDR 7,544.2 billion in 2024. Cataract surgery accounted for 63.9% of the verified amount, while the costliest 10% of patients represented 61.0% of spending. The recorded surgery rate of unsubsidised segments was 2.19 times the rate of subsidised segments. Formal-sector employees had the lowest rate of the five segments, and the provincial rate ranged from 1,906 per 100,000 members in Sulawesi Utara to 79 in Papua.

Interpretation. JKN claims record a growing number of eye patients, mostly with common conditions. Most cataract operations are recorded as day cases, and the cataract surgical rate is below the reference of 3,000 operations per million members. The recorded surgery rate differs across membership segments and provinces in a pattern that does not follow ability to pay alone. The counts are lower bounds because people who do not seek care, are not enrolled or pay outside JKN do not appear, and the claims do not measure visual acuity or the need for surgery. Recording visual acuity and the operated eye, and monitoring the age-standardised surgical rate by segment and province, would allow cataract care to be tracked.

Keywords: cataract; eye disease; cataract surgery; national health insurance; claims data; health care costs; health inequality; Indonesia; JKN

</details>

## This repository is the paper

This working paper is published as an open repository. Its text, the code that produces every number in it, and the aggregate tables that passed a disclosure check are here, so anyone can read, rerun, question and improve the analysis. Contributions take the place of peer review: open an issue to report an error or ask a question, or open a pull request with a correction. An ARC editor reviews and merges, and a merged contribution makes its author a co-author of the next version. Each tagged release `vK` is version K of the paper on the ARC website. See `CONTRIBUTING.md`.

## What is in the repository

| Folder | Contents |
|---|---|
| `paper/` | The Quarto source of the paper: `report_cataract_eye.qmd` with its chapters in `paper/sections/`, `_quarto.yml` and the reference list. The links `paper/R` point to the code it runs. |
| `code/` | The analysis code (18 scripts in R, with the style files of the render; 22 files in all). |
| `outputs/` | 2 aggregate tables behind the paper's exhibits that passed the disclosure check below. |
| `.env.example` | The names of the environment variables the code reads (paths and database settings). |

Paths to local folders and names of ARC machines in comments of the code and of the Quarto source were replaced by placeholders or environment variables; the analysis itself is unchanged.

**Not in the repository:** the restricted microdata and every file derived from individual records; 41 tables that did not pass the disclosure check (listed below); figure images, which the render draws again; workbooks that combine many tables; map boundary files; and internal working notes.

## Data access

**BPJS Kesehatan Sample Data (restricted).** The claims come from the BPJS Kesehatan Sample Data (Data Sampel BPJS Kesehatan), a sample of members of Indonesia's national health insurance scheme (JKN) with their primary care (FKTP) and hospital (FKRTL) claims, released by BPJS Kesehatan to registered researchers. Researchers apply to BPJS Kesehatan through its JKN data portal (linked from https://www.bpjs-kesehatan.go.id) or by a written request with a research proposal to the agency's public information office (PPID). The data are released under BPJS Kesehatan's terms of use, so ARC cannot share the files, and no row of them is in this repository.

## How to reproduce the paper

1. Obtain the data through the route above. Keep the files outside this repository, or under `data/`, which git ignores.
2. Install Quarto (1.4 or later); R (4.3 or later) with the packages the code loads (`DBI`, `RPostgres`, `dplyr`, `ggplot2`, `gt`, `jsonlite`, `knitr`, `lubridate`, `ragg`, `readxl`, `rmapshaper`, `sf`, `svglite`, `tibble`, `tidyr`, `tidyselect`, `writexl`).
3. Copy `.env.example` to `.Renviron` in the repository folder (or export the variables) and fill in the values.
4. If you work from a PostgreSQL copy of the sample, run the extraction scripts first; they read the connection settings from the `BPJS_DB_*` variables: `code/R/00_extract.R`.
5. The render reads intermediate files written by the analysis steps (`engine_cost_tables_2026-10-10.rds`, `fkrtl_aux_claims.rds`, `fkrtl_eye_claims.rds`, `fktp_eye_claims.rds`, `member_eye.rds`, `member_latest.rds` and others); these hold results computed from individual records and are not in the repository, so they are rebuilt from the data by the code.
6. Render the paper from the `paper/` folder: `cd paper && quarto render report_cataract_eye.qmd`. The header comment of `report_cataract_eye.qmd` describes the order of the steps. The render writes the tables behind the exhibits to `paper/outputs/`, which git ignores.
7. Compare the result with the version 1 PDF and with the tables in `outputs/`. If a number differs, open an issue.

On Windows, git may check out the folder links in `paper/` (`paper/R`) as small text files; copy the folders of the same name from `code/` into `paper/` instead.

**Round 3 suppression.** The published edition carries further suppression from the third independent disclosure review (29 November 2026) that the paper source does not make by itself: cells withheld so that a small cell cannot be recovered by subtraction, groups merged, sentences reworded, and figure bars and labels removed. After every render, `paper/disclosure/round3/apply_round3.py` applies these edits to the rendered page, before the disclosure gate (`paper/_quarto.yml`). A rerun reproduces the published exhibits only through these steps. The step fails closed: if the rerun's page no longer matches the page the suppression was written for, the render stops and the page is renamed `<name>.NOT-FOR-PUBLICATION.html`. Nothing from a rerun is republished without that review: compare the page with the published version at https://arcinstitute.or.id/working-papers/28/ and update the suppression first.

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

<details><summary>Tables in outputs/ (2)</summary>

- `outputs/tables/A1_served_prev_per100k.csv`
- `outputs/tables/A4_geo_island.csv`

</details>

<details><summary>Tables available on request under the data owner's terms (41)</summary>

These tables were withheld because the check could not verify them; they are available on request under the data owner's terms (partnership@arcinstitute.or.id).

- `_numbers.csv`
- `tables/A2_diagnostic_subgroups.csv`
- `tables/A2_stable_cohort.csv`
- `tables/A3_age_sex.csv`
- `tables/A4_geo_prov.csv`
- `tables/A5_cataract_surgical_rate.csv`
- `tables/A5_surgery_volume.csv`
- `tables/A6_second_eye.csv`
- `tables/A7_daycase_share.csv`
- `tables/A8_dx_to_surgery.csv`
- `tables/B1_fktp_dx.csv`
- `tables/B2_coverage.csv`
- `tables/C1_setting.csv`
- `tables/C2_los_class.csv`
- `tables/C2_surg_los.csv`
- `tables/C3_ownership.csv`
- `tables/D1_referral_rate.csv`
- `tables/D2_referrer.csv`
- `tables/D3_referral_geo.csv`
- `tables/E1_member_facility.csv`
- `tables/E2_out_of_district.csv`
- `tables/F1_cohort_flow.csv`
- `tables/F1_dr_screening.csv`
- `tables/F2_complications.csv`
- `tables/F3_mortality.csv`
- `tables/F4_continuity.csv`
- `tables/G1_comorbidity.csv`
- `tables/G2_comorbid_count.csv`
- `tables/H0_claimed_verified.csv`
- `tables/H1_cost_year.csv`
- `tables/H2_cost_setting.csv`
- `tables/H3_pareto.csv`
- `tables/H4_cbg_top.csv`
- `tables/H5_cost_per_episode.csv`
- `tables/I1_representation_index.csv`
- `tables/I2_served_rate_prov.csv`
- `tables/I3_ses_gradient_eye.csv`
- `tables/I3_ses_gradient_surgery.csv`
- `tables/I4_surgery_deserts.csv`
- `tables/I5_formal_equity.csv`
- `tables/Table1_characteristics.csv`

</details>

## How to cite

ARC Research Center, Non-Communicable Diseases (2026). *Cataract and eye disease in National Health Insurance, 2015-2024* (ARC Working Paper No. 28, version 1). ARC Institute. https://arcinstitute.or.id/working-papers/28/

`CITATION.cff` holds the same reference in a form GitHub and reference managers read.

## Licences

The code in `code/` is released under the MIT licence (`LICENSE`). The paper text in `paper/` and the tables in `outputs/` are released under the Creative Commons Attribution 4.0 International licence (`LICENSE-text`). The data themselves belong to their owners and are not covered by either licence.
