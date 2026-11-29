# Diabetes mellitus in Indonesia’s National Health Insurance, 2015-2024

ARC Working Paper No. 12, version 1 (29 November 2026). ARC Research Center, Non-Communicable Diseases. ARC Working Papers, Volume 1, Issue 2 (Disease in JKN claims, 2015 to 2024).

- Paper page: https://arcinstitute.or.id/working-papers/12/
- Version 1 PDF: attached to the release [v1](https://github.com/arc-idn/wp-012-diabetes/releases/tag/v1) (ARC-WP-012-v1.pdf)
- Licences: paper text and tables CC BY 4.0 (`LICENSE-text`), code MIT (`LICENSE`)

## The question

The Indonesia Health Survey of 2023 measured diabetes in 11.7% of the population by a blood glucose test. In the survey, 2.2% of people aged 15 years and older reported a diagnosis by a physician. The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), pays for most diabetes care, but little is known from JKN claims about the number and profile of patients served, the care pathway and duration of care, complications reaching hospital, care costs or differences in access between members. The analysis described diabetes in JKN claims from 2015 to 2024 and addressed six research questions on the size and trend of the served population, patient profile, care pathway, continuity, complications and outcomes, cost, and inequality.

<details><summary>Abstract</summary>

Background. The Indonesia Health Survey of 2023 measured diabetes in 11.7% of the population by a blood glucose test. In the survey, 2.2% of people aged 15 years and older reported a diagnosis by a physician. The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), pays for most diabetes care, but little is known from JKN claims about the number and profile of patients served, the care pathway and duration of care, complications reaching hospital, care costs or differences in access between members. The analysis described diabetes in JKN claims from 2015 to 2024 and addressed six research questions on the size and trend of the served population, patient profile, care pathway, continuity, complications and outcomes, cost, and inequality.

Methods. The analysis used the BPJS Kesehatan Sample Data, weighted to national projections. A thematic cohort for diabetes (164,132 sampled members, 136,549 patients with at least one hospital claim coded E10-E14) described the depth of care. The regular sample (one per cent) described trends, served rates and comparisons with all members. The analysis described patients served per 100,000 members and diabetes subgroups. Patients were compared with all members by age, sex, membership segment and island. Topics included primary care and hospital coverage, referral and distance to hospital, length of stay and severity, complications and comorbid conditions, avoidable admission and readmission, hospital spending from the verified amount, and the concentration of spending. Inequality by membership segment and island was assessed using a served rate per member, a concentration index and a chi-square test. The descriptive analysis compared exhibits with five hypotheses in the framework.

Findings. In 2024, JKN served 2,217,765 patients with a diabetes hospital claim, or 798.2 per 100,000 members, 1.9 times the rate of 2015. The served share was 1.0% of adult members against 2.2% of adults with a diagnosis reported in the survey. Compared with all members, patients were older (55.1% aged 60 years or more) and more often women (59.6%), residents of Java (63.9%), self-paying members (31.0%) or non-workers (25.5%). Primary care touched 71.5% of patients, while 28.5% had hospital claims only, and outpatient hospital claims passed through the referral gate (85.7% in 2019) while admissions did not. Only 31.7% of patients had no recorded complication. Among patients, claims recorded neuropathy for 45.6% and hypertension for 66.8%. Diabetes was the admission diagnosis in 39.9% of cohort members’ admissions. In the national projection, 2024 hospital claims for diabetes cost IDR 12.6 trillion. An inpatient claim cost 32 times as much as an outpatient claim, the top 10% of patients accounted for 43.1% of spending, and a patient with two or more complications cost 3.1 times as much as a patient with none. The served rate per member was 5.6 times as high for self-paying members as for subsidised members, and Maluku-Papua accounted for 0.9% of patients against 4.0% of members, while use and cost differed little by segment among patients in care (concentration index 0.072 for visits).

Interpretation. JKN claims show diabetes care reaching a growing but still small share of adults, concentrated among older, Java-based and self-paying members, organised around hospital outpatient clinics and costly where complications and admissions occur. The served rate is a floor under the disease, because undiagnosed people and people outside the scheme do not appear, and the inequality arises at the entrance to care and not in the care received. Linking claims to laboratory results, dispensed medicines and deaths, and tracking the served rate by membership segment and province would allow monitoring of control, adherence and access.

Keywords: diabetes mellitus; national health insurance; claims data; care cascade; complications; health care costs; health inequality; Indonesia; JKN

</details>

## This repository is the paper

This working paper is published as an open repository. Its text, the code that produces every number in it, and the aggregate tables that passed a disclosure check are here, so anyone can read, rerun, question and improve the analysis. Contributions take the place of peer review: open an issue to report an error or ask a question, or open a pull request with a correction. An ARC editor reviews and merges, and a merged contribution makes its author a co-author of the next version. Each tagged release `vK` is version K of the paper on the ARC website. See `CONTRIBUTING.md`.

## What is in the repository

| Folder | Contents |
|---|---|
| `paper/` | The Quarto source of the paper: `Diabetes_JKN_Report.qmd` with its chapters in `paper/sections/`, `_quarto.yml` and the reference list. The links `paper/R` point to the code it runs. |
| `code/` | The analysis code (18 scripts in R, with the style files of the render; 22 files in all). |
| `outputs/` | 5 aggregate tables behind the paper's exhibits that passed the disclosure check below. |
| `.env.example` | The names of the environment variables the code reads (paths and database settings). |

Paths to local folders and names of ARC machines in comments of the code and of the Quarto source were replaced by placeholders or environment variables; the analysis itself is unchanged.

**Not in the repository:** the restricted microdata and every file derived from individual records; 108 tables that did not pass the disclosure check (listed below); figure images, which the render draws again; workbooks that combine many tables; map boundary files; and internal working notes.

## Data access

**BPJS Kesehatan Sample Data (restricted).** The claims come from the BPJS Kesehatan Sample Data (Data Sampel BPJS Kesehatan), a sample of members of Indonesia's national health insurance scheme (JKN) with their primary care (FKTP) and hospital (FKRTL) claims, released by BPJS Kesehatan to registered researchers. Researchers apply to BPJS Kesehatan through its JKN data portal (linked from https://www.bpjs-kesehatan.go.id) or by a written request with a research proposal to the agency's public information office (PPID). The data are released under BPJS Kesehatan's terms of use, so ARC cannot share the files, and no row of them is in this repository.

## How to reproduce the paper

1. Obtain the data through the route above. Keep the files outside this repository, or under `data/`, which git ignores.
2. Install Quarto (1.4 or later); R (4.3 or later) with the packages the code loads (`bit64`, `data.table`, `dplyr`, `forcats`, `ggplot2`, `gt`, `jsonlite`, `knitr`, `scales`, `tibble`, `tidyr`, `writexl`).
3. Copy `.env.example` to `.Renviron` in the repository folder (or export the variables) and fill in the values; `ARC_DATAVERSE` points to the folder that holds the data files.
4. Render the paper from the `paper/` folder: `cd paper && quarto render Diabetes_JKN_Report.qmd`. The header comment of `Diabetes_JKN_Report.qmd` describes the order of the steps. The render writes the tables behind the exhibits to `paper/outputs/`, which git ignores.
5. Compare the result with the version 1 PDF and with the tables in `outputs/`. If a number differs, open an issue.

On Windows, git may check out the folder links in `paper/` (`paper/R`) as small text files; copy the folders of the same name from `code/` into `paper/` instead.

**Round 3 suppression.** The published edition carries further suppression from the third independent disclosure review (29 November 2026) that the paper source does not make by itself: cells withheld so that a small cell cannot be recovered by subtraction, groups merged, sentences reworded, and figure bars and labels removed. After every render, `paper/disclosure/round3/apply_round3.py` applies these edits to the rendered page, before the disclosure gate (`paper/_quarto.yml`). A rerun reproduces the published exhibits only through these steps. The step fails closed: if the rerun's page no longer matches the page the suppression was written for, the render stops and the page is renamed `<name>.NOT-FOR-PUBLICATION.html`. Nothing from a rerun is republished without that review: compare the page with the published version at https://arcinstitute.or.id/working-papers/12/ and update the suppression first.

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

<details><summary>Tables in outputs/ (5)</summary>

- `outputs/tables/cohort.csv`
- `outputs/tables/comorbid.csv`
- `outputs/tables/complications.csv`
- `outputs/tables/exhibit-map.csv`
- `outputs/tables/framework_fig1.csv`

</details>

<details><summary>Tables available on request under the data owner's terms (108)</summary>

These tables were withheld because the check could not verify them; they are available on request under the data owner's terms (partnership@arcinstitute.or.id).

- `_numbers.csv`
- `tables/acsc-rate.csv`
- `tables/acsc-rate_fig1.csv`
- `tables/age-std.csv`
- `tables/age-std_fig1.csv`
- `tables/amput.csv`
- `tables/amput_fig1.csv`
- `tables/billed-verified.csv`
- `tables/cascade-ski.csv`
- `tables/cascade-ski_fig1.csv`
- `tables/cbg.csv`
- `tables/cbg_fig1.csv`
- `tables/characteristics.csv`
- `tables/ci.csv`
- `tables/ci_fig1.csv`
- `tables/com-age.csv`
- `tables/com-age_fig1.csv`
- `tables/com-sub.csv`
- `tables/com-sub_fig1.csv`
- `tables/comorbid_fig1.csv`
- `tables/comp-age.csv`
- `tables/comp-age_fig1.csv`
- `tables/comp-count.csv`
- `tables/comp-count_fig1.csv`
- `tables/comp-sub.csv`
- `tables/comp-sub_fig1.csv`
- `tables/complications_fig1.csv`
- `tables/cont-comp.csv`
- `tables/cont-comp_fig1.csv`
- `tables/continuity.csv`
- `tables/continuity_fig1.csv`
- `tables/cooccur.csv`
- `tables/cooccur_fig1.csv`
- `tables/corrections.csv`
- `tables/cost-by-comp.csv`
- `tables/cost-by-comp_fig1.csv`
- `tables/cost-percapita.csv`
- `tables/cost-percapita_fig1.csv`
- `tables/cost-sub.csv`
- `tables/cost-sub_fig1.csv`
- `tables/cost-year.csv`
- `tables/cost-year_fig1.csv`
- `tables/coverage.csv`
- `tables/coverage_fig1.csv`
- `tables/deserts.csv`
- `tables/deserts_fig1.csv`
- `tables/dxmix.csv`
- `tables/dxmix_fig1.csv`
- `tables/editions.csv`
- `tables/equity-island.csv`
- `tables/equity-island_fig1.csv`
- `tables/equity-island_fig2.csv`
- `tables/equity-seg.csv`
- `tables/equity-seg_fig1.csv`
- `tables/equity-seg_fig2.csv`
- `tables/fktp-year.csv`
- `tables/fktp-year_fig1.csv`
- `tables/gap.csv`
- `tables/gap_fig1.csv`
- `tables/geo-island.csv`
- `tables/geo-island_fig1.csv`
- `tables/geo-prov.csv`
- `tables/geo-prov_fig1.csv`
- `tables/inp-dx.csv`
- `tables/inp-dx_fig1.csv`
- `tables/los.csv`
- `tables/los_fig1.csv`
- `tables/mean-cost.csv`
- `tables/mean-cost_fig1.csv`
- `tables/mort-inhosp.csv`
- `tables/mort-inhosp_fig1.csv`
- `tables/objects-rebuilt.csv`
- `tables/outcomes.csv`
- `tables/outdistrict.csv`
- `tables/outdistrict_fig1.csv`
- `tables/pareto.csv`
- `tables/pareto_fig1.csv`
- `tables/pyramid.csv`
- `tables/pyramid_fig1.csv`
- `tables/ref-gate.csv`
- `tables/ref-gate_fig1.csv`
- `tables/ref-geo.csv`
- `tables/ref-geo_fig1.csv`
- `tables/ref-type.csv`
- `tables/ref-type_fig1.csv`
- `tables/reg-trend.csv`
- `tables/reg-trend_fig1.csv`
- `tables/repr.csv`
- `tables/repr_fig1.csv`
- `tables/resfac.csv`
- `tables/resfac_fig1.csv`
- `tables/sensitivity.csv`
- `tables/served-rate-seg.csv`
- `tables/served-rate-seg_fig1.csv`
- `tables/served-rate.csv`
- `tables/served-rate_fig1.csv`
- `tables/ses-gradient.csv`
- `tables/ses-gradient_fig1.csv`
- `tables/severity.csv`
- `tables/severity_fig1.csv`
- `tables/stable.csv`
- `tables/stable_fig1.csv`
- `tables/strata.csv`
- `tables/strata_fig1.csv`
- `tables/sub-age.csv`
- `tables/sub-age_fig1.csv`
- `tables/util-year.csv`
- `tables/util-year_fig1.csv`

</details>

## How to cite

ARC Research Center, Non-Communicable Diseases (2026). *Diabetes mellitus in Indonesia’s National Health Insurance, 2015-2024* (ARC Working Paper No. 12, version 1). ARC Institute. https://arcinstitute.or.id/working-papers/12/

`CITATION.cff` holds the same reference in a form GitHub and reference managers read.

## Licences

The code in `code/` is released under the MIT licence (`LICENSE`). The paper text in `paper/` and the tables in `outputs/` are released under the Creative Commons Attribution 4.0 International licence (`LICENSE-text`). The data themselves belong to their owners and are not covered by either licence.
