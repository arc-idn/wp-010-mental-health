# Mental disorders in Indonesia’s National Health Insurance, 2015-2024

ARC Working Paper No. 10, version 1 (29 November 2026). ARC Research Center, Mental Health. ARC Working Papers, Volume 1, Issue 2 (Disease in JKN claims, 2015 to 2024).

- Paper page: https://arcinstitute.or.id/working-papers/10/
- Version 1 PDF: attached to the release [v1](https://github.com/arc-idn/wp-010-mental-health/releases/tag/v1) (ARC-WP-010-v1.pdf)
- Licences: paper text and tables CC BY 4.0 (`LICENSE-text`), code MIT (`LICENSE`)

## The question

Mental disorders cause 4.9% of the world’s disability-adjusted life years. Indonesia’s 2018 national survey found depression in 6.1% of people aged 15 years and older and schizophrenia or psychosis in 6.7 per 1,000 households. The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), pays for most mental-health services. Little is known from JKN claims about how many people with a mental disorder the scheme serves, the profile of the patients, treatment settings, care after hospital discharge, costs and differences in access between members. The paper describes mental disorders in JKN claims from 2015 to 2024. Seven questions cover the number of patients served over time, patient characteristics, the care pathway, continuity after discharge, physical illness and mortality, cost, and inequality.

<details><summary>Abstract</summary>

Background. Mental disorders cause 4.9% of the world’s disability-adjusted life years. Indonesia’s 2018 national survey found depression in 6.1% of people aged 15 years and older and schizophrenia or psychosis in 6.7 per 1,000 households. The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), pays for most mental-health services. Little is known from JKN claims about how many people with a mental disorder the scheme serves, the profile of the patients, treatment settings, care after hospital discharge, costs and differences in access between members. The paper describes mental disorders in JKN claims from 2015 to 2024. Seven questions cover the number of patients served over time, patient characteristics, the care pathway, continuity after discharge, physical illness and mortality, cost, and inequality.

Methods. The analysis used the thematic mental-health cohort of the BPJS Kesehatan Sample Data, weighted to national projections, with the regular household sample for comparison. A case was a member with at least one primary-care or hospital claim coded ICD-10 F00-F99. The case definition identified 122,372 patients among 136,769 sampled members. Measures included patients served and new patients per 100,000 members, diagnostic groups, use of primary and hospital care, length of stay and referral. The analysis also described outpatient follow-up within 7 and 30 days of discharge, readmission, physical conditions recorded in hospital claims, crude mortality and hospital cost based on the verified amount. The analysis used a representation index, a chi-square test with Cramér’s V and a concentration index to describe inequality by membership segment, island and province. The descriptive analysis compares the tables with the framework’s hypotheses.

Findings. The cohort projects 1,653,357 patients served in 2024, or 595.0 per 100,000 members, but the 2023 draw overstates recent years, with a 2024 hospital-patient count 1.70 times the regular sample’s. The stable cohort remains flat, while the regular sample shows 4.9-fold growth in hospital patients from 2015 to 2024. Claims record 1.1% of the people with depression implied by the national survey. Schizophrenia and psychosis are the most severe diagnosis for 40.5% of patients, and 18.1% have more than one kind of disorder. Women (56.7%), people under 18 (22.1%), self-paying members (22.0%) and residents of Java (61.0%) are over-represented. Hospital outpatient clinics account for 72.8% of visits, and claims record only primary-care contact for 16.8% of patients. Stays for schizophrenia and psychosis last a mean of 22.6 days. An outpatient contact follows 57.0% of discharges within 30 days, and readmission within 90 days is 17.8% after discharges with a contact and 35.8% after discharges without. Claims record a physical condition for 23.8% of patients with a hospital claim, and physical-health claims cost 1.45 times as much as mental-health claims. Crude two-year mortality is 1.96%. Hospital claims cost IDR 11,692.2 billion over the period, with 54.3% for schizophrenia and psychosis and 15.6% for the most expensive 1% of patients. The served rate is 16.6 per 1,000 self-paying members against 6.3 among centrally subsidised members (concentration index 0.120), while the served rate is 221 per 100,000 members in Maluku-Papua against 984 in Java.

Interpretation. JKN claims describe a young, chronically ill population treated mainly in hospital outpatient clinics, and the claims cannot show who needs care and is missing. The cohort draw overstates levels and trends, so estimates should come from the regular sample. The gap relative to the community prevalence of depression is very large. Outpatient contact after discharge is incomplete and has fallen. Physical care for patients with a mental disorder costs more than mental-health care, and access is lower for centrally subsidised members and in Maluku-Papua. Recorded comorbidity, mortality and follow-up are lower bounds because claims hold no contact outside the scheme. Linking claims to dispensing, death records, a community survey and district-level service supply would allow monitoring of follow-up, the treatment gap and access.

Keywords: mental disorders; schizophrenia; depression; national health insurance; claims data; treatment gap; follow-up after discharge; health inequality; Indonesia; JKN

</details>

## This repository is the paper

This working paper is published as an open repository. Its text, the code that produces every number in it, and the aggregate tables that passed a disclosure check are here, so anyone can read, rerun, question and improve the analysis. Contributions take the place of peer review: open an issue to report an error or ask a question, or open a pull request with a correction. An ARC editor reviews and merges, and a merged contribution makes its author a co-author of the next version. Each tagged release `vK` is version K of the paper on the ARC website. See `CONTRIBUTING.md`.

## What is in the repository

| Folder | Contents |
|---|---|
| `paper/` | The Quarto source of the paper: `Mental_Health_JKN_Analysis.qmd` with its chapters in `paper/sections/`, `_quarto.yml` and the reference list. The links `paper/R` point to the code it runs. |
| `code/` | The analysis code (15 scripts in R, with the style files of the render; 19 files in all). |
| `outputs/` | 3 aggregate tables behind the paper's exhibits that passed the disclosure check below. |
| `.env.example` | The names of the environment variables the code reads (paths and database settings). |

Paths to local folders and names of ARC machines in comments of the code and of the Quarto source were replaced by placeholders or environment variables; the analysis itself is unchanged.

**Not in the repository:** the restricted microdata and every file derived from individual records; 92 tables that did not pass the disclosure check (listed below); figure images, which the render draws again; workbooks that combine many tables; map boundary files; and internal working notes.

## Data access

**BPJS Kesehatan Sample Data (restricted).** The claims come from the BPJS Kesehatan Sample Data (Data Sampel BPJS Kesehatan), a sample of members of Indonesia's national health insurance scheme (JKN) with their primary care (FKTP) and hospital (FKRTL) claims, released by BPJS Kesehatan to registered researchers. Researchers apply to BPJS Kesehatan through its JKN data portal (linked from https://www.bpjs-kesehatan.go.id) or by a written request with a research proposal to the agency's public information office (PPID). The data are released under BPJS Kesehatan's terms of use, so ARC cannot share the files, and no row of them is in this repository.

## How to reproduce the paper

1. Obtain the data through the route above. Keep the files outside this repository, or under `data/`, which git ignores.
2. Install Quarto (1.4 or later); R (4.3 or later) with the packages the code loads (`bit64`, `data.table`, `dplyr`, `forcats`, `ggplot2`, `gt`, `jsonlite`, `knitr`, `patchwork`, `scales`, `stringr`, `tibble`, `tidyr`, `writexl`).
3. Copy `.env.example` to `.Renviron` in the repository folder (or export the variables) and fill in the values; `ARC_DATAVERSE` points to the folder that holds the data files.
4. Render the paper from the `paper/` folder: `cd paper && quarto render Mental_Health_JKN_Analysis.qmd`. The header comment of `Mental_Health_JKN_Analysis.qmd` describes the order of the steps. The render writes the tables behind the exhibits to `paper/outputs/`, which git ignores.
5. Compare the result with the version 1 PDF and with the tables in `outputs/`. If a number differs, open an issue.

On Windows, git may check out the folder links in `paper/` (`paper/R`) as small text files; copy the folders of the same name from `code/` into `paper/` instead.

**Round 3 suppression.** The published edition carries further suppression from the third independent disclosure review (29 November 2026) that the paper source does not make by itself: cells withheld so that a small cell cannot be recovered by subtraction, groups merged, sentences reworded, and figure bars and labels removed. After every render, `paper/disclosure/round3/apply_round3.py` applies these edits to the rendered page, before the disclosure gate (`paper/_quarto.yml`). A rerun reproduces the published exhibits only through these steps. The step fails closed: if the rerun's page no longer matches the page the suppression was written for, the render stops and the page is renamed `<name>.NOT-FOR-PUBLICATION.html`. Nothing from a rerun is republished without that review: compare the page with the published version at https://arcinstitute.or.id/working-papers/10/ and update the suppression first.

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

<details><summary>Tables in outputs/ (3)</summary>

- `outputs/tables/cohort.csv`
- `outputs/tables/eq-seg.csv`
- `outputs/tables/framework_fig1.csv`

</details>

<details><summary>Tables available on request under the data owner's terms (92)</summary>

These tables were withheld because the check could not verify them; they are available on request under the data owner's terms (partnership@arcinstitute.or.id).

- `_numbers.csv`
- `tables/cbg.csv`
- `tables/changes.csv`
- `tables/characteristics.csv`
- `tables/chisq.csv`
- `tables/comorbid_fig1.csv`
- `tables/comorbid_fig2.csv`
- `tables/companion_comorbid.csv`
- `tables/companion_comorbid_2.csv`
- `tables/companion_cost-trend.csv`
- `tables/companion_design.csv`
- `tables/companion_eq-island.csv`
- `tables/companion_fktp.csv`
- `tables/companion_fuh-readmit.csv`
- `tables/companion_fuh-year.csv`
- `tables/companion_fuh.csv`
- `tables/companion_mfprov.csv`
- `tables/companion_mort.csv`
- `tables/companion_mvp.csv`
- `tables/companion_ngroups.csv`
- `tables/companion_physchapter.csv`
- `tables/companion_pyramid.csv`
- `tables/companion_rate-prov.csv`
- `tables/companion_refgeo.csv`
- `tables/companion_refrate.csv`
- `tables/companion_repr.csv`
- `tables/companion_ses.csv`
- `tables/companion_setting.csv`
- `tables/companion_stable.csv`
- `tables/companion_strata-year.csv`
- `tables/companion_typology.csv`
- `tables/companion_util.csv`
- `tables/cost-group.csv`
- `tables/cost-split.csv`
- `tables/cost-trend_fig1.csv`
- `tables/coverage.csv`
- `tables/cumulative_fig1.csv`
- `tables/design.csv`
- `tables/design_fig1.csv`
- `tables/district.csv`
- `tables/emergency.csv`
- `tables/epi-group.csv`
- `tables/epi-rate_fig1.csv`
- `tables/epi.csv`
- `tables/eq-island_fig1.csv`
- `tables/fktp-year.csv`
- `tables/fktp_fig1.csv`
- `tables/fktp_fig2.csv`
- `tables/fuh-readmit_fig1.csv`
- `tables/fuh-seg.csv`
- `tables/fuh-year_fig1.csv`
- `tables/fuh_fig1.csv`
- `tables/gap.csv`
- `tables/gaps.csv`
- `tables/geo-island_fig1.csv`
- `tables/heatmap_fig1.csv`
- `tables/incidence_fig1.csv`
- `tables/island.csv`
- `tables/los-class.csv`
- `tables/los.csv`
- `tables/mfgeo.csv`
- `tables/mfprov_fig1.csv`
- `tables/mort-group.csv`
- `tables/mort_fig1.csv`
- `tables/mvp_fig1.csv`
- `tables/ngroups_fig1.csv`
- `tables/pairs.csv`
- `tables/pareto.csv`
- `tables/phys-dx.csv`
- `tables/physchapter_fig1.csv`
- `tables/prev.csv`
- `tables/prev_fig1.csv`
- `tables/prev_fig2.csv`
- `tables/prov-top.csv`
- `tables/pyramid_fig1.csv`
- `tables/rate-prov_fig1.csv`
- `tables/readmit.csv`
- `tables/referrer.csv`
- `tables/refgeo_fig1.csv`
- `tables/refrate_fig1.csv`
- `tables/repr_fig1.csv`
- `tables/ses_fig1.csv`
- `tables/setting_fig1.csv`
- `tables/stable_fig1.csv`
- `tables/strata-year_fig1.csv`
- `tables/strata.csv`
- `tables/strata_fig1.csv`
- `tables/typology.csv`
- `tables/typology_fig1.csv`
- `tables/util_fig1.csv`
- `tables/visit-exact.csv`
- `tables/visit-rate.csv`

</details>

## How to cite

ARC Research Center, Mental Health (2026). *Mental disorders in Indonesia’s National Health Insurance, 2015-2024* (ARC Working Paper No. 10, version 1). ARC Institute. https://arcinstitute.or.id/working-papers/10/

`CITATION.cff` holds the same reference in a form GitHub and reference managers read.

## Licences

The code in `code/` is released under the MIT licence (`LICENSE`). The paper text in `paper/` and the tables in `outputs/` are released under the Creative Commons Attribution 4.0 International licence (`LICENSE-text`). The data themselves belong to their owners and are not covered by either licence.
