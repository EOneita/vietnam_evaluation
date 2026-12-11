# Evaluation of a bear bile demand reduction campaign in Nghe An, Vietnam

Analysis code for Davis et al., "An evaluation of a bear bile demand reduction campaign in Vietnam" (in revision, *Ecology and Society*).

The campaign ran in Quỳnh Lương commune (treatment) from October 2023 to October 2024. Quỳnh Thọ commune was the control. Surveys were carried out before (October–November 2022, n = 767) and after (February–June 2025, n = 923) the campaign, in a Before-After-Control-Treatment design.

## Contents

| File | What it does |
|---|---|
| `analysis.qmd` | Runs every analysis in the manuscript and Appendix, in manuscript order |
| `R/01_import_prep.R` | Imports both survey exports, harmonises the Vietnamese (2022) and English (2025) versions, and builds `df_combined` |
| `R/02_interviewers.R` | Interviewer coding, confirmed by the field team |
| `R/03_lca_prep.R` | Separate import for the latent class analysis (adds education; keeps "don't know" as a category) |
| `data/` | Survey exports (see below) |
| `output/` | Tables and figures written by `analysis.qmd` |

## Data

Place the two Kobo Toolbox exports in `data/`:

- `Bear_Bile_Demand_Reduction_Pre-Implementation_Survey_-_all_versions_-_Vietnamese_-_2025-06-17-20-07-41.xlsx`
- `Bear_Bile_Demand_Reduction_Post-Implementation_Survey_-_all_versions_-_English_en_-_2025-06-17-20-03-10.xlsx`

<!-- Add data availability statement here (e.g., repository DOI, or "available from the authors on reasonable request"). -->

## Running the analysis

```
quarto render analysis.qmd
```

R 4.3 or later. The pre-campaign export contains Vietnamese text, so run R in a UTF-8 locale.

Packages (CRAN): tidyverse, readxl, janitor, stringi, MASS, nnet, ordinal, lme4, blme, logistf, MatchIt, poLCA, knitr. Optional: gt (Word versions of some tables).

## Outputs and where they appear

| Output | Manuscript |
|---|---|
| `figure-3-prevalence.png`, `figure-3-prevalence-values.csv` | Figure 3 |
| chunk `table-3` | Table 3 |
| `figure-S1-model-selection.png` | Appendix: model selection flowchart |
| `table-5-firth.csv` | Table 5 |
| chunk `lifetime-use` | Results and Discussion: lifetime use as a check on reporting |
| `table-S8-reporting-checks.csv`, `table-S8-concealment-scenarios.csv` | Appendix Table S8: past-year use and gift exchange among admitted lifetime users; concealment scenarios |
| chunk `medicine` | Results: medicine used |
| `figure-4-gifting.png` | Figure 4 |
| `figure-5-beliefs.png`, `figure-5-beliefs-values.csv` | Figure 5 |
| `table-S1-lca-fit.csv`, `table-S3-lca-covariates.csv` | Appendix S1 (latent class analysis) |
| `table-S5-interviewer-robustness.csv`, `interviewer-icc.csv` | Appendix Table S5 |
| `table-S6-dont-know-by-interviewer.csv` | Appendix Table S6 |
| `table-S7-crosswise.csv` | Appendix Table S7 |

## Coding conventions

- `group`: 0 = control, 1 = treatment. `time`: 0 = 2022, 1 = 2025. `group:time` is the difference-in-differences term.
- `gender`: 1 = woman.
- Belief items: 1 = strongly disagree to 5 = strongly agree; "don't know" is missing in the ordinal models.
- Interviewers: one interviewer worked in both survey rounds. Vinh University students who each conducted one interview in 2022 are pooled. Two entries are treated as typos (CFD → CTD, CTTF → CTTD). The sensitivity coding `interviewer_B` reverses both choices.

## Notes

- Past-year use is modelled with Firth's penalized logistic regression (`logistf`), because some covariate categories contain no users.
- Only one respondent strongly agreed that bears are common in the wild, so that category in Table 5 cannot be estimated.
- The crosswise question paired lifetime bear bile use with being born between August and December. That share is close to 50%, so the crosswise estimates are too imprecise to interpret; they are reported for transparency.
