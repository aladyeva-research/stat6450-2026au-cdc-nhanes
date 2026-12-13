# NHANES diabetes: data cleaning and LASSO feature selection

This repository includes a self-contained Step1 workflow for the STAT 6450 project: clean the public National Health and Nutrition Examination Survey (NHANES) 2017–March 2020 files, encode five candidate predictor groups, fit weighted logistic LASSO, check selection stability, and reproduce the figures for the data-cleaning and feature-selection section.

## Run Step1

The two main notebooks follow the same naming pattern:

- [Step1_Initial_Cleaning_and_LASSO.Rmd](Step1_Initial_Cleaning_and_LASSO.Rmd): data cleaning, weighted logistic LASSO, nested cross-validation, selection stability, and descriptive figure code.
- [Step2_Model_Optimization.Rmd](Step2_Model_Optimization.Rmd): the separate final-modeling stage.

The final Step1 notebook replaces the earlier plain `.R` analysis file. Its rendered output is [Step1_Initial_Cleaning_and_LASSO.html](Step1_Initial_Cleaning_and_LASSO.html).

Download this repository as a ZIP and extract all folders, or clone it. In RStudio, set the working directory to the repository root, run the setup once, open the Step1 Rmd, and click **Knit**:

```r
source("setup_nhanes_R.R")
```

Or run the whole notebook from a terminal:

```sh
Rscript run_step1.R
```

The setup checks/installs `foreign`, `glmnet`, `jsonlite`, `knitr`, and `rmarkdown` in the repository's `.r-library/`. First-time installation needs internet if packages are missing. HTML rendering needs Pandoc, included with RStudio. Figure export needs Cairo support. All raw data, fold assignments, verification inputs, and five descriptive figure scripts are included. No machine-specific working-directory path is required.

The default run uses **20 repeats** and reproduces the reported selection-stability experiment. It saves verified checkpoints for resuming the same analysis. For a shorter execution check:

```sh
Rscript run_step1.R --smoke
```

The smoke check uses two repeats and writes its outputs under `results/smoke_cleaning_lasso_R/`; those percentages do not reproduce the report's 20-repeat results.

## Included files

| Path | Purpose |
|---|---|
| `Step1_Initial_Cleaning_and_LASSO.Rmd` | Final cleaning and LASSO analysis, with all analysis code included directly |
| `Step1_Initial_Cleaning_and_LASSO.html` | Rendered notebook with code, output tables, and plots |
| `setup_nhanes_R.R` | Checks/installs analysis and knitting packages |
| `run_step1.R` | Knits Step1 with 20 repeats; optional two-repeat smoke check |
| `render_step1_figures.R` | Regenerates five descriptive figures from Step1 CSV outputs |
| `data/raw/` | Eight unmodified public CDC component files and source/checksum manifest; Step1 uses P_DEMO, P_DIQ, and P_BMX |
| `inputs/cleaning_lasso_reference/` | Required fold assignments and reproduction checks |
| `figures/` | R source for descriptive figures; see its README |
| `reference_results/step1/` | Verified output tables and execution checks |

`run_step1.R` executes only Step1. The saved original Step2 HTML is a historical snapshot for its cleaning and missingness graphic; see the meals-away correction report below. Its numerical models remain valid because final model inputs are unchanged.

## Expected Step1 results

The notebook checks these counts as it rebuilds the data:

- 15,560 original demographic records; 14,300 with the required examination/weight information.
- 8,457 eligible adults aged 20 years or older, not known to be pregnant.
- 8,206 with definite yes/no diabetes responses.
- **8,038 complete cases, including 1,278 diabetes cases.**

The outcome is existing **self-reported diagnosed diabetes**, defined by `DIQ010 = 1` versus `2`. Age at diagnosis is not used as an exclusion, and the outcome does not identify diabetes subtype. Borderline/refused/unknown responses are not coded as non-diabetes. Missing predictors are not imputed in this baseline complete-case analysis. Valid high BMI values and age 80+ are retained.

Age, body mass index (BMI), sex, race/ethnicity, and education form 12 predictor columns plus a separate unpenalized intercept. Age is coded as `(age - 50)/10` and BMI as `(BMI - 25)/5`. Weighted standardization for penalization is fitted separately within every training sample.

LASSO uses the binomial log-likelihood with an L1 penalty and selects among 13 penalty values from 0.0001 to 1 by weighted validation log loss. The final minimum-loss fit uses **lambda = 0.001**, retains **10 of 12 columns**, and retains at least one column from each of the five candidate groups. The two excluded columns are the education contrasts for 9–11th grade and high school/General Educational Development, relative to less than ninth grade. This does not imply that those categories have no association with diabetes.

Five inner folds select the penalty within each of five outer training samples. Whole primary sampling units (PSUs), identified by the stratum/PSU pair, stay together. Repeating the nested procedure with 20 PSU partitions gives 100 outer training fits per selection rule. Minimum-loss group retention is 100% for all five groups. Under the one-standard-error rule, retention is BMI 100%, age 100%, sex 65%, race/ethnicity 46%, and education 89%. These are descriptive selection frequencies across splits of the same cohort, not p-values or population confidence intervals.

The saved reference CSVs check that the cleaning and fits reproduce the original analysis. They do not replace the raw inputs or supply model predictions during fitting. The original fold assignments are included to reproduce the original tuning; repeated splits are regenerated from recorded seeds. Small numerical differences between R/package versions are checked with tolerances.

## Outputs and figures

The full run writes to `results/cleaning_lasso_R/`. Important outputs include:

- `cleaned_diabetes_candidates.csv`, `cleaned_diabetes_complete_cases.csv`, and `cleaned_master_with_flags.csv`.
- `cohort_flow.csv`, `missingness.csv`, and `category_counts.csv`.
- `LASSO_full_data_tuning.csv`, `LASSO_final_coefficients.csv`, and `LASSO_selected_predictors.csv`.
- `repeated_nested_CV/factor_retention_summary.csv` and the corresponding contrast-retention and verification tables.
- `Cleaning_and_LASSO.png`, `LASSO_residual_diagnostics.png`, and `repeated_nested_CV/repeated_nested_CV.png`.
- `report_figures/`: cohort flow, complete-case demographic pies, demographic comparison before/after filtering, five-predictor distributions, and age/BMI centering comparisons.
- `verification.json` and `R_sessionInfo.txt`, recording checks and software versions.

To redraw only the descriptive figures after an analysis run:

```sh
Rscript render_step1_figures.R
```

Or point it to an existing Step1 result folder:

```sh
Rscript render_step1_figures.R "path/to/results/cleaning_lasso_R"
```

Continuous-distribution figures show individual participant dots as well as histogram counts. Vertical jitter separates overlapping dots without changing measured age/BMI values. Pie percentages describe the unweighted analyzed sample; they are not survey-weighted national estimates. “Before filtering” in the demographic comparison means the 8,206 eligible adults with definite outcomes, before missing-predictor exclusion.

Generated results, local R libraries, and checkpoints are ignored by Git. Selected tested tables and image previews are stored separately under `reference_results/` and `figures/examples/`.

### Figure previews

![Five preselected predictor distributions, with participant dots for age and BMI](figures/examples/NHANES_Preselected_Predictor_Distributions_Preview.png)

![Demographics before and after complete-case filtering](figures/examples/NHANES_Demographic_Before_After_Preview.png)

## Public data and methods

The raw files are unmodified, publicly released CDC data from the combined 2017–March 2020 pre-pandemic release. See the [NHANES website](https://wwwn.cdc.gov/nchs/nhanes/default.aspx), [demographics documentation](https://wwwn.cdc.gov/Nchs/Data/Nhanes/Public/2017/DataFiles/P_DEMO.htm), [diabetes documentation](https://wwwn.cdc.gov/Nchs/Data/Nhanes/Public/2017/DataFiles/P_DIQ.htm), and [body-measurement documentation](https://wwwn.cdc.gov/Nchs/Data/Nhanes/Public/2017/DataFiles/P_BMX.htm). Source URLs and checksums are in `data/raw/source_manifest.json`.

Method references: [Friedman, Hastie & Tibshirani (2010), glmnet](https://doi.org/10.18637/jss.v033.i01) and [Varma & Simon (2006), validation of model selection](https://doi.org/10.1186/1471-2105-7-91).

## Step2 meals-away correction (13 December 2026)

The [CDC P_DBQ codebook](https://wwwn.cdc.gov/Nchs/Data/Nhanes/Public/2017/DataFiles/P_DBQ.htm#DBD895) defines `DBD895 = 5555` as **more than 21 meals per week**, a valid open-ended response. Only `7777` (refused), `9999` (do not know), and genuinely missing responses are missing. The previous `>=22` rule incorrectly discarded `5555`.

The corrected notebook uses `step2_meals_coding.R`, preserving 5555 as a code, not an exact meal count. A guard stops numerical modeling if an open-ended response survives complete-case filtering, requiring explicit categorical or censored treatment.

There are seven such responses in the original file, two among the 8,038 Step1 complete cases, and none in the final Step2 cohort. One lacks both pesticide-use responses; the other lacks income. Meal missingness changes from **15 to 13** among the 8,038 baseline participants. Final membership remains **6,563 participants, including 1,043 diabetes cases**. Model inputs, likelihood-based AIC/BIC, coefficients, survey-adjusted odds ratios, influence counts, and paired validation results are unchanged. Step1 cleaning and LASSO results are unchanged.

```sh
Rscript render_step2_meals_check.R
```

This checks/installs `foreign`, `survey`, `jsonlite`, `knitr`, and `rmarkdown`; rendering also needs Pandoc (bundled with RStudio). It independently rebuilds cohorts from all eight original CDC files, compares rules, refits baseline/extended/AIC-selected models and survey estimates, and performs a paired fixed-seed PSU validation check. The new folds verify equality under this correction; they do not reconstruct the historical notebook's RNG state or replace selection-inside-training validation. The extra raw files are `P_DBQ`, `P_PUQMEC`, `P_SLQ`, `P_PAQ`, and `P_DSQTOT`; sources and checksums are in the manifest.

See [current correction source](Step2_Meals_Coding_Check.Rmd), [executed correction report](Step2_Meals_Coding_Check.html), and `reference_results/step2_meals_fix/` for verified tables and corrected Figure 3. Generated outputs go to `results/step2_meals_fix/`. The original full notebook requires its listed plotting dependencies and Step1 outputs; the lean correction report does not rerun Step1 LASSO. The historical Step2 HTML was not fully re-knitted; its cleaning and missingness figure are superseded by the correction report.
