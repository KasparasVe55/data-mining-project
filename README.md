# What Determines Life Satisfaction in the Baltic States?

Code and outputs for the report *What Determines Life Satisfaction in the Baltic States?
Differences by Country and Age* (Data Science study programme, Faculty of Mathematics and
Informatics, Vilnius University).

We use European Social Survey rounds 9–11 (2018–2024, 12,791 respondents) to find the
determinants of life satisfaction (`stflife`, 0–10) in Estonia, Latvia and Lithuania, and
whether they explain the differences between countries and age groups. Five models are
compared on the same test set: OLS, ordinal logit, Lasso, MARS and a regression tree. The
ordinal logit is the final model.

## Reproducing the results

Requirements: R 4.5.2 or newer (tested with 4.5.2). RStudio is optional.

1. Open `data-mining-project.Rproj` in RStudio, or set the working directory to this folder.
   All scripts use paths relative to it.
2. Install the packages (only missing ones are installed):
   ```
   Rscript install_packages.R
   ```
3. Run all scripts in order:
   ```
   Rscript run_all.R
   ```
   This takes about 6 minutes. It rebuilds the data files in `data/` and overwrites
   the outputs in `outputs/`. The console output of each script is saved to
   `outputs/logs/<script>.txt`.

The scripts can also be run one by one with `Rscript scripts/<script>.R`, in the order below.

## Repository structure

| Path                    | Contents                                                          |
|-------------------------|-------------------------------------------------------------------|
| `data/`                 | ESS data subset (`ess_baltic_R9-R11.csv`). The `.rds` files made by the scripts are not committed. |
| `scripts/`              | Analysis scripts, numbered in run order                           |
| `outputs/tables/`       | Model results, metrics and checks (CSV)                           |
| `outputs/figures/`      | Plots of the outcome (`target/`) and of the models (`models/`)    |
| `outputs/predictions/`  | Test set predictions of each model, used for the comparison       |
| `outputs/logs/`         | Console output of each script, written by `run_all.R` (not committed) |
| `install_packages.R`    | Installs the required packages                                    |
| `run_all.R`             | Runs all scripts in order                                         |

## Scripts

| Script | What it does | Main outputs | Time |
|--------|--------------|--------------|------|
| `01_clean.R` | Turns ESS missing codes into `NA` and recodes variables | `data/ess_baltic_clean.rds` | < 1 s |
| `02_target_plots_short.R` | Plots of life satisfaction by country, round, age and predictors | `outputs/figures/target/` | 17 s |
| `03_train_test_split.R` | 80/20 split and 10 cross-validation folds, stratified by score, country and round, missing predictors imputed with training-set medians and modes | `data/ess_train.rds`, `data/ess_test.rds` | < 1 s |
| `04_tree_mars.R` | Regression tree and MARS | `tree_mars_metrics.csv`, `tree_*.pdf`, `mars_*.pdf` | 2 min |
| `05_lasso.R` | Lasso | `lasso_*.csv`, `lasso_*.pdf` | 2 s |
| `06a_ordered_logit_full_model.R` | Ordinal logit fitted on the training set, test predictions | `ologit_coefficients.csv`, `ologit_metrics.csv` | 3 s |
| `06c_ordered_logit_checks.R` | Proportional odds, linearity, multicollinearity and robustness checks | `ologit_check_*.csv` | 21 s |
| `06b_ordered_logit_analysis.R` | Model building, final model on all data, country and age gaps, interactions | `ologit_final_coefficients.csv`, `ologit_gaps.csv` | 3 min |
| `07_ols.R` | OLS with the same design as the ordinal logit, and the same checks | `ols_*.csv`, `ols_*.png` | 4 s |
| `08_compare_models.R` | Test set comparison of all models with a paired bootstrap | `model_comparison.csv`, `model_pairwise.csv` | 5 s |

`scripts/survey_design.R` is a helper used by `02`: it loads the clean data and sets up the
survey design with the ESS analysis weight `anweight`.

`06c` runs before `06b`, because `06b` reads the robustness table that `06c` saves.

## Where to find the results in the report

| Report | Source |
|--------|--------|
| 5.1 Training and test sets | `03_train_test_split.R` (log) |
| 5.2.1 OLS | `ols_model_building.csv`, `ols_metrics.csv`, `ols_check_*.csv` |
| 5.2.2 Ordinal logit: model building (likelihood ratio tests, cross-validated R²) | `06b` log, steps 5–7 |
| 5.2.3 Lasso: shrinkage and interactions | `05` log, sections 3b and 3c |
| 5.2.4 MARS and 5.2.5 Regression tree | `04` log, `tree_mars_metrics.csv` |
| Table A6 Test set performance | `model_comparison.csv` |
| Table A7 Pairwise differences | `model_pairwise.csv` |
| 6.1 Correlation of ordinal logit and OLS coefficients | `08` log, section 5 |
| Table A8 Odds ratios of the final model | `ologit_final_coefficients.csv` |
| Table A9 Country and age gaps | `ologit_gaps.csv` |
| 6.2 Interactions | `06b` log, step 9c |
| 6.3 Robustness checks | `ologit_check_*.csv`, `ols_check_*.csv` |

Tables are in `outputs/tables/`, logs in `outputs/logs/` after running `run_all.R`.

## Data

`data/ess_baltic_R9-R11.csv` — adapted from the European Social Survey (ESS):
ESS Round 9 (edition 3.3), Round 10 (edition 3.3), Round 10 self-completion (edition 3.2)
and Round 11 (edition 4.2); countries EE, LT, LV; selected variables only
(original file name: `ESS9e03_3-ESS10e03_3-ESS10SCe03_2-ESS11e04_2-subset.csv`).

- 12,791 respondents (LT 4,859, LV 3,193, EE 4,739).
- Source: the original ESS datasets are free to download from the [ESS Data Portal](https://ess.sikt.no/).
- Licence: ESS data are licensed under [CC BY-NC-SA 4.0](https://europeansocialsurvey.org/node/58).
  This adapted subset is shared under the same licence (non-commercial use, attribution, share alike).
- This subset was prepared by the project team and is not endorsed by ESS ERIC,
  which is not responsible for datasets stored outside the ESS Data Portal.
- Please cite the original data:
  - ESS ERIC (2026). ESS9 – integrated file, edition 3.3 [Data set]. Sikt. https://doi.org/10.21338/ess9e03_3
  - ESS ERIC (2025). ESS10 – integrated file, edition 3.3 [Data set]. Sikt. https://doi.org/10.21338/ess10e03_3
  - ESS ERIC (2025). ESS10 Self-completion – integrated file, edition 3.2 [Data set]. Sikt. https://doi.org/10.21338/ess10sce03_2
  - ESS ERIC (2026). ESS11 – integrated file, edition 4.2 [Data set]. Sikt. https://doi.org/10.21338/ess11e04_2
- Latvia Round 10 comes from the self-completion file (web/paper, not face-to-face) — answers may differ because of the survey mode.

## Authors

Kamilė Kakariekienė, Gytis Šimanskis, Aidas Vasiliauskas, Kasparas Veličkevičius.
