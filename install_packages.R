# Installs the R packages the project needs (only the ones that are missing)
# run once before run_all.R, from the repository folder:
#   Rscript install_packages.R
# tested with R 4.5.2

packages <- c(
  "dplyr",       # data handling, all scripts
  "survey",      # survey weights and design-based standard errors
  "ggplot2", "gridExtra", "corrplot", "scales",   # plots in 02_target_plots_short.R
  "caret", "rpart", "rpart.plot", "earth",        # regression tree and MARS, 04_tree_mars.R
  "glmnet",      # Lasso, 05_lasso.R
  "MASS",        # ordinal logit (polr), 06b_ordered_logit_analysis.R
  "ordinal",     # proportional odds check, 06c_ordered_logit_checks.R
  "car"          # GVIF (multicollinearity), 06c and 07_ols.R
)

missing <- packages[!packages %in% rownames(installed.packages())]

if (length(missing) > 0) {
  cat("Installing:", missing, "\n")
  install.packages(missing, repos = "https://cloud.r-project.org")
} else {
  cat("All packages are already installed.\n")
}

# stop with a clear message if something did not install
failed <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(failed) > 0) stop("These packages could not be installed: ",
                             paste(failed, collapse = ", "))
cat("Ready:", length(packages), "packages available.\n")
