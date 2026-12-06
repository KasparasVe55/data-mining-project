# Runs the whole analysis in the right order and reproduces all outputs
# run from the repository folder (or open data-mining-project.Rproj first):
#   Rscript install_packages.R   (once)
#   Rscript run_all.R
# every script runs in its own R process, as when it is run on its own,
# so nothing is carried over between scripts
# the console output of each script is saved to outputs/logs/<script>.txt,
# some numbers in the report are only printed there (see README)

if (!file.exists("scripts/01_clean.R")) {
  stop("Run this from the repository folder (the one with run_all.R and scripts/).")
}

# 06c before 06b: 06b reads the robustness table that 06c saves
# 08 last: it compares the test predictions of all models
steps <- c(
  "01_clean.R",                      # clean data          -> data/ess_baltic_clean.rds
  "02_target_plots_short.R",         # plots of the outcome -> outputs/figures/target/
  "03_train_test_split.R",           # 80/20 split, folds  -> data/ess_train.rds, data/ess_test.rds
  "04_tree_mars.R",                  # regression tree and MARS
  "05_lasso.R",                      # Lasso
  "06a_ordered_logit_full_model.R",  # ordinal logit, test predictions
  "06c_ordered_logit_checks.R",      # ordinal logit assumption and robustness checks
  "06b_ordered_logit_analysis.R",    # ordinal logit model building, final model, gaps (several minutes)
  "07_ols.R",                        # OLS, the same design as the ordinal logit
  "08_compare_models.R"              # test set comparison of all models
)

rscript <- file.path(R.home("bin"), "Rscript")   # the same R that runs this file
dir.create("outputs/logs", showWarnings = FALSE, recursive = TRUE)

total <- Sys.time()
for (s in steps) {
  log_file <- file.path("outputs/logs", sub("\\.R$", ".txt", s))
  cat(sprintf("%-34s", s))
  start  <- Sys.time()
  status <- system2(rscript, file.path("scripts", s), stdout = log_file, stderr = log_file)
  secs   <- as.numeric(difftime(Sys.time(), start, units = "secs"))
  if (status != 0) {
    cat("FAILED\n")
    stop("Script ", s, " failed, see ", log_file)
  }
  cat(sprintf("done in %5.0f s\n", secs))
}
cat(sprintf("All %d scripts finished in %.1f min. Logs are in outputs/logs/.\n",
            length(steps), as.numeric(difftime(Sys.time(), total, units = "mins"))))
