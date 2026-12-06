# OLS regression for life satisfaction (stflife)
# input:  data/ess_train.rds (with fold column), data/ess_test.rds (from 03_train_test_split.R),
#         data/ess_baltic_clean.rds (full data, has psu_id and strat_id, from 01_clean.R)
# output: outputs/figures/models/ols_*.png
#         outputs/tables/ols_*.csv
#         outputs/predictions/ols_test.csv (test predictions, for comparing all models)

library(dplyr)
library(car)
library(survey)

options(survey.lonely.psu = "adjust")


# 1. setup
outcome <- "stflife"
predictors <- c("agea", "female", "hincfel", "activity_grp", "health", "sclmeet",
                "partner", "trstprl", "rlgdgr", "eisced", "domicil", "russian_home",
                "inprdsc", "sclact", "hhmmb", "ppltrst", "stfeco", "stfhlth",
                "aesfdrk", "ever_unemployed", "cntry", "round")

train_file <- "data/ess_train.rds"
test_file  <- "data/ess_test.rds"
full_file  <- "data/ess_baltic_clean.rds"

fig_dir  <- "outputs/figures/models"
tab_dir  <- "outputs/tables"
pred_dir <- "outputs/predictions"
dir.create(fig_dir,  showWarnings = FALSE, recursive = TRUE)
dir.create(tab_dir,  showWarnings = FALSE, recursive = TRUE)
dir.create(pred_dir, showWarnings = FALSE, recursive = TRUE)

fmt <- function(x, d = 2) formatC(x, format = "f", digits = d)

train <- readRDS(train_file)
test  <- readRDS(test_file)
full  <- readRDS(full_file)
stopifnot("fold" %in% names(train))

# variables treated as numeric
num_vars <- c("female", "hincfel", "health", "partner", "trstprl", "rlgdgr",
              "russian_home", "inprdsc", "ppltrst", "stfeco", "stfhlth",
              "aesfdrk", "ever_unemployed")

# factor with a chosen reference level
set_ref <- function(x, ref) {
  x <- factor(x)
  if (ref %in% levels(x)) relevel(x, ref = ref) else x
}

# select columns, set types and reference levels, build age groups and lv_r10
prep <- function(x) {
  x %>%
    select(idno, essround, all_of(outcome), all_of(predictors), anweight,
           imputed, any_of("fold")) %>%
    mutate(across(all_of(c(outcome, num_vars)), as.numeric),
           cntry        = set_ref(cntry, "LT"),
           round        = factor(as.character(round),
                                 levels = unique(as.character(round)[order(essround)])),
           activity_grp = set_ref(activity_grp, "Working"),
           age5    = cut(agea, breaks = c(14, 29, 44, 59, 74, Inf),
                         labels = c("15-29", "30-44", "45-59", "60-74", "75+")),
           domicil = factor(domicil, levels = 1:5),
           sclact  = factor(sclact,  levels = 1:5),
           sclmeet = factor(sclmeet, levels = 1:7),
           eisced  = relevel(factor(eisced, levels = 1:7), ref = "4"),
           hhmmb   = factor(pmin(hhmmb, 6), levels = 1:6,
                            labels = c(1:5, "6+")),
           lv_r10  = as.integer(cntry == "LV" & round == "R10 2020-22"))
}

# give x the same factor levels as ref
align <- function(x, ref) {
  for (v in c("cntry", "round", "activity_grp"))
    x[[v]] <- factor(as.character(x[[v]]), levels = levels(ref[[v]]))
  x
}

# d = train, test_d = test, dF = train + test; w = weights with mean 1
d      <- prep(train) %>% mutate(w = anweight / mean(anweight))
test_d <- align(prep(test), d)
dF     <- bind_rows(prep(train), prep(test)) %>%
  mutate(w = anweight / mean(anweight)) %>% align(d)

# model formulas
rhs_main  <- c("cntry", "round", "lv_r10", "age5", "female", "hincfel",
               "activity_grp", "health", "sclmeet", "partner", "trstprl", "rlgdgr")
rhs_other <- c("eisced", "domicil", "russian_home", "inprdsc", "sclact", "hhmmb",
               "ppltrst", "stfeco", "stfhlth", "aesfdrk", "ever_unemployed")
f0   <- stflife ~ 1
f1   <- stflife ~ cntry + round + lv_r10 + age5
f2   <- reformulate(rhs_main, response = outcome)
f_m3 <- reformulate(c(rhs_main, rhs_other), response = outcome)

# checks: no missing values, lv_r10 not all 0, no duplicated respondents
model_vars <- all.vars(f_m3)
stopifnot(!anyNA(d[model_vars]), !anyNA(test_d[model_vars]), !anyNA(dF[model_vars]),
          "lv_r10 is all 0, check the round label" = sum(d$lv_r10) > 0,
          !anyDuplicated(paste(dF$cntry, dF$round, dF$idno)))


# 2. data description and helper functions
c(train = nrow(train), test = nrow(test), all = nrow(dF),
  train_imputed = sum(train$imputed), test_imputed = sum(test$imputed))

# weighted mean of stflife: all, not imputed, imputed
wm <- function(x) weighted.mean(x$stflife, x$anweight)
round(c(all = wm(dF), not_imputed = wm(filter(dF, !imputed)),
        imputed = wm(filter(dF, imputed))), 3)

# share of imputed rows by country x round and by age group
imp <- filter(dF, imputed)
round(100 * table(imp$cntry, imp$round) / table(dF$cntry, dF$round), 1)
round(100 * table(imp$age5) / table(dF$age5), 1)

# weighted distribution of the outcome in train
round(100 * prop.table(xtabs(w ~ stflife, data = d)), 1)

# weighted RMSE, MAE and R2
wmetrics <- function(obs, pred, w) {
  c(RMSE     = sqrt(sum(w * (obs - pred)^2) / sum(w)),
    MAE      = sum(w * abs(obs - pred)) / sum(w),
    Rsquared = 1 - sum(w * (obs - pred)^2) /
      sum(w * (obs - weighted.mean(obs, w))^2))
}

key <- function(x) paste(x$cntry, x$round, x$idno)

# survey design (psu, strata, weights) restricted to the rows used in the model
design_for <- function(dm) {
  dm_cols <- dm %>% mutate(key = key(dm), in_model = TRUE) %>%
    select(-idno, -anweight, -w)
  dat <- full %>%
    mutate(key = key(.),
           strat_id = as.integer(factor(strat_id))) %>%
    select(key, psu_id, strat_id, anweight) %>%
    left_join(dm_cols, by = "key") %>%
    mutate(in_model = !is.na(in_model))
  des <- subset(svydesign(ids = ~psu_id, strata = ~strat_id, weights = ~anweight,
                          data = dat, nest = TRUE), in_model)
  stopifnot(nrow(des) == nrow(dm))
  des
}

# weighted lm (point estimates) + svyglm (survey standard errors)
fit_ols <- function(dm, f = f_m3, des = NULL) {
  if (is.null(des)) des <- design_for(dm)
  m <- lm(f, data = dm, weights = w)
  s <- do.call(svyglm, list(formula = f, design = des))
  b  <- coef(s)
  se <- sqrt(diag(vcov(s)))[names(b)]
  stopifnot(!anyNA(coef(m)), max(abs(b - coef(m)[names(b)])) < 1e-4)
  list(lm = m, svy = s,
       tab = data.frame(term = names(b), coef = unname(b), se = unname(se),
                        p = 2 * pnorm(-abs(unname(b) / unname(se))),
                        row.names = NULL))
}

# coefficient table with 95% CI and standardized coefficients (per 1 weighted sd)
std_coef <- function(res, dm) {
  X   <- model.matrix(res$lm)[, -1]
  wn  <- dm$w / sum(dm$w)
  wsd <- apply(X, 2, function(x) sqrt(sum(wn * (x - sum(wn * x))^2)))
  res$tab %>%
    filter(term != "(Intercept)") %>%
    transmute(term,
              estimate     = coef,
              std.error    = se,
              statistic    = coef / se,
              p.value      = p,
              conf.low     = coef - 1.96 * se,
              conf.high    = coef + 1.96 * se,
              std_estimate = coef * unname(wsd[term])) %>%
    arrange(desc(abs(std_estimate)))
}

# Wald test for each variable (all its dummies together)
var_tests <- function(res) {
  labs <- attr(terms(formula(res$lm)), "term.labels")
  out  <- t(sapply(labs, function(v) {
    r <- regTermTest(res$svy, as.formula(paste("~", v)), method = "Wald")
    c(F = unname(r$Ftest), df = unname(r$df), p = unname(r$p))
  }))
  as.data.frame(out)
}


# 3. model building on train (M1 -> M2 -> M3), CV and test set
m0 <- lm(f0,   data = d, weights = w)
m1 <- lm(f1,   data = d, weights = w)
m2 <- lm(f2,   data = d, weights = w)
m3 <- lm(f_m3, data = d, weights = w)
fits <- list(M1 = m1, M2 = m2, M3 = m3)

fit_stats <- function(m) c(terms = length(coef(m)) - 1,
                           R2 = summary(m)$r.squared,
                           adjR2 = summary(m)$adj.r.squared, AIC = AIC(m))

# F test: does the bigger model fit better than the smaller one
f_test <- function(small, big) {
  a <- anova(small, big)
  c(F = a$F[2], df = a$Df[2], p = a$`Pr(>F)`[2])
}
f_tests <- rbind(`M1 vs M0` = f_test(m0, m1), `M2 vs M1` = f_test(m1, m2),
                 `M3 vs M2` = f_test(m2, m3))

# cross-validation on the folds from the split script
cv_ols <- function(f, data) {
  do.call(rbind, lapply(sort(unique(data$fold)), function(k) {
    fit <- lm(f, data = data[data$fold != k, ], weights = w)
    te  <- data[data$fold == k, ]
    data.frame(fold = k, y = te[[outcome]], pred = predict(fit, newdata = te),
               wt = te$anweight)
  }))
}
cv_summary <- function(o) {
  r2_fold <- sapply(split(o, o$fold), function(x)
    wmetrics(x$y, x$pred, x$wt)[["Rsquared"]])
  c(wmetrics(o$y, o$pred, o$wt),
    R2_fold_sd = sd(r2_fold), R2_fold_min = min(r2_fold), R2_fold_max = max(r2_fold))
}
cv_tab <- t(sapply(list(M1 = f1, M2 = f2, M3 = f_m3),
                   function(f) cv_summary(cv_ols(f, d))))

# test set metrics (predictions limited to 0-10)
test_metrics <- function(m, te)
  wmetrics(te[[outcome]], pmin(pmax(predict(m, newdata = te), 0), 10), te$anweight)
test_tab <- t(sapply(fits, test_metrics, te = test_d))

fit_tab <- cbind(t(sapply(fits, fit_stats)),
                 CV_R2 = cv_tab[, "Rsquared"], CV_RMSE = cv_tab[, "RMSE"],
                 CV_MAE = cv_tab[, "MAE"], CV_R2_fold_sd = cv_tab[, "R2_fold_sd"],
                 test_R2 = test_tab[, "Rsquared"], test_RMSE = test_tab[, "RMSE"],
                 test_MAE = test_tab[, "MAE"])
print(fit_tab, digits = 3)
print(f_tests, digits = 4)

# how coefficients change from M2 to M3
cmp_m2_m3 <- data.frame(M2 = coef(m2), M3 = coef(m3)[names(coef(m2))])
cmp_m2_m3$change <- cmp_m2_m3$M3 - cmp_m2_m3$M2
print(cmp_m2_m3[-1, ], digits = 3)

# final model on train: coefficients and Wald tests
res_train  <- fit_ols(d)
coef_train <- std_coef(res_train, d)
print(coef_train %>% select(term, estimate, std.error, conf.low, conf.high,
                            p.value, std_estimate), digits = 3)

wald_train <- var_tests(res_train)
print(wald_train[order(wald_train$p), ], digits = 4)

# plot: standardized coefficients
coef_plot <- function() {
  imp <- coef_train %>% arrange(abs(std_estimate))
  par(mar = c(5, 12, 4, 2))
  barplot(imp$std_estimate, names.arg = imp$term, horiz = TRUE, las = 1,
          cex.names = 0.6, col = ifelse(imp$std_estimate > 0, "steelblue", "tomato"),
          xlab = "Standardized coefficient (points per 1 sd)",
          main = "OLS: coefficients")
  abline(v = 0)
}
f_coef <- file.path(fig_dir, "ols_coef.png")
png(f_coef, width = 8, height = 10, units = "in", res = 300)
coef_plot()
invisible(dev.off())

# test predictions (limited to 0-10) and metrics
pred_raw  <- predict(m3, newdata = test_d)
pred_test <- pmin(pmax(pred_raw, 0), 10)
stopifnot(!anyNA(pred_test))

metrics <- rbind(OLS = wmetrics(test_d[[outcome]], pred_test, test_d$anweight))
metrics <- data.frame(Model = rownames(metrics), round(metrics, 4), row.names = NULL)
metrics

cv_res <- data.frame(Model = "OLS", RMSE_cv = unname(cv_tab["M3", "RMSE"]))
cv_res

# plot: observed vs predicted
obs_pred <- function() {
  boxplot(pred_test ~ test_d[[outcome]], at = sort(unique(test_d[[outcome]])),
          xlim = c(-0.5, 10.5), ylim = c(0, 10), axes = FALSE,
          xlab = "Observed", ylab = "Predicted", main = "OLS: Obs vs Pred")
  axis(1, at = 0:10)
  axis(2)
  box()
  abline(0, 1, col = "red", lty = 2)
}
f_obs <- file.path(fig_dir, "ols_obs_pred.png")
png(f_obs, width = 7, height = 5, units = "in", res = 300)
obs_pred()
invisible(dev.off())

write.csv(coef_train, file.path(tab_dir, "ols_coefficients.csv"), row.names = FALSE)
write.csv(metrics,    file.path(tab_dir, "ols_metrics.csv"),      row.names = FALSE)
write.csv(data.frame(model = rownames(fit_tab), fit_tab),
          file.path(tab_dir, "ols_model_building.csv"), row.names = FALSE)

stopifnot(all(c("idno", "cntry", "essround", "anweight", "imputed") %in% names(test)))
predictions <- data.frame(idno     = test$idno,
                          cntry    = test$cntry,
                          essround = test$essround,
                          stflife  = test[[outcome]],
                          anweight = test$anweight,
                          imputed  = test$imputed,
                          pred_ols = pred_test)
write.csv(predictions, file.path(pred_dir, "ols_test.csv"), row.names = FALSE)


# 4. final model on train + test, gaps and interactions
desF     <- design_for(dF)
res_all  <- fit_ols(dF, f_m3, desF)
res1_all <- fit_ols(dF, f1, desF)
coef_all <- std_coef(res_all, dF)
write.csv(coef_all, file.path(tab_dir, "ols_final_coefficients.csv"), row.names = FALSE)

print(coef_all %>% select(term, estimate, std.error, conf.low, conf.high,
                          p.value, std_estimate), digits = 3)

cf <- function(term, res = res_all) res$tab$coef[res$tab$term == term]
r_terms <- grep("^round", res_all$tab$term, value = TRUE)

# adjusted mean of the outcome if everyone had value val of var (with 95% CI)
scenario <- function(res, data, var, values) {
  data$lv_r10 <- 0L
  t(sapply(values, function(val) {
    nd <- data
    nd[[var]] <- factor(val, levels = levels(data[[var]]))
    X    <- model.matrix(delete.response(terms(res$lm)), data = nd,
                         xlev = res$lm$xlevels)
    xbar <- colSums(X * nd$anweight) / sum(nd$anweight)
    b    <- coef(res$svy)[colnames(X)]
    V    <- vcov(res$svy)[colnames(X), colnames(X)]
    est  <- sum(xbar * b)
    se   <- sqrt(drop(t(xbar) %*% V %*% xbar))
    c(est = est, lo = est - 1.96 * se, hi = est + 1.96 * se)
  }))
}

# raw means vs adjusted means (M1 = country, round, age; M3 = all predictors)
gap_tab <- function(var) {
  vals <- levels(dF[[var]])
  s1 <- scenario(res1_all, dF, var, vals)
  s3 <- scenario(res_all,  dF, var, vals)
  raw <- sapply(vals, function(v) {
    i <- dF[[var]] == v
    weighted.mean(dF[[outcome]][i], dF$anweight[i])
  })
  data.frame(variable = var, group = vals, raw_mean = unname(raw),
             M1 = s1[, "est"], M1_lo = s1[, "lo"], M1_hi = s1[, "hi"],
             M3 = s3[, "est"], M3_lo = s3[, "lo"], M3_hi = s3[, "hi"],
             row.names = NULL)
}
gaps <- rbind(gap_tab("cntry"), gap_tab("age5"))
write.csv(gaps, file.path(tab_dir, "ols_gaps.csv"), row.names = FALSE)
print(gaps, digits = 2)

# interaction blocks: A = country x (income, health, trust), B = country x age,
# C = age x (income, health, trust)
int_terms <- list(A = ~ cntry:hincfel + cntry:health + cntry:trstprl,
                  B = ~ cntry:age5,
                  C = ~ age5:hincfel + age5:health + age5:trstprl)
f_int   <- lapply(int_terms, function(f)
  update(f_m3, as.formula(paste(". ~ . +", deparse(f[[2]], width.cutoff = 500)))))
res_int <- lapply(f_int, fit_ols, dm = dF, des = desF)

# Wald test per block, Bonferroni threshold 0.05 / 3
wald_int <- t(sapply(names(res_int), function(k) {
  r <- regTermTest(res_int[[k]]$svy, int_terms[[k]], method = "Wald")
  c(F = unname(r$Ftest), df = unname(r$df), p = unname(r$p),
    R2_gain = summary(res_int[[k]]$lm)$r.squared - summary(res_all$lm)$r.squared)
}))
wald_int <- data.frame(block = rownames(wald_int), wald_int,
                       significant = wald_int[, "p"] < 0.05 / 3, row.names = NULL)
write.csv(wald_int, file.path(tab_dir, "ols_interactions.csv"), row.names = FALSE)
print(wald_int, digits = 4)

# effect of a term within each level of var (main effect + interaction)
by_level <- function(s, term, var, lev) {
  b <- coef(s); V <- vcov(s)
  sapply(lev, function(l) {
    nm <- term
    if (l != lev[1]) {
      int <- c(paste0(var, l, ":", term), paste0(term, ":", var, l))
      nm  <- c(term, int[int %in% names(b)])
    }
    est <- sum(b[nm]); se <- sqrt(sum(V[nm, nm]))
    c(est = est, lo = est - 1.96 * se, hi = est + 1.96 * se)
  })
}
eff_tab <- function(s, vars, var, lev)
  do.call(rbind, lapply(vars, function(v)
    data.frame(term = v, group = lev, t(by_level(s, v, var, lev)), row.names = NULL)))

lev_c <- levels(dF$cntry)
lev_a <- levels(dF$age5)
eff_A <- eff_tab(res_int$A$svy, c("hincfel", "health", "trstprl"), "cntry", lev_c)
eff_B <- eff_tab(res_int$B$svy, paste0("age5", lev_a[-1]), "cntry", lev_c)
eff_C <- eff_tab(res_int$C$svy, c("hincfel", "health", "trstprl"), "age5", lev_a)

print(eff_A, digits = 3)
print(eff_B, digits = 3)
print(eff_C, digits = 3)

# message about the interaction blocks
sig_blocks <- wald_int$block[wald_int$significant]
int_msg <- if (length(sig_blocks) == 0) {
  "No block is significant after the Bonferroni correction"
} else {
  paste0("After the Bonferroni correction block(s) ", paste(sig_blocks, collapse = ", "),
         " are significant")
}

# separate model for each country (description only, not tested)
fits_cn <- lapply(setNames(lev_c, lev_c), function(cn) {
  f <- if (cn == "LV") update(f_m3, . ~ . - cntry) else update(f_m3, . ~ . - cntry - lv_r10)
  lm(f, data = dF[dF$cntry == cn, ], weights = w)
})
key_cn <- c("stfeco", "hincfel", "health", "activity_grpUnemployed")
cn_tab <- sapply(fits_cn, function(m) unname(coef(m)[key_cn]))
rownames(cn_tab) <- key_cn
print(cn_tab, digits = 3)


# 5. model checks: residuals, influence, multicollinearity, linearity
m_all <- res_all$lm

# residual plots
dot <- rgb(0, 0, 0, 0.25)
diag_plots <- function(fit) {
  fv  <- fitted(fit)
  res <- residuals(fit)
  rs  <- rstandard(fit)
  par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3, 1))
  
  plot(fv, res, pch = 16, cex = 0.4, col = dot,
       xlab = "Fitted", ylab = "Residual", main = "Residuals vs fitted")
  abline(h = 0, col = "red", lty = 2)
  lines(lowess(fv, res), col = "blue", lwd = 2)
  
  qqnorm(rs, pch = 16, cex = 0.4, col = dot, main = "Normal QQ plot")
  qqline(rs, col = "red", lty = 2)
  
  plot(fv, sqrt(abs(rs)), pch = 16, cex = 0.4, col = dot,
       xlab = "Fitted", ylab = "sqrt(|standardized residual|)",
       main = "Scale-location (spread of residuals)")
  lines(lowess(fv, sqrt(abs(rs))), col = "blue", lwd = 2)
  
  plot(hatvalues(fit), rs, pch = 16, cex = 0.4, col = dot,
       xlab = "Leverage", ylab = "Standardized residual",
       main = "Residuals vs leverage")
  abline(h = 0, col = "red", lty = 2)
  par(mfrow = c(1, 1))
}
png(file.path(fig_dir, "ols_residuals.png"), width = 10, height = 8,
    units = "in", res = 300)
diag_plots(m_all)
invisible(dev.off())

# influential observations
cd   <- cooks.distance(m_all)
infl <- c(share_abs_std_resid_gt2 = mean(abs(rstandard(m_all)) > 2),
          max_cooks = max(cd), n_cooks_gt_4_over_n = sum(cd > 4 / nrow(dF)))
round(infl, 4)

# multicollinearity (GVIF)
gv <- car::vif(m_all)
gvif <- data.frame(variable = rownames(gv), GVIF = gv[, "GVIF"], df = gv[, "Df"],
                   GVIF_adj = gv[, "GVIF^(1/(2*Df))"], row.names = NULL) %>%
  arrange(desc(GVIF_adj))
write.csv(gvif, file.path(tab_dir, "ols_check_gvif.csv"), row.names = FALSE)
print(head(gvif, 6), digits = 2)
gvif_msg <- if (max(gvif$GVIF_adj) < 2.2) {
  "below 2.2, so multicollinearity is not a problem"
} else {
  "above 2.2, so multicollinearity needs a closer look"
}

# linearity: each numeric variable as a linear term vs as a factor
num_lin <- c("hincfel", "health", "aesfdrk", "inprdsc", "trstprl",
             "ppltrst", "rlgdgr", "stfeco", "stfhlth")
lin <- do.call(rbind, lapply(num_lin, function(v) {
  f   <- update(f_m3, as.formula(paste(". ~ . -", v, "+ factor(", v, ")")))
  m_f <- lm(f, data = dF, weights = w)
  lev <- sort(unique(dF[[v]]))
  fac <- c(0, coef(m_f)[paste0("factor(", v, ")", lev[-1])])
  a   <- anova(m_all, m_f)
  data.frame(variable = v, level = lev, factor_effect = unname(fac),
             linear_effect = unname(coef(m_all)[v] * (lev - lev[1])),
             dAIC = AIC(m_all) - AIC(m_f), Fstat = a$F[2], df = a$Df[2],
             p = a$`Pr(>F)`[2])
}))
lin$gap <- lin$factor_effect - lin$linear_effect

lin_t <- lin %>% group_by(variable) %>%
  summarise(dAIC = first(dAIC), Fstat = first(Fstat), p = first(p),
            max_gap = max(abs(gap)), slope_total = abs(last(linear_effect))) %>%
  arrange(desc(dAIC))
print(lin_t, digits = 3)
nonlin <- lin_t$variable[lin_t$dAIC > 10]

# plot: factor vs linear effect for selected variables
shape_vars <- intersect(c("stfeco", "stfhlth", "trstprl"), num_lin)
png(file.path(fig_dir, "ols_linearity_shape.png"), width = 9, height = 3.5,
    units = "in", res = 300)
op <- par(mfrow = c(1, length(shape_vars)), mar = c(4, 4, 2, 1))
for (v in shape_vars) {
  x <- filter(lin, variable == v)
  plot(x$level, x$factor_effect, type = "b", pch = 16, main = v,
       xlab = "Value", ylab = "Effect vs lowest (points)",
       ylim = range(c(x$factor_effect, x$linear_effect)))
  lines(x$level, x$linear_effect, lty = 2)
}
par(op)
invisible(dev.off())

# do the other coefficients change if the non-linear variables become factors
if (length(nonlin) > 0) {
  f_fac <- update(f_m3, as.formula(paste(". ~ . -", paste(nonlin, collapse = " - "),
                                         "+", paste0("factor(", nonlin, ")",
                                                     collapse = " + "))))
  m_fac <- lm(f_fac, data = dF, weights = w)
  keep  <- setdiff(names(coef(m_all)), c("(Intercept)", nonlin))
  lin_other <- data.frame(term = keep, coef_M3 = unname(coef(m_all)[keep]),
                          coef_factors = unname(coef(m_fac)[keep])) %>%
    mutate(change = coef_factors - coef_M3,
           change_pct = 100 * (coef_factors / coef_M3 - 1))
} else {
  lin_other <- data.frame(term = character(), coef_M3 = numeric(),
                          coef_factors = numeric(), change = numeric(),
                          change_pct = numeric())
}
safe_max <- function(x) if (length(x) > 0) max(x) else NA_real_
key_terms <- intersect(c("hincfel", "health", "stfeco", "partner", "female",
                         "activity_grpUnemployed", "cntryLV"), res_all$tab$term)
print(lin_other %>% filter(term %in% key_terms), digits = 3)

write.csv(lin,       file.path(tab_dir, "ols_check_linearity.csv"),       row.names = FALSE)
write.csv(lin_other, file.path(tab_dir, "ols_check_linearity_other.csv"), row.names = FALSE)


# 6. robustness: refit on other samples and compare with the final model
# compare coefficients of an alternative fit (alt) with the final model (ref)
compare <- function(ref, alt, check) {
  cmp <- inner_join(filter(ref, term != "(Intercept)"),
                    filter(alt, term != "(Intercept)"),
                    by = "term", suffix = c("_ref", "_alt")) %>%
    mutate(diff       = coef_alt - coef_ref,
           change_pct = 100 * (coef_alt / coef_ref - 1),
           diff_in_se = diff / se_ref,
           se_ratio   = se_alt / se_ref,
           alt_in_ref_ci = coef_alt >= coef_ref - 1.96 * se_ref &
             coef_alt <= coef_ref + 1.96 * se_ref,
           sign_change = sign(coef_ref) != sign(coef_alt),
           sig_change  = (p_ref < 0.05) != (p_alt < 0.05),
           check = check)
  stopifnot(nrow(cmp) == sum(alt$term != "(Intercept)"))
  cmp %>% select(check, term, coef_ref, coef_alt, diff, change_pct, diff_in_se,
                 se_ref, se_alt, se_ratio, p_ref, p_alt, alt_in_ref_ci,
                 sign_change, sig_change)
}

# complete cases (no imputed rows) and without Latvia R10
d_cc <- dF %>% filter(!imputed) %>% mutate(w = anweight / mean(anweight))
stopifnot(nrow(d_cc) == sum(!train$imputed) + sum(!test$imputed))
d_nolv <- dF %>% filter(lv_r10 == 0) %>% mutate(w = anweight / mean(anweight))
stopifnot(nrow(d_nolv) == nrow(dF) - sum(dF$lv_r10))

res_cc   <- fit_ols(d_cc)
res_nolv <- fit_ols(d_nolv, update(f_m3, . ~ . - lv_r10))

rob <- rbind(compare(res_all$tab, res_train$tab, "train_only"),
             compare(res_all$tab, res_cc$tab,    "complete_cases"),
             compare(res_all$tab, res_nolv$tab,  "without_lv_r10"))
write.csv(rob, file.path(tab_dir, "ols_check_robustness.csv"), row.names = FALSE)

rob_labels <- c(train_only = "1. Train set only", complete_cases = "2. Complete cases",
                without_lv_r10 = "3. Without Latvia R10")
rob_sum <- rob %>% group_by(check) %>%
  summarise(inside = paste(sum(alt_in_ref_ci), "of", n()),
            median_diff = median(abs(diff)),
            key_max_diff = max(abs(diff[term %in% key_terms])),
            median_se_ratio = median(se_ratio),
            sig_changes = sum(sig_change), sign_changes = sum(sign_change)) %>%
  arrange(match(check, names(rob_labels))) %>%
  mutate(check = rob_labels[check])
print(rob_sum, digits = 3)

# coefficients that changed sign or significance
sig_tab <- rob %>% filter(sig_change | sign_change) %>%
  select(check, term, coef_ref, coef_alt, p_ref, p_alt)
print(sig_tab, digits = 4)

# key coefficients in all four fits
tm <- function(res) res$tab$coef[match(key_terms, res$tab$term)]
key_wide <- data.frame(term = key_terms, Final = tm(res_all), Train_only = tm(res_train),
                       Complete_cases = tm(res_cc), Without_LV_R10 = tm(res_nolv))
print(key_wide, digits = 3)

rob_msg <- if (all(rob$alt_in_ref_ci)) {
  "Every refitted estimate lies inside the 95% confidence interval of the final model"
} else {
  paste0(sum(!rob$alt_in_ref_ci), " of ", nrow(rob),
         " refitted estimates lie outside the 95% confidence interval of the final model")
}
rob_msg

# summary of all checks
summ <- data.frame(
  Check = c("Residuals", "Multicollinearity", "Linearity", "Country x variable, age",
            "Robustness (3 refits)"),
  Result = c(
    paste0("Stripes and funnel from the bounded whole-number outcome; max Cook's distance ",
           fmt(infl["max_cooks"], 3)),
    paste0("Highest GVIF^(1/(2 df)) ", fmt(max(gvif$GVIF_adj), 2), " (", gvif$variable[1], ")"),
    paste0("Category version fits better for ",
           if (length(nonlin) > 0) paste(nonlin, collapse = ", ") else "none"),
    int_msg,
    paste0(sum(rob$alt_in_ref_ci), " of ", nrow(rob),
           " refitted estimates inside the final 95% CI")))
print(summ)