# 04_models.R
# Nested sequence of count models for monthly rodent requests by community area.
#
#   M0  Poisson GLM             time + month                       + offset
#   M1  NB GLM                  time + month                       + offset
#   M2  NB GLMM                 + random intercept (area)
#   M3  NB GLMM                 + SVM (area-level, standardized)
#   M4  NB GLMM                 + random slope for time (correlated)
#   M5  NB GLMM                 + SVM x time (cross-level interaction)
#   M6  NB GLMM                 + LP + LP x time   (slide 5 model + SVM)
#
# All models use offset(log(pop15)), so coefficients are on the per-capita
# rate scale. Time is in years, centered at the panel midpoint.
#
# Model comparison follows the presentation feedback: BIC for everything, and
# for tests of variance components a chi-bar-square (mixture) LRT, because the
# null value sigma^2 = 0 is on the boundary of the parameter space.
#
# Inputs : data/panel.rds
# Outputs: output/models/*.rds, output/tables/model_*.csv

suppressPackageStartupMessages({
  library(tidyverse)
  library(glmmTMB)
  library(here)
})

panel <- readRDS(here("data", "panel.rds"))
mdir  <- here("output", "models")
tdir  <- here("output", "tables")

fit_or_load <- function(name, expr) {
  f <- file.path(mdir, paste0(name, ".rds"))
  if (file.exists(f)) return(readRDS(f))
  t0 <- Sys.time(); m <- eval.parent(substitute(expr))
  cat(sprintf("  fitted %s in %.1fs\n", name, as.numeric(Sys.time() - t0, units = "secs")))
  saveRDS(m, f); m
}

# ---- Fit -------------------------------------------------------------------
M0 <- fit_or_load("M0", glm(y ~ time + cal_month + offset(log_pop),
                            family = poisson, data = panel))
M1 <- fit_or_load("M1", glmmTMB(y ~ time + cal_month + offset(log_pop),
                                family = nbinom2, data = panel))
M2 <- fit_or_load("M2", glmmTMB(y ~ time + cal_month + offset(log_pop) + (1 | area),
                                family = nbinom2, data = panel))
M3 <- fit_or_load("M3", glmmTMB(y ~ time + cal_month + svm_z + offset(log_pop) + (1 | area),
                                family = nbinom2, data = panel))
M4 <- fit_or_load("M4", glmmTMB(y ~ time + cal_month + svm_z + offset(log_pop) + (1 + time | area),
                                family = nbinom2, data = panel))
M5 <- fit_or_load("M5", glmmTMB(y ~ time * svm_z + cal_month + offset(log_pop) + (1 + time | area),
                                family = nbinom2, data = panel))
M6 <- fit_or_load("M6", glmmTMB(y ~ time * svm_z + LP * time + cal_month + offset(log_pop) +
                                  (1 + time | area),
                                family = nbinom2, data = panel))

mods <- list(M0 = M0, M1 = M1, M2 = M2, M3 = M3, M4 = M4, M5 = M5, M6 = M6)

# ---- Overdispersion check for the Poisson baseline --------------------------
disp <- sum(residuals(M0, type = "pearson")^2) / df.residual(M0)
cat(sprintf("\nPoisson GLM Pearson dispersion = %.1f (1 = no overdispersion)\n", disp))

# ---- Fit statistics --------------------------------------------------------
fit_tab <- imap_dfr(mods, ~ tibble(
  model  = .y,
  df     = attr(logLik(.x), "df"),
  logLik = as.numeric(logLik(.x)),
  AIC    = AIC(.x),
  BIC    = BIC(.x)
)) %>% mutate(dBIC = BIC - min(BIC))
print(fit_tab, n = Inf)
write_csv(fit_tab, file.path(tdir, "model_fit_stats.csv"))

# ---- Likelihood-ratio tests -------------------------------------------------
# Mixture weights for a boundary test of k random-effect variances:
#   adding 1 variance (random intercept):         0.5*chi2(0) + 0.5*chi2(1)
#   adding slope variance + covariance (q=1->2):  0.5*chi2(1) + 0.5*chi2(2)
#                                       (Self & Liang 1987; Stram & Lee 1994)
lrt <- function(small, big, name, type = c("fixed", "mix01", "mix12")) {
  type <- match.arg(type)
  stat <- 2 * (as.numeric(logLik(big)) - as.numeric(logLik(small)))
  ddf  <- attr(logLik(big), "df") - attr(logLik(small), "df")
  p_naive <- pchisq(stat, ddf, lower.tail = FALSE)
  p <- switch(type,
    fixed = p_naive,
    mix01 = 0.5 * pchisq(stat, 1, lower.tail = FALSE),
    mix12 = 0.5 * pchisq(stat, 1, lower.tail = FALSE) +
            0.5 * pchisq(stat, 2, lower.tail = FALSE))
  tibble(comparison = name, LR = stat, df_diff = ddf, reference = type,
         p_naive_chisq = p_naive, p_value = p)
}

lrt_tab <- bind_rows(
  lrt(M1, M2, "M1 -> M2: random intercept",        "mix01"),
  lrt(M2, M3, "M2 -> M3: + SVM",                   "fixed"),
  lrt(M3, M4, "M3 -> M4: + random slope (time)",   "mix12"),
  lrt(M4, M5, "M4 -> M5: + SVM x time",            "fixed"),
  lrt(M5, M6, "M5 -> M6: + LP, LP x time",         "fixed")
)
print(lrt_tab)
write_csv(lrt_tab, file.path(tdir, "model_lrt.csv"))
# (Poisson vs NB is also a boundary test: 1/theta = 0. With dispersion this
#  large the comparison is not close; report BIC.)

# ---- Variance components and variance explained by SVM ----------------------
vc <- function(m) {
  v <- VarCorr(m)$cond$area
  tibble(sd_int = attr(v, "stddev")[1],
         sd_slope = if (ncol(v) > 1) attr(v, "stddev")[2] else NA_real_,
         corr = if (ncol(v) > 1) attr(v, "correlation")[1, 2] else NA_real_,
         nb_theta = sigma(m))
}
vc_tab <- imap_dfr(mods[c("M2", "M3", "M4", "M5", "M6")], ~ vc(.x) %>% mutate(model = .y, .before = 1))
print(vc_tab)
write_csv(vc_tab, file.path(tdir, "model_variance_components.csv"))

pve_svm <- 1 - vc_tab$sd_int[vc_tab$model == "M3"]^2 / vc_tab$sd_int[vc_tab$model == "M2"]^2
pve_svm_slope <- 1 - vc_tab$sd_slope[vc_tab$model == "M5"]^2 / vc_tab$sd_slope[vc_tab$model == "M4"]^2
cat(sprintf("\nSVM explains %.1f%% of between-area intercept variance (M2 -> M3)\n", 100 * pve_svm))
cat(sprintf("SVM x time explains %.1f%% of random-slope variance (M4 -> M5)\n", 100 * pve_svm_slope))

# ---- Fixed effects (rate ratios) -------------------------------------------
fe <- function(m, name) {
  s <- summary(m)$coefficients$cond
  tibble(model = name, term = rownames(s), est = s[, 1], se = s[, 2],
         z = s[, 3], p = s[, 4],
         RR = exp(est), RR_lo = exp(est - 1.96 * se), RR_hi = exp(est + 1.96 * se))
}
fe_tab <- imap_dfr(mods[-1], fe)
write_csv(fe_tab, file.path(tdir, "model_fixed_effects.csv"))
cat("\nKey fixed effects (rate ratios):\n")
print(fe_tab %>% filter(!str_detect(term, "cal_month|Intercept")) %>%
        mutate(across(where(is.numeric), ~ round(.x, 4))), n = Inf)

# ---- Exploratory: SVM domains, one at a time --------------------------------
doms <- c("demographics_score_z", "economics_score_z", "education_score_z",
          "physical_infrastructure_score_z", "health_score_z")
dom_tab <- map_dfr(doms, function(d) {
  f <- as.formula(paste("y ~ time + cal_month +", d, "+ offset(log_pop) + (1 | area)"))
  m <- fit_or_load(paste0("dom_", d), glmmTMB(f, family = nbinom2, data = panel))
  s <- summary(m)$coefficients$cond[d, ]
  tibble(domain = d, est = s[1], se = s[2], p = s[4], RR = exp(s[1]),
         BIC = BIC(m),
         pve_intercept = 1 - VarCorr(m)$cond$area[1, 1] / VarCorr(M2)$cond$area[1, 1])
}) %>% mutate(p_bonferroni = pmin(1, p * length(doms)))
print(dom_tab)
write_csv(dom_tab, file.path(tdir, "model_svm_domains.csv"))
