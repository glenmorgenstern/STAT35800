# 07_ar1_sensitivity.R
# M5 residuals show lag-1 autocorrelation of about 0.2 within areas. Refit M5
# with an AR(1) latent process within each area to check that the fixed-effect
# conclusions (time, SVM, SVM x time) and their SEs are robust to it.
# (Fitting takes a few minutes; the result is cached.)
#
# Inputs : data/panel.rds, output/models/M5.rds
# Output : output/models/M5_ar1.rds, M4_ar1.rds, output/tables/ar1_*.csv

suppressPackageStartupMessages({
  library(tidyverse)
  library(glmmTMB)
  library(here)
})

panel <- readRDS(here("data", "panel.rds")) %>%
  mutate(month_f = factor(month_index))
M5 <- readRDS(here("output", "models", "M5.rds"))
f  <- here("output", "models", "M5_ar1.rds")

if (!file.exists(f)) {
  t0 <- Sys.time()
  M5_ar1 <- glmmTMB(
    y ~ time * svm_z + cal_month + offset(log_pop) +
      (1 + time | area) + ar1(month_f + 0 | area),
    family = nbinom2, data = panel,
    start = list(beta = fixef(M5)$cond)
  )
  cat(sprintf("fitted in %.0fs\n", as.numeric(Sys.time() - t0, units = "secs")))
  saveRDS(M5_ar1, f)
} else M5_ar1 <- readRDS(f)

ar <- VarCorr(M5_ar1)$cond[[2]]
cat(sprintf("AR(1) rho = %.3f, AR(1) SD = %.3f\n",
            attr(ar, "correlation")[1, 2], attr(ar, "stddev")[1]))

cmp <- map_dfr(list(M5 = M5, M5_ar1 = M5_ar1), function(m) {
  s <- summary(m)$coefficients$cond
  tibble(term = rownames(s), est = s[, 1], se = s[, 2], p = s[, 4])
}, .id = "model") %>%
  filter(term %in% c("time", "svm_z", "time:svm_z")) %>%
  pivot_wider(names_from = model, values_from = c(est, se, p))
print(cmp)
cat(sprintf("BIC: M5 = %.1f, M5_ar1 = %.1f\n", BIC(M5), BIC(M5_ar1)))
write_csv(cmp %>% mutate(BIC_M5 = BIC(M5), BIC_M5_ar1 = BIC(M5_ar1)),
          here("output", "tables", "ar1_comparison.csv"))

# Does SVM x time still earn its place once AR(1) is in the model? (BIC)
f4 <- here("output", "models", "M4_ar1.rds")
if (!file.exists(f4)) {
  M4_ar1 <- glmmTMB(y ~ time + svm_z + cal_month + offset(log_pop) +
                      (1 + time | area) + ar1(month_f + 0 | area),
                    family = nbinom2, data = panel)
  saveRDS(M4_ar1, f4)
} else M4_ar1 <- readRDS(f4)
ar_bic <- tibble(model = c("M4_ar1", "M5_ar1"),
                 logLik = c(logLik(M4_ar1), logLik(M5_ar1)),
                 BIC = c(BIC(M4_ar1), BIC(M5_ar1)))
print(ar_bic)
cat(sprintf("LRT M4_ar1 -> M5_ar1 (SVM x time): LR = %.2f, p = %.4f\n",
            2 * diff(ar_bic$logLik), pchisq(2 * diff(ar_bic$logLik), 1, lower.tail = FALSE)))
write_csv(ar_bic, here("output", "tables", "ar1_bic.csv"))
