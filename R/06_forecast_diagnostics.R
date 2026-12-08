# 06_forecast_diagnostics.R
# (1) Residual autocorrelation within community areas for the main model.
# (2) Out-of-sample forecasting: train Jan 2022 - Dec 2025, test Jan - Oct 2026.
#     Directly addresses the primary goal ("better predict" requests by area).
#
# Inputs : data/panel.rds, output/models/M5.rds
# Outputs: output/tables/forecast_*.csv, output/tables/resid_acf.csv,
#          output/figures/forecast_*.png

suppressPackageStartupMessages({
  library(tidyverse)
  library(glmmTMB)
  library(patchwork)
  library(here)
})

panel <- readRDS(here("data", "panel.rds"))
M5    <- readRDS(here("output", "models", "M5.rds"))
tdir  <- here("output", "tables"); fig <- function(n) here("output", "figures", n)

# ---- (1) Residual autocorrelation ------------------------------------------
acf_tab <- panel %>%
  mutate(r = residuals(M5, type = "pearson")) %>%
  group_by(area) %>%
  summarise(lag1 = cor(r[-1], r[-n()]), lag12 = cor(r[-(1:12)], r[1:(n() - 12)]),
            .groups = "drop")
acf_sum <- acf_tab %>% summarise(across(c(lag1, lag12),
                                        list(mean = mean, median = median)))
cat("Within-area residual autocorrelation (M5 Pearson residuals):\n"); print(acf_sum)
write_csv(acf_sum, file.path(tdir, "resid_acf.csv"))

# ---- (2) Out-of-sample forecasting ------------------------------------------
train <- panel %>% filter(month_start <  as.Date("2026-01-01"))
test  <- panel %>% filter(month_start >= as.Date("2026-01-01"))

specs <- list(
  M0_Poisson_GLM = list(f = y ~ time + cal_month + offset(log_pop), fam = poisson),
  M1_NB_GLM      = list(f = y ~ time + cal_month + offset(log_pop), fam = nbinom2),
  M2_NB_RI       = list(f = y ~ time + cal_month + offset(log_pop) + (1 | area), fam = nbinom2),
  M3_NB_RI_SVM   = list(f = y ~ time + cal_month + svm_z + offset(log_pop) + (1 | area), fam = nbinom2),
  M4_NB_RS_SVM   = list(f = y ~ time + cal_month + svm_z + offset(log_pop) + (1 + time | area), fam = nbinom2),
  M5_NB_RS_SVMxT = list(f = y ~ time * svm_z + cal_month + offset(log_pop) + (1 + time | area), fam = nbinom2)
)

preds <- imap_dfr(specs, function(s, nm) {
  m <- glmmTMB(s$f, family = s$fam, data = train)
  test %>% transmute(model = nm, area, CA_NAME, month_start, y,
                     yhat = predict(m, newdata = test, type = "response",
                                    allow.new.levels = FALSE))
})

metrics <- preds %>%
  group_by(model) %>%
  summarise(MAE  = mean(abs(y - yhat)),
            RMSE = sqrt(mean((y - yhat)^2)),
            # mean absolute percentage error on area totals over the test window
            area_total_MAPE = {
              tt <- tibble(area, y, yhat) %>% group_by(area) %>%
                summarise(y = sum(y), yhat = sum(yhat))
              100 * mean(abs(tt$y - tt$yhat) / tt$y)
            },
            citywide_total_err_pct = 100 * (sum(yhat) - sum(y)) / sum(y),
            .groups = "drop")
print(metrics)
write_csv(metrics, file.path(tdir, "forecast_metrics.csv"))
write_csv(preds, file.path(tdir, "forecast_predictions.csv"))

# ---- Plots -------------------------------------------------------------------
show <- c("M1_NB_GLM", "M5_NB_RS_SVMxT")
hist_city <- panel %>% group_by(month_start) %>% summarise(y = sum(y))
pc <- preds %>% filter(model %in% show) %>%
  group_by(model, month_start) %>% summarise(yhat = sum(yhat), .groups = "drop")
p1 <- ggplot() +
  geom_line(data = hist_city, aes(month_start, y), color = "gray30") +
  geom_line(data = pc, aes(month_start, yhat, color = model), linewidth = 1) +
  geom_vline(xintercept = as.Date("2026-01-01"), linetype = "dashed") +
  labs(title = "Citywide: observed vs. forecast (test = Jan-Oct 2026)",
       x = NULL, y = "Requests / month", color = NULL) +
  theme_minimal() + theme(legend.position = "bottom")

hist_lp <- panel %>% filter(area == "7")
pl <- preds %>% filter(model %in% show, area == "7")
p2 <- ggplot() +
  geom_line(data = hist_lp, aes(month_start, y), color = "gray30") +
  geom_line(data = pl, aes(month_start, yhat, color = model), linewidth = 1) +
  geom_vline(xintercept = as.Date("2026-01-01"), linetype = "dashed") +
  labs(title = "Lincoln Park: observed vs. forecast", x = NULL,
       y = "Requests / month", color = NULL) +
  theme_minimal() + theme(legend.position = "bottom")
ggsave(fig("forecast_city_and_lp.png"), p1 / p2, width = 8, height = 8, dpi = 300, bg = "white")
