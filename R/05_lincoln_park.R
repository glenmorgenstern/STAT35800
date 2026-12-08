# 05_lincoln_park.R
# Is Lincoln Park (area 7) on an unusual trajectory?
#
# Lincoln Park is ONE unit, so an LP x time coefficient on its own cannot tell
# us whether LP is unusual or just one draw from the ordinary spread of area
# trends. We therefore compare LP to the other 76 areas in three ways:
#
#  (A) Partial pooling: LP's predicted random slope (BLUP) from M5, ranked
#      among all 77 areas (caterpillar plot).
#  (B) Placebo / permutation-style ranking: an unpooled NB model with an
#      area-specific intercept and trend for every area. LP's trend is ranked
#      among all 77; the "p-value" is LP's rank / 77. This is equivalent to
#      re-running the LP x time model with each area in turn as "treated".
#  (C) Interrupted time series: area-specific level shift after a break date
#      (on top of area-specific trends), again ranked across all 77.
#      Break dates: Jan 2023 (operation reportedly began ~2023) and Apr 2026
#      (operation widely reported spring-summer 2026).
#  (D) Sensitivity: (B) repeated excluding Alderman's Office requests.
#
# Inputs : data/panel.rds, output/models/M5.rds
# Outputs: output/figures/lp_*.png, output/tables/lp_*.csv

suppressPackageStartupMessages({
  library(tidyverse)
  library(glmmTMB)
  library(here)
})

panel <- readRDS(here("data", "panel.rds"))
M5    <- readRDS(here("output", "models", "M5.rds"))
mdir  <- here("output", "models"); tdir <- here("output", "tables")
fig   <- function(n) here("output", "figures", n)
names_lu <- panel %>% distinct(area, CA_NAME)

fit_or_load <- function(name, expr) {
  f <- file.path(mdir, paste0(name, ".rds"))
  if (file.exists(f)) return(readRDS(f))
  t0 <- Sys.time(); m <- eval.parent(substitute(expr))
  cat(sprintf("  fitted %s in %.1fs\n", name, as.numeric(Sys.time() - t0, units = "secs")))
  saveRDS(m, f); m
}

rank_lp <- function(df, value_col) {
  df %>%
    mutate(rank_desc = rank(-.data[[value_col]], ties.method = "min")) %>%
    filter(area == "7") %>%
    transmute(value = .data[[value_col]], rank_of_77 = rank_desc,
              one_sided_rank_p = rank_desc / 77)
}

# ---- (A) Partial pooling: BLUP slopes from M5 -------------------------------
re  <- ranef(M5, condVar = TRUE)$cond$area
pv  <- attr(re, "condVar")            # 2 x 2 x 77 array
fe5 <- fixef(M5)$cond
blup <- tibble(
  area     = factor(rownames(re), levels = levels(panel$area)),
  u_slope  = re[, "time"],
  se_slope = sqrt(pv[2, 2, ])
) %>%
  left_join(panel %>% distinct(area, CA_NAME, svm_z), by = "area") %>%
  mutate(
    # area-specific annual trend implied by the model (log scale)
    area_trend = fe5["time"] + fe5["time:svm_z"] * svm_z + u_slope,
    pct_per_year = 100 * (exp(area_trend) - 1)
  )
write_csv(blup, file.path(tdir, "lp_blup_slopes.csv"))
lpA  <- rank_lp(blup, "u_slope")       # deviation beyond what SVM predicts
lpA2 <- rank_lp(blup, "area_trend")    # total implied trend (comparable to B)
cat("\n(A) LP random-slope BLUP (deviation after SVM x time):\n"); print(lpA)
cat("    LP total implied trend rank:\n"); print(lpA2)
cat(sprintf("    LP implied trend: %+.1f%% per year (city-average area: %+.1f%%)\n",
            blup$pct_per_year[blup$area == "7"], 100 * (exp(fe5["time"]) - 1)))

p_cat <- blup %>%
  mutate(CA_NAME = fct_reorder(CA_NAME, u_slope), is_lp = area == "7") %>%
  ggplot(aes(u_slope, CA_NAME, color = is_lp)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
  geom_pointrange(aes(xmin = u_slope - 1.96 * se_slope,
                      xmax = u_slope + 1.96 * se_slope), size = 0.2) +
  scale_color_manual(values = c(`FALSE` = "gray45", `TRUE` = "darkgreen"), guide = "none") +
  labs(x = "Predicted random slope for time (log rate per year, deviation from mean)",
       y = NULL, title = "Community-area trend deviations (M5 BLUPs, 95% intervals)",
       subtitle = "Lincoln Park in green") +
  theme_minimal(base_size = 8)
ggsave(fig("lp_caterpillar_slopes.png"), p_cat, width = 7, height = 10, dpi = 300, bg = "white")

# ---- (B) Unpooled area-specific trends (placebo ranking) --------------------
fit_unpooled <- function(resp, name) {
  f <- as.formula(paste(resp, "~ 0 + area + area:time + cal_month + offset(log_pop)"))
  # Fixed-effects NB GLM (MASS::glm.nb, IRLS) -- more stable than glmmTMB
  # for a model with ~170 fixed coefficients and no random effects
  fit_or_load(name, MASS::glm.nb(f, data = panel, control = glm.control(maxit = 100)))
}
extract_terms <- function(m, pattern, label) {
  s <- if (inherits(m, "glmmTMB")) summary(m)$coefficients$cond else summary(m)$coefficients
  s <- s[str_detect(rownames(s), pattern), , drop = FALSE]
  tibble(area = factor(str_extract(rownames(s), "(?<=area)\\d+"),
                       levels = levels(panel$area)),
         est = s[, 1], se = s[, 2]) %>%
    mutate(term = label, pct = 100 * (exp(est) - 1)) %>%
    left_join(names_lu, by = "area")
}

U  <- fit_unpooled("y", "U_trend_all")
trB <- extract_terms(U, "^area\\d+:time$", "trend")
lpB <- rank_lp(trB, "est")
cat("\n(B) Unpooled area-specific trends:\n"); print(lpB)
cat(sprintf("    LP trend %+.1f%%/yr; median area %+.1f%%/yr; %d of 77 areas have positive trends\n",
            trB$pct[trB$area == "7"], median(trB$pct), sum(trB$est > 0)))
write_csv(trB, file.path(tdir, "lp_unpooled_trends.csv"))

p_hist <- ggplot(trB, aes(pct)) +
  geom_histogram(bins = 25, fill = "steelblue", color = "white") +
  geom_vline(xintercept = trB$pct[trB$area == "7"], color = "darkgreen", linewidth = 1) +
  annotate("text", x = trB$pct[trB$area == "7"], y = Inf, vjust = 1.5, hjust = -0.05,
           label = sprintf("Lincoln Park\nrank %d of 77", lpB$rank_of_77), color = "darkgreen") +
  labs(x = "Area-specific trend (% change in request rate per year)", y = "Community areas",
       title = "Lincoln Park's trend against the placebo distribution of all 77 areas",
       subtitle = "Unpooled NB model with area-specific intercepts and trends + month effects") +
  theme_minimal()
ggsave(fig("lp_placebo_trends.png"), p_hist, width = 7, height = 4.5, dpi = 300, bg = "white")

# ---- (C) Interrupted time series: level shift after a break -----------------
its <- function(break_date, tag) {
  d <- panel %>% mutate(post = as.integer(month_start >= as.Date(break_date)))
  m <- fit_or_load(paste0("ITS_", tag),
         MASS::glm.nb(y ~ 0 + area + area:time + area:post + cal_month + offset(log_pop),
                      data = d, control = glm.control(maxit = 100)))
  sh <- extract_terms(m, "^area\\d+:post$", paste0("shift_", tag))
  list(tab = sh, lp = rank_lp(sh, "est") %>% mutate(break_date = break_date, .before = 1))
}
its23 <- its("2023-01-01", "2023")
its26 <- its("2026-04-01", "2026")
lpC <- bind_rows(its23$lp, its26$lp)
cat("\n(C) Interrupted time series, LP level shift (log scale) and rank:\n"); print(lpC)
for (x in list(its23, its26))
  cat(sprintf("    %s: LP shift %+.1f%% (SE %.3f); %d of 77 areas shifted up\n",
              x$tab$term[1], x$tab$pct[x$tab$area == "7"], x$tab$se[x$tab$area == "7"],
              sum(x$tab$est > 0)))
write_csv(bind_rows(its23$tab, its26$tab), file.path(tdir, "lp_its_shifts.csv"))

# ---- (D) Sensitivity: exclude Alderman's Office requests --------------------
Una <- fit_unpooled("y_no_ald", "U_trend_noald")
trD <- extract_terms(Una, "^area\\d+:time$", "trend_no_alderman")
lpD <- rank_lp(trD, "est")
cat("\n(D) Unpooled trends excluding Alderman's Office requests:\n"); print(lpD)
cat(sprintf("    LP trend %+.1f%%/yr\n", trD$pct[trD$area == "7"]))

summary_tab <- bind_rows(
  lpA %>% mutate(analysis = "A1: BLUP slope deviation, net of SVM x time (M5)"),
  lpA2 %>% mutate(analysis = "A2: M5 total implied area trend"),
  lpB %>% mutate(analysis = "B: unpooled trend"),
  lpC %>% mutate(analysis = paste("C: ITS level shift from", break_date)) %>% select(-break_date),
  lpD %>% mutate(analysis = "D: unpooled trend, no Alderman requests")
) %>% relocate(analysis)
print(summary_tab)
write_csv(summary_tab, file.path(tdir, "lp_summary.csv"))

# Top 10 areas by unpooled trend, for context in the write-up
cat("\nTop 10 areas by unpooled trend:\n")
print(trB %>% arrange(desc(est)) %>% slice_head(n = 10) %>%
        select(CA_NAME, pct, se))
