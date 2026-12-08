# 02_build_panel.R
# Aggregate 311 rodent requests to a balanced community-area x month panel
# (77 areas x 58 complete months, Jan 2022 - Oct 2026) and attach SVM.
#
# Inputs : data-raw/chicago_rodents_2022_2026.rds, data/ca_svm.rds
# Output : data/panel.rds

suppressPackageStartupMessages({
  library(tidyverse)
  library(lubridate)
  library(here)
})

raw    <- readRDS(here("data-raw", "chicago_rodents_2022_2026.rds"))
ca_svm <- readRDS(here("data", "ca_svm.rds"))

END_DATE <- as.POSIXct("2026-11-01", tz = "UTC")   # drop partial Nov 2026

req <- raw %>%
  filter(CREATED_DATE_PARSED < END_DATE, !is.na(COMMUNITY_AREA)) %>%
  mutate(
    COMMUNITY_AREA = as.integer(COMMUNITY_AREA),
    month_start    = floor_date(as.Date(CREATED_DATE_PARSED), "month"),
    alderman       = ORIGIN %in% "Alderman's Office"
  )

all_months <- seq(as.Date("2022-01-01"), as.Date("2026-10-01"), by = "month")

panel <- req %>%
  group_by(COMMUNITY_AREA, month_start) %>%
  summarise(
    y         = n(),                 # all requests
    y_no_ald  = sum(!alderman),      # sensitivity: excluding Alderman's Office
    y_ald     = sum(alderman),
    .groups   = "drop"
  ) %>%
  complete(COMMUNITY_AREA = 1:77, month_start = all_months,
           fill = list(y = 0L, y_no_ald = 0L, y_ald = 0L)) %>%
  left_join(ca_svm, by = "COMMUNITY_AREA") %>%
  mutate(
    month_index = interval(as.Date("2022-01-01"), month_start) %/% months(1) + 1,
    # Time in YEARS, centered at the panel midpoint, so beta_time = annual
    # log-rate change and the intercept refers to the middle of the series
    time        = (month_index - mean(range(month_index))) / 12,
    year        = year(month_start),
    cal_month   = factor(month(month_start, label = TRUE), ordered = FALSE),
    log_pop     = log(pop15),
    LP          = as.integer(COMMUNITY_AREA == 7),
    area        = factor(COMMUNITY_AREA)
  ) %>%
  arrange(COMMUNITY_AREA, month_start)

stopifnot(nrow(panel) == 77 * length(all_months), !any(is.na(panel$svm)))

cat("Panel:", nrow(panel), "area-months;",
    n_distinct(panel$COMMUNITY_AREA), "areas;",
    n_distinct(panel$month_start), "months\n")
cat("Total requests in panel:", sum(panel$y), "\n")
cat("Zero cells:", sum(panel$y == 0), "\n")
cat("Mean / variance of monthly counts:",
    round(mean(panel$y), 1), "/", round(var(panel$y), 1), "\n")

saveRDS(panel, here("data", "panel.rds"))
