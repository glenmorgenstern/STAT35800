# 03_maps.R
# Community-area maps (per-capita rates, SVM, change over time) and a
# Lincoln Park zoom-in, responding to the presentation feedback on map detail.
#
# Inputs : data/panel.rds, data/ca_shapes.rds, data-raw/chicago_rodents_2022_2026.rds
# Outputs: output/figures/*.png

suppressPackageStartupMessages({
  library(tidyverse)
  library(lubridate)
  library(sf)
  library(patchwork)
  library(here)
})
sf_use_s2(FALSE)

panel     <- readRDS(here("data", "panel.rds"))
ca_shapes <- readRDS(here("data", "ca_shapes.rds"))
fig <- function(name) here("output", "figures", name)

# ---- Area-level summaries -------------------------------------------------
ca_sum <- panel %>%
  group_by(COMMUNITY_AREA, CA_NAME, svm, pop15) %>%
  summarise(
    total       = sum(y),
    rate_per1k  = 1000 * total / first(pop15) / (n_distinct(month_start) / 12),  # per 1k per year
    jan_oct_22  = sum(y[year == 2022 & month(month_start) <= 10]),
    jan_oct_26  = sum(y[year == 2026 & month(month_start) <= 10]),
    .groups = "drop"
  ) %>%
  mutate(pct_change = 100 * (jan_oct_26 / jan_oct_22 - 1))
write_csv(ca_sum, here("output", "tables", "ca_summary.csv"))

map_df  <- ca_shapes %>% left_join(ca_sum, by = c("COMMUNITY_AREA", "CA_NAME"))
lp_poly <- map_df %>% filter(COMMUNITY_AREA == 7)

base_map <- function(fill_var, title, scale) {
  ggplot(map_df) +
    geom_sf(aes(fill = {{ fill_var }}), color = "white", linewidth = 0.15) +
    geom_sf(data = lp_poly, fill = NA, color = "black", linewidth = 0.8) +
    scale +
    labs(title = title) +
    theme_void(base_size = 10) +
    theme(legend.position = "right", plot.title = element_text(face = "bold"))
}

p_rate <- base_map(rate_per1k, "Requests per 1,000 residents (15+) per year",
                   scale_fill_viridis_c(option = "magma", direction = -1,
                                        trans = "log10", name = NULL))
p_svm  <- base_map(svm, "Social Vulnerability Metric (2019-23 ACS)",
                   scale_fill_distiller(palette = "RdBu", direction = -1,
                                        name = NULL))
ggsave(fig("map_rate_vs_svm.png"),
       p_rate + p_svm + plot_annotation(
         caption = "Lincoln Park outlined in black. Rates use Jan 2022 - Oct 2026."),
       width = 10, height = 6, dpi = 300, bg = "white")

p_chg <- base_map(pct_change, "% change in requests, Jan-Oct 2022 to Jan-Oct 2026",
                  scale_fill_gradient2(low = "#2166ac", mid = "white",
                                       high = "#b2182b", midpoint = 0,
                                       limits = c(-60, 60), oob = scales::squish,
                                       name = "% change"))
ggsave(fig("map_pct_change.png"), p_chg, width = 6, height = 7, dpi = 300, bg = "white")

# ---- SVM vs per-capita rate ------------------------------------------------
label_ids <- c(7, 24, 6, 25, 15, 64)
p_sc <- ggplot(ca_sum, aes(svm, rate_per1k)) +
  geom_smooth(method = "lm", formula = y ~ x, color = "gray40",
              fill = "gray85", linewidth = 0.6) +
  geom_point(aes(color = COMMUNITY_AREA == 7), size = 2) +
  geom_text(data = filter(ca_sum, COMMUNITY_AREA %in% label_ids),
            aes(label = CA_NAME), vjust = -0.8, size = 3) +
  scale_y_log10() +
  scale_color_manual(values = c(`FALSE` = "steelblue", `TRUE` = "darkgreen"),
                     guide = "none") +
  labs(x = "Social Vulnerability Metric (higher = more vulnerable)",
       y = "Requests per 1,000 residents per year (log scale)",
       title = "Per-capita rodent requests vs. social vulnerability",
       subtitle = sprintf("77 community areas; Spearman rho = %.2f",
                          cor(ca_sum$svm, ca_sum$rate_per1k, method = "spearman"))) +
  theme_minimal()
ggsave(fig("svm_vs_rate_scatter.png"), p_sc, width = 7, height = 5, dpi = 300, bg = "white")

# ---- Lincoln Park zoom-in ---------------------------------------------------
# Lincoln Park and its neighbors; request density early vs late in the series
nbr_ids <- c(7, 5, 6, 21, 22, 24, 8)   # LP, North Center, Lake View, Avondale,
                                       # Logan Square, West Town, Near North
zoom <- map_df %>% filter(COMMUNITY_AREA %in% nbr_ids)
bb   <- st_bbox(zoom)

pts <- readRDS(here("data-raw", "chicago_rodents_2022_2026.rds")) %>%
  filter(!is.na(LATITUDE),
         CREATED_DATE_PARSED < as.POSIXct("2026-11-01", tz = "UTC"),
         month(CREATED_DATE_PARSED) <= 10,
         year(CREATED_DATE_PARSED) %in% c(2022, 2026),
         between(LONGITUDE, bb["xmin"], bb["xmax"]),
         between(LATITUDE,  bb["ymin"], bb["ymax"])) %>%
  mutate(period = paste0("Jan-Oct ", year(CREATED_DATE_PARSED)))

p_zoom <- ggplot() +
  geom_hex(data = pts, aes(LONGITUDE, LATITUDE), bins = 45) +
  geom_sf(data = zoom, fill = NA, color = "gray30", linewidth = 0.3) +
  geom_sf(data = lp_poly, fill = NA, color = "black", linewidth = 1) +
  geom_sf_text(data = zoom, aes(label = CA_NAME), size = 2.6,
               fontface = "bold", color = "gray10") +
  facet_wrap(~ period) +
  scale_fill_viridis_c(option = "inferno", direction = -1, trans = "sqrt",
                       name = "Requests") +
  coord_sf(xlim = bb[c("xmin", "xmax")], ylim = bb[c("ymin", "ymax")]) +
  labs(title = "Rodent requests in and around Lincoln Park",
       subtitle = "Hexagonal bins; Lincoln Park outlined in black",
       x = NULL, y = NULL) +
  theme_minimal(base_size = 10) +
  theme(axis.text = element_blank(), panel.grid = element_blank())
ggsave(fig("lincoln_park_zoom.png"), p_zoom, width = 10, height = 6, dpi = 300, bg = "white")

cat("Spearman(SVM, per-capita rate) =",
    round(cor(ca_sum$svm, ca_sum$rate_per1k, method = "spearman"), 3), "\n")
cat("Lincoln Park:", with(filter(ca_sum, COMMUNITY_AREA == 7),
    sprintf("rate %.1f per 1k/yr (rank %d of 77), change %+.1f%%",
            rate_per1k, rank(-ca_sum$rate_per1k)[ca_sum$COMMUNITY_AREA == 7],
            pct_change)), "\n")
cat("Areas with increases 2022->2026:", sum(ca_sum$pct_change > 0), "of 77\n")
