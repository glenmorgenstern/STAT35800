# 01_svm_crosswalk.R
# Crosswalk the tract-level Social Vulnerability Metric (2019-2023 ACS) to
# Chicago's 77 community areas, and build community-area polygons for maps.
#
# Inputs : data-raw/us-svm-2-tract-filtered.csv
#          data-raw/Boundaries_-_Census_Tracts_-_2020_20261207.csv
# Outputs: data/ca_svm.rds      (one row per community area)
#          data/ca_shapes.rds   (sf polygons, one per community area)
#          output/tables/svm_crosswalk_qc.csv

suppressPackageStartupMessages({
  library(tidyverse)
  library(sf)
  library(here)
})
sf_use_s2(FALSE)

svm_raw <- read_csv(here("data-raw", "us-svm-2-tract-filtered.csv"),
                    show_col_types = FALSE)
tracts  <- read_csv(here("data-raw", "Boundaries_-_Census_Tracts_-_2020_20261207.csv"),
                    show_col_types = FALSE)

# The city's 2020 tract file assigns each tract to exactly one community area,
# EXCEPT 8 populated South Side tracts with a blank COMMAREA (they straddle
# community-area boundaries). We assign each one to the community area that
# holds the majority of the 311 rodent requests geocoded inside it; this uses
# the city's own point-level COMMUNITY_AREA coding.
stopifnot(!any(duplicated(tracts$TRACT_FULL)))

tract_sf <- tracts %>% st_as_sf(wkt = "the_geom", crs = 4326)
unassigned <- tract_sf %>% filter(is.na(COMMAREA))

if (nrow(unassigned) > 0) {
  req_pts <- readRDS(here("data-raw", "chicago_rodents_2022_2026.rds")) %>%
    filter(!is.na(LATITUDE), !is.na(COMMUNITY_AREA)) %>%
    st_as_sf(coords = c("LONGITUDE", "LATITUDE"), crs = 4326)
  hits <- st_join(req_pts, unassigned %>% select(TRACT_FULL), left = FALSE)
  fix <- hits %>%
    st_drop_geometry() %>%
    count(TRACT_FULL, COMMUNITY_AREA) %>%
    group_by(TRACT_FULL) %>%
    mutate(share = n / sum(n)) %>%
    slice_max(n, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    transmute(TRACT_FULL, COMMAREA_fix = COMMUNITY_AREA, majority_share = share,
              n_requests_in_tract = round(n / share))
  cat("Assigned previously unassigned tracts:\n"); print(fix)
  write_csv(fix, here("output", "tables", "unassigned_tract_fixes.csv"))
  name_lookup <- tracts %>% filter(!is.na(COMMAREA)) %>%
    distinct(COMMAREA, COMMUNITY_AREA)
  tracts <- tracts %>%
    left_join(fix %>% select(TRACT_FULL, COMMAREA_fix), by = "TRACT_FULL") %>%
    mutate(COMMAREA = coalesce(COMMAREA, COMMAREA_fix)) %>%
    select(-COMMAREA_fix, -COMMUNITY_AREA) %>%
    left_join(name_lookup, by = "COMMAREA")
}
stopifnot(!any(is.na(tracts$COMMAREA)))

tract_svm <- tracts %>%
  select(TRACT_FULL, COMMAREA, CA_NAME = COMMUNITY_AREA) %>%
  left_join(svm_raw, by = c("TRACT_FULL" = "area_code"))

# ---- QC -------------------------------------------------------------------
qc <- tibble(
  tracts_in_chicago_file   = nrow(tracts),
  tracts_matched_to_svm    = sum(!is.na(tract_svm$svm)),
  tracts_missing_svm       = sum(is.na(tract_svm$svm)),
  tracts_with_missing_items = sum(tract_svm$n_items_missing > 0, na.rm = TRUE),
  tracts_suppressed        = sum(tract_svm$score_suppressed, na.rm = TRUE)
)
print(qc)
write_csv(qc, here("output", "tables", "svm_crosswalk_qc.csv"))
cat("Tracts without an SVM score:\n")
print(tract_svm %>% filter(is.na(svm)) %>% select(TRACT_FULL, COMMAREA, CA_NAME))

# ---- Population-weighted aggregation to community areas -------------------
# Weights = population age 15+ (the SVM universe). The aggregated SE assumes
# independent tract errors: SE_CA = sqrt(sum(w^2 * se^2)) / sum(w).
score_cols <- c("svm", "demographics_score", "economics_score",
                "education_score", "physical_infrastructure_score", "health_score")

ca_svm <- tract_svm %>%
  filter(!is.na(svm)) %>%
  group_by(COMMAREA) %>%
  summarise(
    CA_NAME  = str_to_title(first(CA_NAME)),
    n_tracts = n(),
    pop15    = sum(population_15_plus),
    across(all_of(score_cols),
           ~ weighted.mean(.x, population_15_plus, na.rm = TRUE)),
    svm_se   = sqrt(sum(population_15_plus^2 * svm_se^2)) / sum(population_15_plus),
    svm_tract_sd = sd(svm),
    .groups = "drop"
  ) %>%
  rename(COMMUNITY_AREA = COMMAREA) %>%
  mutate(
    COMMUNITY_AREA = as.integer(COMMUNITY_AREA),
    # standardized versions (mean 0, SD 1 across the 77 areas) for modeling
    across(all_of(score_cols), ~ as.numeric(scale(.x)), .names = "{.col}_z")
  )

stopifnot(nrow(ca_svm) == 77)
saveRDS(ca_svm, here("data", "ca_svm.rds"))
write_csv(ca_svm, here("output", "tables", "ca_svm.csv"))

cat("\nCommunity-area SVM summary:\n")
print(summary(ca_svm$svm))
print(ca_svm %>% filter(COMMUNITY_AREA %in% c(7, 24, 6, 25)) %>%
        select(COMMUNITY_AREA, CA_NAME, n_tracts, pop15, svm, svm_se))

# ---- Community-area polygons (dissolve tracts) -----------------------------
ca_shapes <- tracts %>%
  st_as_sf(wkt = "the_geom", crs = 4326) %>%
  group_by(COMMUNITY_AREA = as.integer(COMMAREA)) %>%
  summarise(geometry = st_union(the_geom), .groups = "drop") %>%
  left_join(ca_svm %>% select(COMMUNITY_AREA, CA_NAME), by = "COMMUNITY_AREA")

saveRDS(ca_shapes, here("data", "ca_shapes.rds"))
cat("\nSaved data/ca_svm.rds and data/ca_shapes.rds\n")
