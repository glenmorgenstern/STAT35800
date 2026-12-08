

``` r
# STAT 35800 - Final Project
# Chicago Rodent-Related 311 Service Requests


# 1 -  Packages and Data
library(tidyverse)
library(lubridate)
data <- readRDS("chicago_rodents_2022_2026.rds")


# 2 - Preliminary Data Inspection
dim(data);names(data);str(data)
```

```
## [1] 224010     13
```

```
##  [1] "SR_NUMBER"           "STATUS"              "ORIGIN"             
##  [4] "CREATED_DATE_PARSED" "CLOSED_DATE"         "CREATED_HOUR"       
##  [7] "CREATED_DAY_OF_WEEK" "CREATED_MONTH"       "COMMUNITY_AREA"     
## [10] "WARD"                "ZIP_CODE"            "LATITUDE"           
## [13] "LONGITUDE"
```

```
## tibble [224,010 × 13] (S3: tbl_df/tbl/data.frame)
##  $ SR_NUMBER          : chr [1:224010] "SR26-02347796" "SR26-02347788" "SR26-02347783" "SR26-02347776" ...
##  $ STATUS             : Factor w/ 3 levels "Canceled","Completed",..: 3 3 3 3 3 3 3 3 3 3 ...
##  $ ORIGIN             : Factor w/ 14 levels "Alderman's Office",..: 7 7 7 7 7 7 8 7 7 8 ...
##  $ CREATED_DATE_PARSED: POSIXct[1:224010], format: "2026-11-23 19:13:57" "2026-11-23 19:11:58" ...
##  $ CLOSED_DATE        : chr [1:224010] NA NA NA NA ...
##  $ CREATED_HOUR       : num [1:224010] 19 19 19 19 19 19 19 18 18 18 ...
##  $ CREATED_DAY_OF_WEEK: num [1:224010] 2 2 2 2 2 2 2 2 2 2 ...
##  $ CREATED_MONTH      : num [1:224010] 11 11 11 11 11 11 11 11 11 11 ...
##  $ COMMUNITY_AREA     : num [1:224010] 24 24 24 24 24 24 56 24 24 21 ...
##  $ WARD               : num [1:224010] 27 27 27 1 1 27 23 1 1 35 ...
##  $ ZIP_CODE           : num [1:224010] 60642 60642 60642 60642 60642 ...
##  $ LATITUDE           : num [1:224010] 41.9 41.9 41.9 41.9 41.9 ...
##  $ LONGITUDE          : num [1:224010] -87.7 -87.7 -87.7 -87.7 -87.7 ...
```

``` r
head(data)
```

```
## # A tibble: 6 × 13
##   SR_NUMBER     STATUS ORIGIN   CREATED_DATE_PARSED CLOSED_DATE CREATED_HOUR
##   <chr>         <fct>  <fct>    <dttm>              <chr>              <dbl>
## 1 SR26-02347796 Open   Internet 2026-11-23 19:13:57 <NA>                  19
## 2 SR26-02347788 Open   Internet 2026-11-23 19:11:58 <NA>                  19
## 3 SR26-02347783 Open   Internet 2026-11-23 19:10:42 <NA>                  19
## 4 SR26-02347776 Open   Internet 2026-11-23 19:08:38 <NA>                  19
## 5 SR26-02347759 Open   Internet 2026-11-23 19:04:01 <NA>                  19
## 6 SR26-02347750 Open   Internet 2026-11-23 19:01:10 <NA>                  19
## # ℹ 7 more variables: CREATED_DAY_OF_WEEK <dbl>, CREATED_MONTH <dbl>,
## #   COMMUNITY_AREA <dbl>, WARD <dbl>, ZIP_CODE <dbl>, LATITUDE <dbl>,
## #   LONGITUDE <dbl>
```

``` r
range(data$CREATED_DATE_PARSED, na.rm = TRUE)
```

```
## [1] "2022-01-01 00:52:47 UTC" "2026-11-23 19:13:57 UTC"
```

``` r
sum(duplicated(data$SR_NUMBER))
```

```
## [1] 0
```

``` r
# 3 - Missing Data Assessment
colSums(is.na(data))
```

```
##           SR_NUMBER              STATUS              ORIGIN CREATED_DATE_PARSED 
##                   0                   0                  16                   0 
##         CLOSED_DATE        CREATED_HOUR CREATED_DAY_OF_WEEK       CREATED_MONTH 
##                 867                   0                   0                   0 
##      COMMUNITY_AREA                WARD            ZIP_CODE            LATITUDE 
##                 170                 175               53697                 128 
##           LONGITUDE 
##                 128
```

``` r
round(colMeans(is.na(data)) * 100, 3)
```

```
##           SR_NUMBER              STATUS              ORIGIN CREATED_DATE_PARSED 
##               0.000               0.000               0.007               0.000 
##         CLOSED_DATE        CREATED_HOUR CREATED_DAY_OF_WEEK       CREATED_MONTH 
##               0.387               0.000               0.000               0.000 
##      COMMUNITY_AREA                WARD            ZIP_CODE            LATITUDE 
##               0.076               0.078              23.971               0.057 
##           LONGITUDE 
##               0.057
```

``` r
# Number of incomplete/complete observations
sum(!complete.cases(data));sum(complete.cases(data))
```

```
## [1] 54353
```

```
## [1] 169657
```

``` r
# Missing vals summary table
missing_summary <- tibble(
  Variable = names(data),
  Missing = colSums(is.na(data)),
  Percent_Missing = round(colMeans(is.na(data)) * 100, 3)
) %>%
  arrange(desc(Missing))
print(missing_summary, n = Inf)
```

```
## # A tibble: 13 × 3
##    Variable            Missing Percent_Missing
##    <chr>                 <dbl>           <dbl>
##  1 ZIP_CODE              53697          24.0  
##  2 CLOSED_DATE             867           0.387
##  3 WARD                    175           0.078
##  4 COMMUNITY_AREA          170           0.076
##  5 LATITUDE                128           0.057
##  6 LONGITUDE               128           0.057
##  7 ORIGIN                   16           0.007
##  8 SR_NUMBER                 0           0    
##  9 STATUS                    0           0    
## 10 CREATED_DATE_PARSED       0           0    
## 11 CREATED_HOUR              0           0    
## 12 CREATED_DAY_OF_WEEK       0           0    
## 13 CREATED_MONTH             0           0
```

``` r
# 4 - Temporal and Geographic Coverage
# Number of requests by year
table(year(data$CREATED_DATE_PARSED))
```

```
## 
##  2022  2023  2024  2025  2026 
## 47789 47116 44560 43083 41462
```

``` r
# Number of requests by calendar month
table(month(data$CREATED_DATE_PARSED, label = TRUE))
```

```
## 
##   Jan   Feb   Mar   Apr   May   Jun   Jul   Aug   Sep   Oct   Nov   Dec 
## 11052 11346 15415 17472 21399 24054 26828 26602 24615 21905 14786  8536
```

``` r
# Number of unique community areas and wards
n_distinct(data$COMMUNITY_AREA, na.rm = TRUE)
```

```
## [1] 77
```

``` r
n_distinct(data$WARD, na.rm = TRUE)
```

```
## [1] 50
```

``` r
# Check community area and ward identifiers
sort(unique(data$COMMUNITY_AREA))
```

```
##  [1]  1  2  3  4  5  6  7  8  9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26
## [27] 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49 50 51 52
## [53] 53 54 55 56 57 58 59 60 61 62 63 64 65 66 67 68 69 70 71 72 73 74 75 76 77
```

``` r
sort(unique(data$WARD))
```

```
##  [1]  1  2  3  4  5  6  7  8  9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26
## [27] 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49 50
```

``` r
# 5 - Request Characteristics
# Request status distribution
table(data$STATUS, useNA = "ifany")
```

```
## 
##  Canceled Completed      Open 
##        80    223063       867
```

``` r
# Percentage distribution of request status
round(prop.table(table(data$STATUS)) * 100, 2)
```

```
## 
##  Canceled Completed      Open 
##      0.04     99.58      0.39
```

``` r
# Request origin distribution
table(data$ORIGIN, useNA = "ifany")
```

```
## 
##          Alderman's Office    Chicago Fire Department            City Department 
##                      32042                          1                         23 
##                       CSCC                     E-Mail         Generated In House 
##                          7                          6                         15 
##                   Internet              Mobile Device                 Phone Call 
##                      70837                      47304                      72096 
##      Salesforce Mobile App spot-open311-Chicago+Works       spot-open311-CHITEXT 
##                       1151                        248                        117 
##   spot-open311-SeeClickFix                    Walk-in                       <NA> 
##                         98                         49                         16
```

``` r
# Percentage distribution of known request origins
round(prop.table(table(data$ORIGIN)) * 100, 2)
```

```
## 
##          Alderman's Office    Chicago Fire Department            City Department 
##                      14.30                       0.00                       0.01 
##                       CSCC                     E-Mail         Generated In House 
##                       0.00                       0.00                       0.01 
##                   Internet              Mobile Device                 Phone Call 
##                      31.62                      21.12                      32.19 
##      Salesforce Mobile App spot-open311-Chicago+Works       spot-open311-CHITEXT 
##                       0.51                       0.11                       0.05 
##   spot-open311-SeeClickFix                    Walk-in 
##                       0.04                       0.02
```

``` r
# 6 - Exploratory Data Analysis

# Exclude incomplete November 2026 from monthly analyses
data_full_months <- data %>%
  filter(CREATED_DATE_PARSED < as.Date("2026-11-01"))
```

``` r
# 6.1 Monthly Citywide Trends
monthly_counts <- data_full_months %>%
  mutate(
    Month = floor_date(CREATED_DATE_PARSED, unit = "month")
  ) %>%
  count(Month, name = "Requests")

ggplot(monthly_counts, aes(x = Month, y = Requests)) +
  geom_line(color = "steelblue", linewidth = 1) +
  geom_point(color = "steelblue", size = 1.5) +
  scale_x_datetime(
    date_breaks = "6 months",
    date_labels = "%b %Y"
  ) +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "Monthly Rodent-Related 311 Requests in Chicago",
    subtitle = "January 2022 – October 2026",
    x = "Date",
    y = "Number of Service Requests"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )
```

![plot of chunk unnamed-chunk-2](figure/unnamed-chunk-2-1.png)

``` r
# 6.2 Seasonal Patterns by Year
seasonal_counts <- data_full_months %>%
  mutate(
    Year = factor(year(CREATED_DATE_PARSED)),
    Month = month(CREATED_DATE_PARSED, label = TRUE)
  ) %>%
  count(Year, Month, name = "Requests")

ggplot(
  seasonal_counts,
  aes(x = Month, y = Requests, color = Year, group = Year)
) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "Seasonal Patterns in Rodent-Related Requests",
    subtitle = "January 2022 – October 2026",
    x = "Month",
    y = "Number of Service Requests",
    color = "Year"
  ) +
  theme_minimal()
```

![plot of chunk unnamed-chunk-3](figure/unnamed-chunk-3-1.png)

``` r
# 6.3 Geographic Distribution of Service Requests

# Total requests by community area across the full study period
community_counts <- data %>%
  filter(!is.na(COMMUNITY_AREA)) %>%
  count(COMMUNITY_AREA, name = "Requests") %>%
  arrange(desc(Requests))

# Display the top 15 community areas
head(community_counts, 15)
```

```
## # A tibble: 15 × 2
##    COMMUNITY_AREA Requests
##             <dbl>    <int>
##  1             24    11175
##  2              6     9459
##  3             15     8889
##  4             22     7603
##  5             64     6991
##  6             56     6685
##  7              7     6518
##  8             25     6388
##  9             16     6169
## 10             19     6019
## 11             17     5975
## 12              2     5835
## 13             60     5635
## 14             23     4734
## 15             61     4693
```

``` r
# Community area name lookup table
community_names <- tibble(
  COMMUNITY_AREA = c(
    24, 6, 15, 22, 64, 56, 7, 25,
    16, 19, 17, 2, 60, 23, 61
  ),
  Community_Name = c(
    "West Town",
    "Lake View",
    "Portage Park",
    "Logan Square",
    "Clearing",
    "Garfield Ridge",
    "Lincoln Park",
    "Austin",
    "Irving Park",
    "Belmont Cragin",
    "Dunning",
    "West Ridge",
    "Bridgeport",
    "Humboldt Park",
    "New City"
  )
)

# Join community area names to request counts
top15_communities <- community_counts %>%
  slice_max(Requests, n = 15, with_ties = FALSE) %>%
  left_join(community_names, by = "COMMUNITY_AREA")

print(top15_communities, n = 15)
```

```
## # A tibble: 15 × 3
##    COMMUNITY_AREA Requests Community_Name
##             <dbl>    <int> <chr>         
##  1             24    11175 West Town     
##  2              6     9459 Lake View     
##  3             15     8889 Portage Park  
##  4             22     7603 Logan Square  
##  5             64     6991 Clearing      
##  6             56     6685 Garfield Ridge
##  7              7     6518 Lincoln Park  
##  8             25     6388 Austin        
##  9             16     6169 Irving Park   
## 10             19     6019 Belmont Cragin
## 11             17     5975 Dunning       
## 12              2     5835 West Ridge    
## 13             60     5635 Bridgeport    
## 14             23     4734 Humboldt Park 
## 15             61     4693 New City
```

``` r
# Plot top 15 community areas, highlighting Lincoln Park
ggplot(
  top15_communities,
  aes(
    x = reorder(Community_Name, Requests),
    y = Requests,
    fill = Community_Name == "Lincoln Park"
  )
) +
  geom_col() +
  geom_text(
    aes(label = scales::comma(Requests)),
    hjust = -0.15,
    size = 3.5
  ) +
  coord_flip() +
  scale_fill_manual(
    values = c(
      "FALSE" = "steelblue",
      "TRUE" = "darkgreen"
    ),
    guide = "none"
  ) +
  scale_y_continuous(
    labels = scales::comma,
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "Top 15 Community Areas by Rodent-Related Requests",
    subtitle = "January 2022 – November 23, 2026",
    x = "Community Area",
    y = "Total Service Requests"
  ) +
  theme_minimal()
```

![plot of chunk unnamed-chunk-4](figure/unnamed-chunk-4-1.png)

``` r
# 6.4 Monthly Trends in Lincoln Park
lincoln_park_counts <- data_full_months %>%
  filter(COMMUNITY_AREA == 7) %>%
  mutate(
    Month = floor_date(CREATED_DATE_PARSED, unit = "month")
  ) %>%
  count(Month, name = "Requests") %>%
  complete(
    Month = seq(
      as.POSIXct("2022-01-01", tz = "UTC"),
      as.POSIXct("2026-10-01", tz = "UTC"),
      by = "month"
    ),
    fill = list(Requests = 0)
  )

ggplot(lincoln_park_counts, aes(x = Month, y = Requests)) +
  geom_line(color = "darkgreen", linewidth = 1) +
  geom_point(color = "darkgreen", size = 1.5) +
  scale_x_datetime(
    date_breaks = "6 months",
    date_labels = "%b %Y"
  ) +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "Monthly Rodent-Related Requests in Lincoln Park",
    subtitle = "Community Area 7 | January 2022 – October 2026",
    x = "Date",
    y = "Number of Service Requests"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )
```

![plot of chunk unnamed-chunk-5](figure/unnamed-chunk-5-1.png)

``` r
# 6.5 Lincoln Park vs. Rest of Chicago

# Standardize monthly requests relative to each area's
# average monthly request count in 2022
comparison_counts <- data_full_months %>%
  filter(!is.na(COMMUNITY_AREA)) %>%
  mutate(
    Month = floor_date(CREATED_DATE_PARSED, unit = "month"),
    Area = if_else(
      COMMUNITY_AREA == 7,
      "Lincoln Park",
      "Rest of Chicago"
    )
  ) %>%
  count(Area, Month, name = "Requests") %>%
  group_by(Area) %>%
  mutate(
    Baseline = mean(Requests[year(Month) == 2022]),
    Index = 100 * Requests / Baseline
  ) %>%
  ungroup()

ggplot(comparison_counts,
       aes(x = Month, y = Index, color = Area)) +
  geom_line(linewidth = 1) +
  geom_hline(
    yintercept = 100,
    linetype = "dashed",
    color = "gray50"
  ) +
  scale_color_manual(
    values = c(
      "Lincoln Park" = "darkgreen",
      "Rest of Chicago" = "steelblue"
    )
  ) +
  scale_x_datetime(
    date_breaks = "6 months",
    date_labels = "%b %Y"
  ) +
  labs(
    title = "Lincoln Park vs. Rest of Chicago",
    subtitle = "Monthly requests relative to 2022 monthly average",
    x = "Date",
    y = "Request Index (2022 Average = 100)",
    color = "Area"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )
```

![plot of chunk unnamed-chunk-6](figure/unnamed-chunk-6-1.png)

``` r
# 6.6 Annual Trends Across Top 10 Community Areas

# Identify the top 10 community areas by total request volume
top10 <- community_counts %>%
  slice_max(Requests, n = 10, with_ties = FALSE) %>%
  pull(COMMUNITY_AREA)

# Restrict each year to January–October for comparability
annual_community <- data_full_months %>%
  filter(
    COMMUNITY_AREA %in% top10,
    month(CREATED_DATE_PARSED) <= 10
  ) %>%
  mutate(
    Year = year(CREATED_DATE_PARSED)
  ) %>%
  count(COMMUNITY_AREA, Year, name = "Requests") %>%
  left_join(community_names, by = "COMMUNITY_AREA")

ggplot(
  annual_community,
  aes(
    x = Year,
    y = Requests,
    color = Community_Name,
    group = Community_Name
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_x_continuous(breaks = 2022:2026) +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "Annual Trends Across Top 10 Community Areas",
    subtitle = "January–October of each year",
    x = "Year",
    y = "Number of Service Requests",
    color = "Community Area"
  ) +
  theme_minimal()
```

![plot of chunk unnamed-chunk-7](figure/unnamed-chunk-7-1.png)

``` r
# 6.7 Spatial Distribution of Service Requests

# Retain observations with valid coordinates within
# approximate Chicago geographic boundaries
spatial_data <- data %>%
  filter(
    !is.na(LATITUDE),
    !is.na(LONGITUDE),
    between(LATITUDE, 41.6, 42.1),
    between(LONGITUDE, -88.0, -87.5)
  )

# Number of observations retained for spatial analysis
nrow(spatial_data)
```

```
## [1] 223882
```

``` r
# Number of observations excluded from spatial analysis
nrow(data) - nrow(spatial_data)
```

```
## [1] 128
```

``` r
ggplot(spatial_data,
       aes(x = LONGITUDE, y = LATITUDE)) +
  geom_bin2d(bins = 100) +
  scale_fill_viridis_c(
    trans = "log10",
    labels = scales::comma
  ) +
  coord_quickmap() +
  labs(
    title = "Spatial Distribution of Rodent-Related Requests",
    subtitle = "January 2022 – November 23, 2026",
    x = "Longitude",
    y = "Latitude",
    fill = "Requests"
  ) +
  theme_minimal()
```

![plot of chunk unnamed-chunk-8](figure/unnamed-chunk-8-1.png)

``` r
# 6.8 Heatmap of Monthly Service Requests by Year

# Reuse seasonal_counts from Section 6.2
ggplot(
  seasonal_counts,
  aes(x = Month, y = Year, fill = Requests)
) +
  geom_tile(color = "white") +
  geom_text(
    aes(label = scales::comma(Requests)),
    size = 3
  ) +
  scale_fill_gradient(
    low = "lightyellow",
    high = "darkorange",
    labels = scales::comma
  ) +
  labs(
    title = "Monthly Rodent-Related Requests by Year",
    subtitle = "January 2022 – October 2026",
    x = "Month",
    y = "Year",
    fill = "Requests"
  ) +
  theme_minimal()
```

![plot of chunk unnamed-chunk-9](figure/unnamed-chunk-9-1.png)

``` r
# 6.9 Annual Relative Trends in Lincoln Park vs. Chicago

annual_comparison <- comparison_counts %>%
  filter(month(Month) <= 10) %>%
  mutate(Year = year(Month)) %>%
  group_by(Area, Year) %>%
  summarise(
    Requests = sum(Requests),
    .groups = "drop"
  ) %>%
  group_by(Area) %>%
  mutate(
    Baseline = Requests[Year == 2022],
    Index = 100 * Requests / Baseline,
    Percent_Change = Index - 100
  ) %>%
  ungroup()

print(annual_comparison, n = Inf)
```

```
## # A tibble: 10 × 6
##    Area             Year Requests Baseline Index Percent_Change
##    <chr>           <dbl>    <int>    <int> <dbl>          <dbl>
##  1 Lincoln Park     2022     1037     1037 100             0   
##  2 Lincoln Park     2023     1147     1037 111.           10.6 
##  3 Lincoln Park     2024     1162     1037 112.           12.1 
##  4 Lincoln Park     2025     1187     1037 114.           14.5 
##  5 Lincoln Park     2026     1275     1037 123.           23.0 
##  6 Rest of Chicago  2022    41522    41522 100             0   
##  7 Rest of Chicago  2023    40104    41522  96.6          -3.42
##  8 Rest of Chicago  2024    38206    41522  92.0          -7.99
##  9 Rest of Chicago  2025    37560    41522  90.5          -9.54
## 10 Rest of Chicago  2026    37336    41522  89.9         -10.1
```

``` r
ggplot(annual_comparison,
       aes(x = Year, y = Index, color = Area)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  geom_hline(
    yintercept = 100,
    linetype = "dashed",
    color = "gray50"
  ) +
  scale_color_manual(
    values = c(
      "Lincoln Park" = "darkgreen",
      "Rest of Chicago" = "steelblue"
    )
  ) +
  scale_x_continuous(breaks = 2022:2026) +
  labs(
    title = "Annual Relative Trends in Rodent-Related Requests",
    subtitle = "January–October of each year | 2022 = 100",
    x = "Year",
    y = "Request Index",
    color = "Area"
  ) +
  theme_minimal()
```

![plot of chunk unnamed-chunk-10](figure/unnamed-chunk-10-1.png)

``` r
# 6.10 Lincoln Park's Share of Citywide Requests

lincoln_park_share <- annual_comparison %>%
  group_by(Year) %>%
  summarise(
    Lincoln_Park_Requests = Requests[Area == "Lincoln Park"],
    Total_Requests = sum(Requests),
    Percent_Share = 100 * Lincoln_Park_Requests / Total_Requests,
    .groups = "drop"
  )

print(lincoln_park_share)
```

```
## # A tibble: 5 × 4
##    Year Lincoln_Park_Requests Total_Requests Percent_Share
##   <dbl>                 <int>          <int>         <dbl>
## 1  2022                  1037          42559          2.44
## 2  2023                  1147          41251          2.78
## 3  2024                  1162          39368          2.95
## 4  2025                  1187          38747          3.06
## 5  2026                  1275          38611          3.30
```

``` r
ggplot(lincoln_park_share,
       aes(x = Year, y = Percent_Share)) +
  geom_line(color = "darkgreen", linewidth = 1) +
  geom_point(color = "darkgreen", size = 3) +
  geom_text(
    aes(label = paste0(round(Percent_Share, 2), "%")),
    vjust = -1,
    size = 3.5
  ) +
  scale_x_continuous(breaks = 2022:2026) +
  scale_y_continuous(
    labels = scales::label_percent(scale = 1),
    expand = expansion(mult = c(0.1, 0.2))
  ) +
  labs(
    title = "Lincoln Park's Share of Citywide Rodent-Related Requests",
    subtitle = "January–October of each year",
    x = "Year",
    y = "Percentage of Total Requests"
  ) +
  theme_minimal()
```

![plot of chunk unnamed-chunk-11](figure/unnamed-chunk-11-1.png)

