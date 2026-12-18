# Geographic and Temporal Patterns in Homicide Mortality

## Abstract

Homicide mortality varies across the United States, but differences
between states may also change over time. I examined age-adjusted
homicide mortality rates using CDC data for the 50 states and the
District of Columbia (DC), focusing on 2014–2024. After identifying 28
missing rates and five zero rates associated with positive death counts
in the full dataset, I treated these 33 rates as unavailable and
retained 532 usable observations for the main study period. The median
rate across available locations increased from 4.85 deaths per 100,000
population in 2014 to 7.30 in 2020 and 2021, before declining to 5.60 in
2024. Among locations with comparable endpoint data, 45 of 48
experienced an increase between 2019 and 2021, while 42 of 48
experienced a decrease between 2021 and 2024. Geographic disparities
also peaked in 2021: the interquartile range increased from 3.45 in 2014
to 6.60 in 2021 and fell to 4.35 in 2024. An analysis restricted to 45
locations with complete data showed similar overall patterns. These
findings suggest that recent declines in homicide mortality were
widespread, but substantial geographic differences persisted. The
results are descriptive and do not establish the causes of these
changes.

## Introduction

Understanding how homicide mortality changes across states and over time
is important for identifying geographic differences in the burden of
violence. Previous research has found that changes in firearm mortality
vary across states and population groups ([Goldstick et al.
2019](#ref-Goldstick2019)). Differences in firearm and nonfirearm
homicide and suicide rates across demographic groups also illustrate why
geographic patterns should be interpreted in the context of the outcome
being studied ([Riddell et al. 2018](#ref-Riddell2018)). These studies
motivate my broader project on homicide and firearm mortality.

This article addresses the first research question in my project
proposal: **How is calendar year associated with the age-adjusted
homicide mortality rate across U.S. states, and how do these trends
differ by state?**

I focus on three objectives:

1.  Describe the distribution of homicide mortality rates and how it
    changes over time.
2.  Examine geographic differences, including whether individual
    locations experience similar changes in mortality rates.
3.  Evaluate whether disparities between locations widen or narrow over
    time and whether the findings are sensitive to missing data.

The analysis is descriptive rather than causal. The second article in
this project examines firearm mortality as a related but distinct
outcome.

## Data and methods

### Data provenance and study population

I used `cdcmurd`, a dataset distributed with the [BST260 project
template](https://vjcitn.github.io/bst260project-template/articles/instructions.html)
and included in my [finalproject R
package](https://github.com/a-l-i-c-e-CE605/finalproject). The course
dataset comes from the CDC’s National Center for Health Statistics
(NCHS), specifically the [Homicide
Mortality](https://www.cdc.gov/nchs/state-stats/deaths/homicide.html)
page in *Stats of the States*. The CDC identifies the National Vital
Statistics System (NVSS) death data, accessed through [CDC
WONDER](https://wonder.cdc.gov/), as the underlying source for its 2024
statistics.

I analyze the packaged snapshot rather than download a new version of
the CDC data. This makes the analysis reproducible using the same data
supplied in the course. The exact extraction date and historical
processing steps are not recorded in the five variables available to me;
the current CDC website may contain revisions or additional years. The
CDC page was consulted on December 18, 2026, to verify the definition of
the mortality rate and the treatment of small death counts.

The population of interest is residents of the 50 U.S. states and DC.
The unit of analysis is a location-year (a state-year or DC-year), not
an individual person. The main explanatory variable is calendar year,
and the outcome is the continuous age-adjusted homicide mortality rate
per 100,000 population. Location is a categorical grouping variable.

Show R code

``` r

library(dplyr)
```

    Attaching package: 'dplyr'

    The following objects are masked from 'package:stats':

        filter, lag

    The following objects are masked from 'package:base':

        intersect, setdiff, setequal, union

Show R code

``` r

library(tidyr)
library(ggplot2)

data("cdcmurd", package = "finalproject")
```

The dataset contains the following variables:

| Variable | Description | Role in analysis |
|:---|:---|:---|
| `YEAR` | Calendar year | Main explanatory variable |
| `Location` | State abbreviation or District of Columbia | Geographic grouping variable |
| `Death.Rate` | Age-adjusted homicide deaths per 100,000 population | Main outcome |
| `Deaths` | Recorded number of homicide deaths | Data quality assessment and context |
| `URL` | Relative path to the CDC state statistics page | Source information |

Age adjustment improves comparisons across populations with different
age distributions. The reported rate is not necessarily equal to the
crude death count divided by the total population. The death counts are
therefore not used to reconstruct missing age-adjusted rates.

### Data quality and preprocessing

I first checked the dimensions, year and location coverage, duplicate
location-year records, and missing values. The following function
summarizes these checks and can be used for other datasets with the same
variable structure.

Show R code

``` r

check_coverage <- function(dat) {
  data.frame(
    Observations = nrow(dat),
    Variables = ncol(dat),
    Locations = n_distinct(dat$Location),
    Years = n_distinct(dat$YEAR),
    Duplicate_keys = sum(duplicated(dat[c("YEAR", "Location")]))
  )
}

knitr::kable(check_coverage(cdcmurd),
             caption = "Coverage of the original homicide dataset.")
```

| Observations | Variables | Locations | Years | Duplicate_keys |
|-------------:|----------:|----------:|------:|---------------:|
|          612 |         5 |        51 |    12 |              0 |

Coverage of the original homicide dataset. {.table .caption-top}

Show R code

``` r

missing_by_variable <- data.frame(
  Variable = names(cdcmurd),
  Missing = colSums(is.na(cdcmurd)),
  row.names = NULL
)
knitr::kable(missing_by_variable,
             caption = "Original missing values by variable.")
```

| Variable   | Missing |
|:-----------|--------:|
| YEAR       |       0 |
| Location   |       0 |
| Death.Rate |      28 |
| Deaths     |       0 |
| URL        |       0 |

Original missing values by variable. {.table .caption-top}

The original dataset contains 612 observations and five variables. Each
of the 51 locations is represented once in each of 12 years: 2005 and
2014–2024. There are no duplicate location-year records or missing year,
location, death count, or URL values. Recorded death counts range from
10 to 2,540, with a median of 250. Because 2006–2013 are absent, I use
2014–2024 as the main analysis period and report 2005 separately as a
historical reference rather than connect it to 2014 in a continuous
trend.

There are 28 missing mortality rates (4.58% of the original records). I
also identified five observations with a recorded rate of zero despite
positive death counts. All 33 missing or questionable zero rates occur
in observations with fewer than 20 deaths.

Show R code

``` r

zero_rates <- cdcmurd |>
  filter(Death.Rate == 0, Deaths > 0) |>
  select(YEAR, Location, Death.Rate, Deaths) |>
  arrange(YEAR)

knitr::kable(zero_rates, col.names = c("Year", "Location", "Rate", "Deaths"),
             caption = "Recorded zero rates with positive death counts.")
```

| Year | Location | Rate | Deaths |
|-----:|:---------|-----:|-------:|
| 2005 | NH       |    0 |     19 |
| 2015 | WY       |    0 |     17 |
| 2018 | RI       |    0 |     16 |
| 2020 | NH       |    0 |     14 |
| 2021 | NH       |    0 |     15 |

Recorded zero rates with positive death counts. {.table .caption-top}

Show R code

``` r

low_count_check <- cdcmurd |>
  mutate(
    Count_group = if_else(Deaths < 20, "Fewer than 20", "20 or more"),
    Unavailable = is.na(Death.Rate) | (Death.Rate == 0 & Deaths > 0)
  ) |>
  group_by(Count_group) |>
  summarise(
    Usable = sum(!Unavailable),
    Unavailable = sum(Unavailable),
    Total = n(),
    .groups = "drop"
  )

knitr::kable(low_count_check,
             caption = "Death counts and availability of mortality rates.")
```

| Count_group   | Usable | Unavailable | Total |
|:--------------|-------:|------------:|------:|
| 20 or more    |    578 |           0 |   578 |
| Fewer than 20 |      1 |          33 |    34 |

Death counts and availability of mortality rates. {.table .caption-top}

The concentration of missing values among small counts is consistent
with the CDC’s data reliability practices. According to [CDC WONDER
documentation](https://wonder.cdc.gov/wonder/help/ucd-expanded.html),
rates based on fewer than 20 deaths were flagged as unreliable before
the release of the final 2024 mortality data in February 2026; the
updated criteria consider the relative width of confidence intervals.
However, the packaged data do not contain the original reliability flags
or confidence intervals, so I cannot determine exactly why each rate is
missing or why five were recorded as zero.

I treat the five zero rates with positive counts as unavailable rather
than interpret them as a genuine absence of homicide mortality. I do not
apply a blanket exclusion to every record with fewer than 20 deaths: New
Hampshire’s 2024 rate of 1.4, based on 18 deaths, agrees with the
published CDC table and is retained. No death counts or location-year
records are deleted. The original `cdcmurd` object remains unchanged.

Show R code

``` r

homicide_clean <- cdcmurd |>
  mutate(Death.Rate = if_else(
    Death.Rate == 0 & Deaths > 0, NA_real_, Death.Rate
  ))

homicide_main <- homicide_clean |>
  filter(YEAR >= 2014, YEAR <= 2024)

rate_availability <- function(dat) {
  data.frame(
    Observations = nrow(dat),
    Unavailable = sum(is.na(dat$Death.Rate)),
    Valid = sum(!is.na(dat$Death.Rate)),
    Percent_unavailable = 100 * mean(is.na(dat$Death.Rate))
  )
}

cleaning_summary <- bind_rows(
  Original = rate_availability(cdcmurd),
  Cleaned = rate_availability(homicide_clean),
  `Main analysis` = rate_availability(homicide_main),
  .id = "Dataset"
)

knitr::kable(cleaning_summary, digits = 2,
             col.names = c("Dataset", "Records", "Unavailable rates",
                           "Valid rates", "Unavailable (%)"),
             caption = "Rate availability before and after cleaning.")
```

| Dataset       | Records | Unavailable rates | Valid rates | Unavailable (%) |
|:--------------|--------:|------------------:|------------:|----------------:|
| Original      |     612 |                28 |         584 |            4.58 |
| Cleaned       |     612 |                33 |         579 |            5.39 |
| Main analysis |     561 |                29 |         532 |            5.17 |

Rate availability before and after cleaning. {.table .caption-top}

Show R code

``` r

stopifnot(nrow(homicide_clean) == nrow(cdcmurd),
          identical(homicide_clean$Deaths, cdcmurd$Deaths),
          !any(homicide_clean$Death.Rate == 0, na.rm = TRUE))
```

After cleaning, 33 of 612 rates (5.39%) are unavailable. In the main
study period, there are 532 valid rates out of 561 observations. All 29
unavailable rates during 2014–2024 occur in six states.

Show R code

``` r

missing_by_year <- homicide_clean |>
  group_by(YEAR) |>
  summarise(
    Unavailable = sum(is.na(Death.Rate)),
    Valid_after_cleaning = sum(!is.na(Death.Rate)),
    .groups = "drop"
  )

original_missing_by_year <- cdcmurd |>
  group_by(YEAR) |>
  summarise(Original_missing = sum(is.na(Death.Rate)), .groups = "drop")

missing_by_year <- original_missing_by_year |>
  left_join(missing_by_year, by = "YEAR")

knitr::kable(missing_by_year,
             col.names = c("Year", "Original missing", "Unavailable after cleaning",
                           "Valid after cleaning"),
             caption = "Availability of mortality rates by year.")
```

| Year | Original missing | Unavailable after cleaning | Valid after cleaning |
|-----:|-----------------:|---------------------------:|---------------------:|
| 2005 |                3 |                          4 |                   47 |
| 2014 |                3 |                          3 |                   48 |
| 2015 |                2 |                          3 |                   48 |
| 2016 |                5 |                          5 |                   46 |
| 2017 |                6 |                          6 |                   45 |
| 2018 |                2 |                          3 |                   48 |
| 2019 |                1 |                          1 |                   50 |
| 2020 |                1 |                          2 |                   49 |
| 2021 |                2 |                          3 |                   48 |
| 2022 |                2 |                          2 |                   49 |
| 2023 |                1 |                          1 |                   50 |
| 2024 |                0 |                          0 |                   51 |

Availability of mortality rates by year. {.table .caption-top}

Show R code

``` r

missing_by_location <- homicide_main |>
  group_by(Location) |>
  summarise(Unavailable = sum(is.na(Death.Rate)), .groups = "drop") |>
  filter(Unavailable > 0) |>
  arrange(desc(Unavailable), Location)

knitr::kable(missing_by_location,
             caption = "Locations with unavailable rates, 2014–2024.")
```

| Location | Unavailable |
|:---------|------------:|
| VT       |           9 |
| NH       |           6 |
| WY       |           6 |
| ME       |           3 |
| ND       |           3 |
| RI       |           2 |

Locations with unavailable rates, 2014–2024. {.table .caption-top}

The unavailable rates are concentrated in Maine, New Hampshire, North
Dakota, Rhode Island, Vermont and Wyoming. The number of usable
locations varies from 45 in 2017 to 51 in 2024. This pattern suggests
that missingness is related to small death counts and is unlikely to be
completely random. I therefore compare the primary analysis with an
analysis using a consistent set of locations.

### Statistical analysis

For each year, I summarize the available location-level rates using the
mean, standard deviation, median, quartiles and range. The median is the
primary measure of central tendency because a small number of high-rate
locations can influence the mean. Geographic dispersion is measured
using both the interquartile range (IQR, Q3 minus Q1) and the difference
between the 90th and 10th percentiles (P90–P10). These are measures of
variation across locations, not measures of sampling uncertainty.

I examine absolute changes in rates for locations with valid values at
both endpoints of three periods: 2014–2024 (long-term change), 2019–2021
(the recent increase) and 2021–2024 (the subsequent decline). These
comparisons pair observations by location. They describe net endpoint
changes rather than imply that rates changed monotonically between
endpoints. The selected periods are informed by the observed annual
patterns and are exploratory.

For sensitivity analysis, I restrict the study to locations with valid
rates in every year from 2014 to 2024 and repeat the annual summaries.
This addresses changes in the composition of the available locations,
but it does not recover missing rates or remove all potential bias.

My proposal considered an exploratory linear regression of mortality on
calendar year with location indicators. The observed annual patterns are
not approximately linear over the entire period: rates rise, fluctuate
and later decline. I therefore use year-specific summaries and
within-location comparisons instead of a single linear slope. The paired
comparisons and balanced analysis help account for stable differences in
geographic composition descriptively, but they are not a causal
adjustment model. The data do not contain potential confounders such as
socioeconomic conditions, firearm legislation or demographic
characteristics beyond the age adjustment already applied to the rates.

All locations, including DC, receive equal weight. The mean and median
describe the distribution of location-level rates, not the
population-weighted national mortality rate. I do not conduct
significance tests or report model-based confidence intervals because
the focus is descriptive and the packaged data do not include
rate-specific standard errors or confidence intervals.

Show R code

``` r

summarise_rates <- function(dat) {
  dat |>
    group_by(YEAR) |>
    summarise(
      n_valid = sum(!is.na(Death.Rate)),
      n_missing = sum(is.na(Death.Rate)),
      mean_rate = mean(Death.Rate, na.rm = TRUE),
      sd_rate = sd(Death.Rate, na.rm = TRUE),
      min_rate = min(Death.Rate, na.rm = TRUE),
      q1 = quantile(Death.Rate, 0.25, na.rm = TRUE),
      median_rate = median(Death.Rate, na.rm = TRUE),
      q3 = quantile(Death.Rate, 0.75, na.rm = TRUE),
      max_rate = max(Death.Rate, na.rm = TRUE),
      IQR = IQR(Death.Rate, na.rm = TRUE),
      P90_P10 = quantile(Death.Rate, 0.90, na.rm = TRUE) -
        quantile(Death.Rate, 0.10, na.rm = TRUE),
      .groups = "drop"
    )
}

annual_clean <- summarise_rates(homicide_main)

complete_locations <- homicide_main |>
  group_by(Location) |>
  summarise(n_years = n_distinct(YEAR),
            n_missing = sum(is.na(Death.Rate)), .groups = "drop") |>
  filter(n_years == 11, n_missing == 0) |>
  pull(Location)

homicide_balanced <- homicide_main |>
  filter(Location %in% complete_locations)

annual_balanced <- summarise_rates(homicide_balanced) |>
  transmute(YEAR, n_complete = n_valid,
            mean_balanced = mean_rate,
            median_balanced = median_rate,
            IQR_balanced = IQR)
```

## Results

### Annual descriptive statistics and temporal patterns

Show R code

``` r

knitr::kable(
  annual_clean |>
    select(YEAR, n_valid, mean_rate, sd_rate, min_rate,
           q1, median_rate, q3, max_rate),
  digits = 2,
  col.names = c("Year", "Valid n", "Mean", "SD", "Min", "Q1",
                "Median", "Q3", "Max"),
  caption = "Annual descriptive statistics for homicide mortality rates per 100,000, 2014–2024."
)
```

| Year | Valid n | Mean |   SD | Min |   Q1 | Median |    Q3 |  Max |
|-----:|--------:|-----:|-----:|----:|-----:|-------:|------:|-----:|
| 2014 |      48 | 5.12 | 2.60 | 1.9 | 3.08 |   4.85 |  6.53 | 13.7 |
| 2015 |      48 | 5.84 | 3.13 | 1.7 | 3.55 |   5.55 |  7.32 | 17.5 |
| 2016 |      46 | 6.45 | 3.31 | 1.9 | 3.78 |   6.30 |  8.42 | 16.8 |
| 2017 |      45 | 6.69 | 3.36 | 2.2 | 3.70 |   6.50 |  8.50 | 15.6 |
| 2018 |      48 | 6.25 | 3.64 | 1.8 | 3.58 |   6.00 |  7.70 | 19.4 |
| 2019 |      50 | 6.32 | 4.04 | 1.7 | 3.12 |   5.60 |  8.10 | 21.3 |
| 2020 |      49 | 8.05 | 4.76 | 1.6 | 4.40 |   7.30 |  9.90 | 24.4 |
| 2021 |      48 | 8.53 | 5.66 | 1.7 | 4.72 |   7.30 | 11.33 | 30.0 |
| 2022 |      49 | 7.93 | 4.84 | 1.8 | 4.30 |   7.20 | 10.20 | 23.7 |
| 2023 |      50 | 7.48 | 5.46 | 1.9 | 3.68 |   6.50 |  8.50 | 33.1 |
| 2024 |      51 | 6.51 | 4.33 | 1.4 | 3.40 |   5.60 |  7.75 | 23.3 |

Annual descriptive statistics for homicide mortality rates per 100,000,
2014–2024. {.table .caption-top}

The median mortality rate increased from 4.85 in 2014 to 6.50 in 2017,
followed by a decline to 5.60 in 2019. It then rose sharply to 7.30 in
2020 and remained at that level in 2021. By 2024, the median had
returned to 5.60. Relative to 2014, the median in 2020 was 50.5% higher;
relative to 2021, the median in 2024 was 23.3% lower. Despite the recent
decline, the 2024 median remained 15.5% above its 2014 level. These
percentage changes are calculated from the annual medians, not from
paired individual state changes or national mortality rates.

The mean followed a similar pattern, increasing from 5.12 in 2014 to a
maximum of 8.53 in 2021 before falling to 6.51 in 2024. The mean
exceeded the median in each year, suggesting that higher-rate locations
pulled the mean upward.

Show R code

``` r

ggplot(annual_clean, aes(x = YEAR)) +
  geom_ribbon(aes(ymin = q1, ymax = q3),
              fill = "#357A9B", alpha = 0.18) +
  geom_line(aes(y = median_rate, color = "All available locations"),
            linewidth = 1) +
  geom_point(aes(y = median_rate, color = "All available locations"),
             size = 2.3) +
  geom_line(data = annual_balanced,
            aes(y = median_balanced, color = "45 complete locations"),
            linetype = "dashed", linewidth = 1) +
  scale_color_manual(values = c("All available locations" = "#215A78",
                                "45 complete locations" = "#B35C21"),
                     breaks = c("All available locations", "45 complete locations")) +
  scale_x_continuous(breaks = 2014:2024) +
  labs(title = "Homicide mortality over time",
       subtitle = "U.S. states and District of Columbia, 2014–2024",
       x = "Year", y = "Age-adjusted deaths per 100,000",
       color = NULL) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank())
```

![](homicide-analysis_files/figure-html/fig-temporal-1.png)

Figure 1: Annual homicide mortality medians and the middle 50% of
available location rates. The dashed line shows the median for the 45
complete locations.

The shaded area in the figure represents the 25th to 75th percentiles of
location rates, not a confidence interval. Its widening around 2020–2022
suggests that the rise in mortality was accompanied by increased
geographic variation.

#### Historical reference: 2005

Show R code

``` r

historical_summary <- summarise_rates(filter(homicide_clean, YEAR == 2005))
knitr::kable(
  historical_summary |> select(YEAR, n_valid, mean_rate, median_rate, IQR),
  digits = 2,
  col.names = c("Year", "Valid n", "Mean", "Median", "IQR"),
  caption = "Historical reference for 2005."
)
```

| Year | Valid n | Mean | Median |  IQR |
|-----:|--------:|-----:|-------:|-----:|
| 2005 |      47 |  6.1 |    5.8 | 4.15 |

Historical reference for 2005. {.table .caption-top}

In 2005, the median was 5.80 and the IQR was 4.15, based on 47 available
locations. The median was slightly higher than in 2014 and similar to
the 2024 median of 5.60. However, the missing intervening years and
differences in available locations prevent me from establishing a
continuous trend or making a fully paired comparison with 2005.

### Geographic differences in 2024

All 51 locations have an available rate in 2024, allowing a complete
cross-sectional comparison. DC had the highest reported rate (23.3),
followed by Mississippi (19.7) and Louisiana (15.2). New Hampshire (1.4)
and Idaho (1.8) had the lowest rates. Among states alone, Mississippi
had the highest rate. The differences are substantial, although rankings
for locations with small counts should be interpreted cautiously.

Show R code

``` r

geo_2024 <- homicide_main |>
  filter(YEAR == 2024) |>
  mutate(Label = if_else(Location == "District of Columbia", "DC", Location),
         Type = if_else(Label == "DC", "District of Columbia", "State"))

ggplot(geo_2024, aes(x = Death.Rate, y = reorder(Label, Death.Rate))) +
  geom_vline(xintercept = median(geo_2024$Death.Rate),
             linetype = "dashed", color = "grey40") +
  geom_segment(aes(x = 0, xend = Death.Rate,
                   yend = reorder(Label, Death.Rate)),
               color = "grey85", linewidth = 0.45) +
  geom_point(aes(color = Type), size = 2.2) +
  scale_color_manual(values = c("State" = "#215A78",
                                "District of Columbia" = "#B35C21")) +
  scale_x_continuous(limits = c(0, 25), breaks = seq(0, 25, 5)) +
  labs(title = "Geographic variation in homicide mortality, 2024",
       x = "Age-adjusted deaths per 100,000", y = NULL, color = NULL) +
  theme_minimal(base_size = 11) +
  theme(panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(), legend.position = "bottom")
```

![](homicide-analysis_files/figure-html/fig-geographic-1.png)

Figure 2: Age-adjusted homicide mortality rates in all 50 states and DC
in 2024. The vertical dashed line is the median across locations.

The rate and the number of deaths convey different information. For
example, California recorded 1,768 deaths in 2024 but had a rate of 4.5,
whereas Mississippi recorded 548 deaths and had a rate of 19.7. The
age-adjusted rate is the more appropriate outcome for comparing
mortality across populations of different sizes and age distributions.
DC is included as a separate location but differs from states in its
predominantly urban composition.

### Changes within individual locations

To determine whether the annual patterns reflect changes across many
locations or only a few, I calculate the difference in mortality rates
between paired years for each location. The following function
summarizes changes for any two endpoint years in a dataset with unique
location-year records.

Show R code

``` r

paired_changes <- function(dat, start_year, end_year) {
  dat |>
    filter(YEAR %in% c(start_year, end_year)) |>
    select(Location, YEAR, Death.Rate) |>
    pivot_wider(names_from = YEAR, values_from = Death.Rate,
                names_prefix = "rate_") |>
    transmute(
      Location,
      Start = .data[[paste0("rate_", start_year)]],
      End = .data[[paste0("rate_", end_year)]],
      Change = End - Start
    )
}

summarise_changes <- function(dat, start_year, end_year) {
  paired_changes(dat, start_year, end_year) |>
    summarise(
      Period = paste0(start_year, "–", end_year),
      Comparable = sum(!is.na(Change)),
      Increased = sum(Change > 0, na.rm = TRUE),
      Decreased = sum(Change < 0, na.rm = TRUE),
      Unchanged = sum(Change == 0, na.rm = TRUE),
      Median_change = median(Change, na.rm = TRUE)
    )
}

change_summary <- bind_rows(
  summarise_changes(homicide_main, 2014, 2024),
  summarise_changes(homicide_main, 2019, 2021),
  summarise_changes(homicide_main, 2021, 2024)
)

knitr::kable(change_summary, digits = 2,
             col.names = c("Period", "Comparable", "Increased", "Decreased",
                           "Unchanged", "Median change"),
             caption = "Within-location changes in deaths per 100,000 between endpoint years.")
```

| Period    | Comparable | Increased | Decreased | Unchanged | Median change |
|:----------|-----------:|----------:|----------:|----------:|--------------:|
| 2014–2024 |         48 |        40 |         7 |         1 |          1.40 |
| 2019–2021 |         48 |        45 |         2 |         1 |          1.90 |
| 2021–2024 |         48 |         6 |        42 |         0 |         -1.75 |

Within-location changes in deaths per 100,000 between endpoint years.
{.table .caption-top}

Between 2014 and 2024, 40 of 48 comparable locations (83.3%) experienced
an increase, while seven experienced a decrease and one was unchanged.
The median within-location change was +1.40 deaths per 100,000. This
paired result indicates that the long-term increase was not limited to a
small number of high-rate locations.

Between 2019 and 2021, 45 of 48 comparable locations (93.8%) experienced
increases, with a median change of +1.90. Between 2021 and 2024, 42 of
48 (87.5%) experienced decreases, with a median change of −1.75. Thus,
both the recent increase and subsequent decline were geographically
widespread. Although each period has 48 comparable locations, the sets
of locations are not necessarily identical. The median of individual
location changes also need not equal the difference between two annual
medians.

#### Illustrative state trajectories

I selected California, New York, Mississippi and Tennessee as examples
of contrasting state trajectories, consistent with the states explored
in the course’s homicide examples. These states are illustrative rather
than a representative sample of the United States.

Show R code

``` r

selected_states <- homicide_main |>
  filter(Location %in% c("CA", "NY", "MS", "TN")) |>
  mutate(State = recode(Location, CA = "California", NY = "New York",
                        MS = "Mississippi", TN = "Tennessee"))

ggplot(selected_states, aes(x = YEAR, y = Death.Rate, color = State)) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 2) +
  scale_color_manual(values = c("California" = "#0072B2", "New York" = "#009E73",
                                "Mississippi" = "#D55E00", "Tennessee" = "#8056A1")) +
  scale_x_continuous(breaks = 2014:2024) +
  labs(title = "Contrasting state mortality trajectories",
       x = "Year", y = "Age-adjusted deaths per 100,000", color = NULL) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank())

selected_endpoints <- selected_states |>
  filter(YEAR %in% c(2014, 2019, 2021, 2024)) |>
  select(State, YEAR, Death.Rate) |>
  pivot_wider(names_from = YEAR, values_from = Death.Rate) |>
  mutate(Change = `2024` - `2014`) |>
  select(State, `2014`, `2019`, `2021`, `2024`, Change) |>
  arrange(State)

knitr::kable(selected_endpoints, digits = 1,
             col.names = c("State", "2014", "2019", "2021", "2024", "2014–2024 change"),
             caption = "Selected state rates and long-term absolute changes.")
```

| State       | 2014 | 2019 | 2021 | 2024 | 2014–2024 change |
|:------------|-----:|-----:|-----:|-----:|-----------------:|
| California  |  4.6 |  4.5 |  6.4 |  4.5 |             -0.1 |
| Mississippi | 11.4 | 15.4 | 23.7 | 19.7 |              8.3 |
| New York    |  3.4 |  3.2 |  4.8 |  3.5 |              0.1 |
| Tennessee   |  6.5 |  9.2 | 12.2 | 10.0 |              3.5 |

Selected state rates and long-term absolute changes. {.table
.caption-top}

Figure 3: Annual homicide mortality rates in four illustrative states,
2014–2024.

![](homicide-analysis_files/figure-html/fig-state-trends-1.png)

Figure 4: Annual homicide mortality rates in four illustrative states,
2014–2024.

Mississippi’s rate increased from 11.4 in 2014 to 23.7 in 2021 and
remained at 19.7 in 2024, a net increase of 8.3 deaths per 100,000.
Tennessee’s net increase was 3.5. In contrast, California and New York
had relatively small net changes (−0.1 and +0.1, respectively). All four
states experienced declines between 2021 and 2024, but their long-term
trajectories differ substantially. These comparisons demonstrate why the
overall median alone cannot describe the experience of every state.

### Changes in geographic disparities

Show R code

``` r

knitr::kable(
  annual_clean |> select(YEAR, IQR, P90_P10), digits = 2,
  col.names = c("Year", "IQR", "P90–P10"),
  caption = "Absolute geographic disparities in deaths per 100,000."
)
```

| Year |  IQR | P90–P10 |
|-----:|-----:|--------:|
| 2014 | 3.45 |    5.29 |
| 2015 | 3.77 |    7.37 |
| 2016 | 4.65 |    7.40 |
| 2017 | 4.80 |    8.20 |
| 2018 | 4.12 |    8.68 |
| 2019 | 4.97 |    8.49 |
| 2020 | 5.50 |    9.96 |
| 2021 | 6.60 |   10.92 |
| 2022 | 5.90 |   10.46 |
| 2023 | 4.82 |    8.76 |
| 2024 | 4.35 |    7.50 |

Absolute geographic disparities in deaths per 100,000. {.table
.caption-top}

Show R code

``` r

dispersion_long <- annual_clean |>
  select(YEAR, IQR, P90_P10) |>
  pivot_longer(-YEAR, names_to = "Measure", values_to = "Spread") |>
  mutate(Measure = recode(Measure, IQR = "IQR", P90_P10 = "P90–P10"))

ggplot(dispersion_long, aes(x = YEAR, y = Spread, color = Measure)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_color_manual(values = c("IQR" = "#215A78", "P90–P10" = "#B35C21")) +
  scale_x_continuous(breaks = 2014:2024) +
  labs(title = "Changes in geographic disparities",
       x = "Year", y = "Difference in deaths per 100,000", color = NULL) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank())
```

![](homicide-analysis_files/figure-html/fig-dispersion-1.png)

Figure 5: Two measures of dispersion across available locations. Both
peaked in 2021.

The IQR increased from 3.45 in 2014 to 6.60 in 2021, then decreased to
4.35 in 2024. Similarly, the P90–P10 gap increased from 5.29 to
approximately 10.9 and then decreased to 7.50. Both measures indicate
that geographic disparities were greatest in 2021 and subsequently
narrowed, but did not return to their 2014 levels. These are absolute
differences in rates; the analysis does not establish whether relative
disparities followed the same pattern.

### Sensitivity analysis: complete locations

The balanced dataset includes 45 locations (44 states and DC) with
complete data for all 11 years, giving 495 observations. Maine, New
Hampshire, North Dakota, Rhode Island, Vermont and Wyoming are excluded
from this sensitivity analysis because they have at least one
unavailable rate during the study period. The primary analysis still
includes all available rates from these states.

Show R code

``` r

sensitivity_comparison <- annual_clean |>
  select(YEAR, n_valid, mean_rate, median_rate, IQR) |>
  left_join(annual_balanced, by = "YEAR") |>
  mutate(median_difference = median_rate - median_balanced,
         IQR_difference = IQR - IQR_balanced)

knitr::kable(
  sensitivity_comparison |>
    select(YEAR, n_valid, median_rate, median_balanced,
           median_difference, IQR, IQR_balanced),
  digits = 2,
  col.names = c("Year", "Valid n", "Primary median", "Balanced median",
                "Median difference", "Primary IQR", "Balanced IQR"),
  caption = "Available-location analysis compared with the same 45 locations in every year. Median difference is primary minus balanced."
)
```

| Year | Valid n | Primary median | Balanced median | Median difference | Primary IQR | Balanced IQR |
|---:|---:|---:|---:|---:|---:|---:|
| 2014 | 48 | 4.85 | 5.2 | -0.35 | 3.45 | 3.5 |
| 2015 | 48 | 5.55 | 5.6 | -0.05 | 3.77 | 3.4 |
| 2016 | 46 | 6.30 | 6.3 | 0.00 | 4.65 | 4.3 |
| 2017 | 45 | 6.50 | 6.5 | 0.00 | 4.80 | 4.8 |
| 2018 | 48 | 6.00 | 6.1 | -0.10 | 4.12 | 4.0 |
| 2019 | 50 | 5.60 | 5.9 | -0.30 | 4.97 | 5.4 |
| 2020 | 49 | 7.30 | 7.5 | -0.20 | 5.50 | 5.8 |
| 2021 | 48 | 7.30 | 8.1 | -0.80 | 6.60 | 6.6 |
| 2022 | 49 | 7.20 | 7.8 | -0.60 | 5.90 | 5.5 |
| 2023 | 50 | 6.50 | 6.8 | -0.30 | 4.82 | 5.3 |
| 2024 | 51 | 5.60 | 5.9 | -0.30 | 4.35 | 4.1 |

Available-location analysis compared with the same 45 locations in every
year. Median difference is primary minus balanced. {.table .caption-top}

The balanced analysis shows a similar overall pattern of increasing
mortality around 2020–2021 and declining mortality through 2024 (see the
dashed line in the first figure). Its median increased from 5.20 in 2014
to 8.10 in 2021, then decreased to 5.90 in 2024. Its IQR also peaked at
6.60 in 2021, matching the primary analysis.

The balanced median is generally higher than the primary median, with a
maximum absolute difference of 0.80 in 2021. This is consistent with the
exclusion of several lower-rate locations, though it does not identify
what their missing values would have been. The IQRs also differ somewhat
across individual years. The sensitivity analysis therefore supports the
broad timing of the trends, while showing that geographic coverage can
influence their magnitude. The balanced sample should not be interpreted
as representative of every state.

## Discussion

The results show that homicide mortality changed substantially over the
study period and that geographic variation changed alongside the typical
location-level rate. The increase between 2019 and 2021 occurred across
most comparable locations, rather than being driven only by a few
high-rate states. The subsequent decline was similarly widespread.
Nevertheless, the 2024 median and both measures of geographic dispersion
remained above their 2014 values. This suggests that the recent
improvement did not eliminate the longer-term differences in homicide
mortality.

The rise around 2020–2021 coincides with the COVID-19 pandemic period,
but the analysis cannot determine whether the pandemic or any specific
social or policy changes caused the increase. The contrasting
trajectories of Mississippi, Tennessee, California and New York
illustrate the importance of examining changes within individual states
as well as overall annual summaries. Prior research on firearm mortality
has also documented substantial variation by state and population group
([Goldstick et al. 2019](#ref-Goldstick2019); [Riddell et al.
2018](#ref-Riddell2018)). The present analysis extends the descriptive
comparison to the more recent homicide data available in the course
package, without attempting to reproduce the specific populations or
models used in those studies.

### Limitations and future directions

First, unavailable mortality rates are concentrated in locations with
low death counts. Reclassifying five questionable zeros avoids treating
them as genuine zero mortality, but their precise origin cannot be
established from the packaged dataset. The available-case and balanced
analyses provide a useful comparison, yet neither can fully address
informative missingness. The different reliability criteria used over
time may also affect comparability.

Second, the dataset contains no rate-specific standard errors,
confidence intervals, age-specific death counts or population
denominators. I cannot quantify the precision of individual rates,
reconstruct missing age-adjusted rates or compute a national
population-weighted estimate from these data. Small counts may produce
unstable rankings even when rates are reported. The summaries weight
each location equally, and DC is a relatively urban jurisdiction that
differs from states in its geographic composition. A useful extension
would compare results with and without DC.

Third, these are aggregate location-level data. Age adjustment addresses
age distribution but does not account for differences in socioeconomic
circumstances, firearm legislation, race and ethnicity, or other
population characteristics. Repeated observations from the same location
are also not independent. Accordingly, the findings do not establish
individual-level risk factors or causal effects. A richer longitudinal
dataset could support nonlinear models with location effects and
appropriate treatment of within-location dependence.

Finally, the absence of data for 2006–2013 prevents a continuous
analysis starting in 2005. The state examples and endpoint periods are
exploratory, and results may depend on the particular years and
locations included. Future work could use more detailed CDC WONDER
extracts, examine subgroups, and assess the precision of observed
differences. The companion firearm mortality analysis will compare
patterns across overlapping locations and years. The two outcomes
overlap but are not interchangeable: homicide includes nonfirearm
deaths, while firearm mortality also includes suicide and other
firearm-related deaths. Their rates should not be added or subtracted to
estimate mutually exclusive categories.

## Conclusion

Homicide mortality increased across most comparable U.S. locations
between 2019 and 2021 and declined across most between 2021 and 2024.
Geographic disparities peaked in 2021 and subsequently narrowed.
However, both the median rate and geographic dispersion remained above
2014 levels in 2024, and long-term changes varied substantially across
states. The overall pattern was supported by the analysis restricted to
complete locations. These results provide a descriptive foundation for
the companion firearm mortality analysis and for future research into
the factors associated with geographic differences in homicide
mortality.

## Data sources

- CDC, National Center for Health Statistics. [Homicide Mortality, Stats
  of the
  States](https://www.cdc.gov/nchs/state-stats/deaths/homicide.html).
  Updated March 4, 2026.
- CDC WONDER. [Underlying Cause of Death, 2018–2024: Data
  Documentation](https://wonder.cdc.gov/wonder/help/ucd-expanded.html).
  See the notes on unreliable rates and confidence intervals.
- BST260. [Project template and dataset
  documentation](https://vjcitn.github.io/bst260project-template/articles/instructions.html).
  The `cdcmurd` dataset is distributed with the course package and the
  [finalproject
  repository](https://github.com/a-l-i-c-e-CE605/finalproject).

## Acknowledgment of AI assistance

ChatGPT 6.2 was used for plotting in the creation of this qmd.

Prompt (I attached my half-done qmd file and final project link): Based
on the attached dataset, project instructions, and research proposal,
identify appropriate statistical visualizations that address my research
questions. Generate reproducible R code using ggplot2, suitable for
inclusion in my Quarto report. Label which section each plot should
belong to.

## References

Goldstick, Jason E., April Zeoli, Christina Mair, and Rebecca M.
Cunningham. 2019. “US Firearm-Related Mortality: National, State, and
Population Trends, 1999–2017.” *Health Affairs* 38 (10): 1646–52.
<https://doi.org/10.1377/hlthaff.2019.00258>.

Riddell, Corinne A., Sam Harper, Magdalena Cerdá, and Jay S. Kaufman.
2018. “Comparison of Rates of Firearm and Nonfirearm Homicide and
Suicide in Black and White Non-Hispanic Men, by U.S. State.” *Annals of
Internal Medicine* 168 (10): 712–20. <https://doi.org/10.7326/M17-2976>.
