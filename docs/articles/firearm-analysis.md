# Geographic and Temporal Patterns in Firearm Mortality

## Abstract

Firearm mortality varies substantially across the United States, and
changes in the overall distribution may conceal differences between
states. I examined CDC age-adjusted firearm mortality rates for the 50
states and the District of Columbia (DC), focusing on 2014–2024, and
compared them with homicide mortality rates from the companion analysis.
All 561 firearm mortality observations in the main study period were
available. The median rate across locations increased from 11.5 deaths
per 100,000 population in 2014 to 16.3 in 2021, then declined to 14.2 in
2024. Between 2019 and 2021, rates increased in 48 of 51 locations;
between 2021 and 2024, they decreased in 46. Geographic disparities also
widened: the interquartile range increased from 5.5 in 2014 to 9.0 in
2020 and remained above its 2014 level in 2024. Matching the firearm and
homicide datasets yielded 532 location-year observations with both rates
available. Annual correlations between the two outcomes were positive
throughout the study period, with a Pearson correlation of 0.694 in
2024. The results indicate a widespread rise and subsequent decline in
firearm mortality, with persistent geographic differences. These
descriptive findings do not identify the causes of changes or establish
an individual-level association between the two outcomes.

## Introduction

Firearm mortality is an important public health outcome that includes
deaths from several different causes, rather than homicide alone.
Previous research has documented substantial variation in firearm
mortality across states and demographic groups in the United States
([Goldstick et al. 2019](#ref-Goldstick2019)). Research comparing
firearm and nonfirearm homicide and suicide also highlights the
importance of distinguishing these outcomes when interpreting mortality
patterns ([Riddell et al. 2018](#ref-Riddell2018)). A decrease in
homicide mortality, for example, does not necessarily imply an
equivalent decrease in firearm mortality.

This article addresses the second research question in my [project
proposal](https://a-l-i-c-e-CE605.github.io/finalproject/articles/proposal.md):
**How is calendar year associated with the age-adjusted firearm
mortality rate across U.S. states, and how do these trends differ by
state?** It builds on the [companion homicide mortality
analysis](https://a-l-i-c-e-CE605.github.io/finalproject/articles/homicide-analysis.md)
while treating firearm mortality as a distinct outcome.

The investigation has four objectives:

1.  Describe the distribution of firearm mortality rates and its changes
    over time.
2.  Examine geographic differences in 2024 and changes within individual
    locations over the study period.
3.  Determine whether absolute differences in mortality rates across
    locations have widened or narrowed.
4.  Compare firearm and homicide mortality patterns using observations
    matched by location and year.

The first three objectives address firearm mortality independently. The
final objective puts these findings in the context of the homicide
analysis. Throughout, the goal is to describe patterns rather than
estimate causal effects.

## Data and methods

### Data provenance and study population

The main dataset is `cdcfiremort`, distributed with the [BST260 project
template](https://vjcitn.github.io/bst260project-template/articles/instructions.html)
and included in my [finalproject R
package](https://github.com/a-l-i-c-e-CE605/finalproject). Its original
source is the CDC National Center for Health Statistics (NCHS) [Firearm
Mortality](https://www.cdc.gov/nchs/state-stats/deaths/firearms.html)
page in *Stats of the States*. The page identifies the National Vital
Statistics System (NVSS) mortality data accessed through [CDC
WONDER](https://wonder.cdc.gov/) as the underlying source for the 2024
statistics. The mortality data originate from death certificates for
U.S. residents. The companion `cdcmurd` dataset comes from the
corresponding [Homicide
Mortality](https://www.cdc.gov/nchs/state-stats/deaths/homicide.html)
page.

I use the versions of both datasets bundled with `finalproject`, not a
fresh download of the CDC tables. This preserves the course data
snapshot and makes the analysis reproducible. The exact extraction date
and the historical extraction procedure are not documented in the
dataset columns; the CDC website may subsequently be updated. I
consulted the CDC source documentation on December 18, 2026, to verify
the rate definitions and their limitations.

The study population consists of residents of the 50 U.S. states and DC.
The unit of analysis is one location in one calendar year (a state-year
or DC-year). Calendar year is the main explanatory variable, treated as
an ordered numeric variable for plots and as a grouping variable for
annual summaries. The primary outcome is a continuous age-adjusted
firearm mortality rate per 100,000 population. Location is a categorical
grouping variable. In the comparison with homicide mortality, the two
rates are treated as paired location-level outcomes, not as a causal
exposure and response.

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

data("cdcfiremort", package = "finalproject")
data("cdcmurd", package = "finalproject")
```

| Original firearm variable | Description | Role in analysis |
|:---|:---|:---|
| `YEAR` | Calendar year | Main explanatory variable |
| `Location` | Full state name or District of Columbia | Geographic grouping variable |
| `Death.Rate` | Age-adjusted firearm deaths per 100,000 population | Primary outcome |
| `Deaths.` | Recorded number of firearm deaths | Data quality assessment and context |
| `URL` | Relative path to the CDC state statistics page | Source information |

Age adjustment helps make rates comparable across populations with
different age distributions. It does not adjust for all differences in
population characteristics. Death counts are retained for data quality
assessment, but they are not used to reconstruct age-adjusted rates or
to calculate an overall U.S. mortality rate.

### Step 1: Inspect data quality and coverage

Before examining temporal trends, I checked the dimensions, geographic
and temporal coverage, duplicate location-year keys, missing values and
unusual mortality rates. The following function can be applied to both
course datasets because it uses their shared year, location and rate
variables.

Show R code

``` r

check_coverage <- function(dat) {
  data.frame(
    Records = nrow(dat),
    Variables = ncol(dat),
    Locations = n_distinct(dat$Location),
    Years = n_distinct(dat$YEAR),
    Duplicate_keys = sum(duplicated(dat[c("YEAR", "Location")])),
    Missing_rates = sum(is.na(dat$Death.Rate))
  )
}

coverage <- bind_rows(
  Firearm = check_coverage(cdcfiremort),
  Homicide = check_coverage(cdcmurd),
  .id = "Dataset"
)
knitr::kable(coverage, caption = "Coverage of the two original course datasets.")
```

| Dataset  | Records | Variables | Locations | Years | Duplicate_keys | Missing_rates |
|:---------|--------:|----------:|----------:|------:|---------------:|--------------:|
| Firearm  |     612 |         5 |        51 |    12 |              0 |             0 |
| Homicide |     612 |         5 |        51 |    12 |              0 |            28 |

Coverage of the two original course datasets. {.table .caption-top}

Show R code

``` r

missing_values <- data.frame(
  Variable = names(cdcfiremort),
  Missing = colSums(is.na(cdcfiremort)),
  row.names = NULL
)
knitr::kable(missing_values,
             caption = "Missing values in the original firearm dataset.")
```

| Variable   | Missing |
|:-----------|--------:|
| YEAR       |       0 |
| Location   |       0 |
| Death.Rate |       0 |
| Deaths.    |       0 |
| URL        |       0 |

Missing values in the original firearm dataset. {.table .caption-top}

The firearm dataset contains 612 records, five variables and 51
locations. It covers 2005 and every year from 2014 through 2024, with 51
records per year. There are no duplicate location-year records or
missing values in any of its five variables. Across the full dataset,
mortality rates range from 2.1 to 33.9, and recorded death counts range
from 28 to 4,630.

Unlike the homicide dataset, the firearm dataset contains no zero or
negative mortality rates and no observations with fewer than 20 deaths.
I therefore do not need to impute or remove firearm mortality rates.
This does not imply that every rate has the same precision; the dataset
provides no rate-specific measures of uncertainty.

### Step 2: Harmonize the data and define the analysis period

The datasets differ in two important formatting details. The firearm
dataset uses `Deaths.` for the death count and full state names, whereas
the homicide dataset uses `Deaths` and state abbreviations (with
District of Columbia written out). Without harmonization, a join by
location and year would fail for most locations. I rename the firearm
death-count column and use a reusable function to translate both sets of
location names into two-letter identifiers, including DC. The original
location labels are retained for reference.

Show R code

``` r

standardize_location <- function(x) {
  lookup <- setNames(
    c(datasets::state.abb, datasets::state.abb, rep("DC", 5)),
    c(tolower(datasets::state.name), tolower(datasets::state.abb),
      "district of columbia", "dc", "d.c.", "washington dc", "washington, dc")
  )
  unname(lookup[tolower(trimws(x))])
}

firearm_raw <- cdcfiremort |>
  rename(Deaths = Deaths.) |>
  mutate(Location_original = Location,
         Location = standardize_location(Location))

homicide_raw <- cdcmurd |>
  mutate(Location_original = Location,
         Location = standardize_location(Location))

# Verify location identifiers and uniqueness of the matching keys.
stopifnot(
  !anyNA(firearm_raw$Location), !anyNA(homicide_raw$Location),
  !anyNA(firearm_raw$YEAR), !anyNA(homicide_raw$YEAR),
  !anyDuplicated(firearm_raw[c("YEAR", "Location")]),
  !anyDuplicated(homicide_raw[c("YEAR", "Location")]),
  is.numeric(firearm_raw$Death.Rate), is.numeric(firearm_raw$Deaths),
  all(is.finite(firearm_raw$Death.Rate)),
  all(firearm_raw$Death.Rate > 0), all(firearm_raw$Deaths >= 20)
)

# Apply the same rate-cleaning rule to both outcomes.
clean_rates <- function(dat) {
  dat |>
    mutate(Death.Rate = case_when(
      Death.Rate == 0 & Deaths > 0 ~ NA_real_,
      TRUE ~ Death.Rate
    ))
}

firearm_clean <- clean_rates(firearm_raw)
homicide_clean <- clean_rates(homicide_raw)

firearm_main <- firearm_clean |> filter(YEAR %in% 2014:2024)
homicide_reference <- homicide_clean |> filter(YEAR %in% 2014:2024)

stopifnot(
  identical(firearm_clean$Death.Rate, firearm_raw$Death.Rate),
  identical(firearm_clean$Deaths, firearm_raw$Deaths),
  identical(homicide_clean$Deaths, homicide_raw$Deaths)
)
```

For consistency, the cleaning function uses the same rule as the first
vignette: a recorded zero mortality rate with a positive death count is
treated as unavailable. This changes no firearm observations, but it
recodes five questionable homicide rates in the full homicide dataset.
The original packaged objects remain unchanged.

I use 2014–2024 as the main analysis period because these years form a
continuous sequence. The 2005 observations are reported as a separate
historical reference; no observations are available for 2006–2013, so I
do not interpolate across that gap.

Show R code

``` r

availability <- function(dat) {
  data.frame(Records = nrow(dat),
             Available = sum(!is.na(dat$Death.Rate)),
             Unavailable = sum(is.na(dat$Death.Rate)))
}

analysis_coverage <- bind_rows(
  `Firearm: full dataset` = availability(firearm_clean),
  `Firearm: 2014–2024` = availability(firearm_main),
  `Homicide: 2014–2024` = availability(homicide_reference),
  .id = "Dataset"
)
knitr::kable(analysis_coverage,
             caption = "Availability of mortality rates after harmonization and cleaning.")
```

| Dataset               | Records | Available | Unavailable |
|:----------------------|--------:|----------:|------------:|
| Firearm: full dataset |     612 |       612 |           0 |
| Firearm: 2014–2024    |     561 |       561 |           0 |
| Homicide: 2014–2024   |     561 |       532 |          29 |

Availability of mortality rates after harmonization and cleaning.
{.table .caption-top}

Show R code

``` r

firearm_completeness <- firearm_main |>
  group_by(Location) |>
  summarise(Years = n_distinct(YEAR),
            Unavailable = sum(is.na(Death.Rate)), .groups = "drop")

complete_locations <- firearm_completeness |>
  filter(Years == 11, Unavailable == 0) |>
  pull(Location)

stopifnot(setequal(complete_locations, c(datasets::state.abb, "DC")),
          nrow(firearm_main) == 51 * 11)
```

The main firearm analysis contains 561 valid observations (51 locations
for 11 years). Every location has a complete series. Consequently,
restricting this analysis to locations with complete mortality data
would produce exactly the same dataset and results. A separate
missing-data sensitivity analysis for the firearm outcome is
unnecessary. Missing homicide rates remain relevant to the matched
comparison later in this article.

### Step 3: Statistical analysis plan

I use a descriptive approach that follows the main objectives of the
proposal and is comparable to the homicide analysis. For each year, I
calculate the unweighted mean, standard deviation, median, first and
third quartiles, and minimum and maximum of the location-level mortality
rates. Each location has equal weight, so these summaries describe
geographic distributions rather than national population-weighted
mortality rates.

To assess changes within locations, I compare mortality rates at the
endpoints of three periods: 2014–2024 (the full main study period),
2019–2021 (the period around the observed increase), and 2021–2024 (the
subsequent period). I report the number of locations with increases,
decreases or unchanged recorded rates, and the median of the paired
absolute changes. These periods are exploratory and are not formal
change-point estimates.

To quantify absolute geographic disparities, I use the interquartile
range (IQR, the 75th percentile minus the 25th percentile) and the
P90–P10 gap (the 90th percentile minus the 10th percentile). The IQR
describes the spread of the central half of the distribution; P90–P10
describes a broader portion of it without relying exclusively on the
minimum and maximum. Both are measured in deaths per 100,000 population.

For the cross-outcome comparison, I match observations by location and
year, retain pairs with both rates available, and calculate annual
medians and Pearson and Spearman correlations. Pearson correlation
summarizes linear association; Spearman correlation summarizes monotonic
association using ranks. These are descriptive associations, not tests
of causal effects.

The proposal also considered an exploratory linear regression with
location indicators. The annual summaries show a non-monotonic
trajectory, including an increase around 2020–2021 and a subsequent
decline. A single linear calendar-year coefficient would conceal this
feature. I therefore prioritize annual distributions and within-location
comparisons rather than fit a single straight-line model. I do not
report hypothesis tests or confidence intervals for a regression
coefficient. A future model could allow nonlinear time effects,
location-specific trends and dependence among repeated observations. No
individual-level or additional state-level confounder adjustment is
possible using these variables alone.

The following function calculates annual statistics for any dataset with
the same year and rate structure. I use it for the full dataset and for
the main study period, keeping the statistical definitions consistent
with the first vignette.

Show R code

``` r

summarise_rates <- function(dat) {
  dat |>
    group_by(YEAR) |>
    summarise(
      n_locations = n_distinct(Location),
      n_valid = sum(!is.na(Death.Rate)),
      n_missing = sum(is.na(Death.Rate)),
      mean_rate = mean(Death.Rate, na.rm = TRUE),
      sd_rate = sd(Death.Rate, na.rm = TRUE),
      min_rate = if (n_valid > 0) min(Death.Rate, na.rm = TRUE) else NA_real_,
      q1 = quantile(Death.Rate, 0.25, na.rm = TRUE),
      median_rate = median(Death.Rate, na.rm = TRUE),
      q3 = quantile(Death.Rate, 0.75, na.rm = TRUE),
      max_rate = if (n_valid > 0) max(Death.Rate, na.rm = TRUE) else NA_real_,
      IQR = IQR(Death.Rate, na.rm = TRUE),
      P90_P10 = quantile(Death.Rate, 0.90, na.rm = TRUE) -
                quantile(Death.Rate, 0.10, na.rm = TRUE),
      .groups = "drop"
    )
}

firearm_annual <- summarise_rates(firearm_clean)
annual_main <- firearm_annual |> filter(YEAR %in% 2014:2024)

# Consistent formatting for the figures in this article.
report_theme <- theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(),
        legend.position = "bottom",
        plot.title = element_text(face = "bold"),
        plot.caption = element_text(hjust = 0))
rate_label <- "Age-adjusted deaths per 100,000 population"
```

## Results

### 1. Annual descriptive statistics and temporal trends

I first examine the annual distribution of firearm mortality rates to
identify the main temporal pattern before comparing individual
locations.

Show R code

``` r

knitr::kable(
  annual_main |>
    select(YEAR, n_valid, mean_rate, sd_rate, min_rate, q1,
           median_rate, q3, max_rate),
  digits = 2,
  col.names = c("Year", "Locations", "Mean", "SD", "Min", "Q1",
                "Median", "Q3", "Max"),
  caption = "Annual descriptive statistics for firearm mortality, 2014–2024. Rates are age-adjusted deaths per 100,000 population."
)
```

| Year | Locations |  Mean |   SD | Min |    Q1 | Median |    Q3 |  Max |
|-----:|----------:|------:|-----:|----:|------:|-------:|------:|-----:|
| 2014 |        51 | 11.45 | 4.11 | 2.6 |  9.20 |   11.5 | 14.70 | 19.2 |
| 2015 |        51 | 12.46 | 4.71 | 3.0 |  9.70 |   12.0 | 15.20 | 23.4 |
| 2016 |        51 | 13.07 | 4.88 | 3.4 | 10.15 |   12.9 | 17.25 | 23.3 |
| 2017 |        51 | 13.54 | 5.32 | 2.5 | 11.20 |   13.1 | 16.95 | 24.5 |
| 2018 |        51 | 13.45 | 5.18 | 3.3 | 10.60 |   13.1 | 17.10 | 22.9 |
| 2019 |        51 | 13.52 | 5.45 | 3.4 | 10.55 |   12.8 | 17.45 | 24.4 |
| 2020 |        51 | 15.27 | 6.18 | 3.4 | 11.40 |   14.4 | 20.40 | 28.6 |
| 2021 |        51 | 16.52 | 6.85 | 3.4 | 12.25 |   16.3 | 21.15 | 33.9 |
| 2022 |        51 | 15.78 | 6.23 | 3.1 | 12.10 |   15.6 | 19.95 | 29.6 |
| 2023 |        51 | 15.51 | 6.45 | 3.7 | 12.15 |   14.8 | 18.85 | 30.6 |
| 2024 |        51 | 14.61 | 5.90 | 3.7 | 11.70 |   14.2 | 18.80 | 28.0 |

Annual descriptive statistics for firearm mortality, 2014–2024. Rates
are age-adjusted deaths per 100,000 population. {.table .caption-top}

Show R code

``` r

ggplot(annual_main, aes(x = YEAR)) +
  geom_ribbon(aes(ymin = q1, ymax = q3), fill = "#0072B2", alpha = 0.18) +
  geom_line(aes(y = median_rate), color = "#0072B2", linewidth = 1) +
  geom_point(aes(y = median_rate), color = "#0072B2", size = 2.3) +
  scale_x_continuous(breaks = 2014:2024) +
  labs(title = "Temporal trends in firearm mortality",
       subtitle = "All 51 locations in every year",
       x = "Year", y = rate_label,
       caption = "Source: CDC/NCHS, cdcfiremort dataset.") +
  report_theme
```

![](firearm-analysis_files/figure-html/fig-temporal-1.png)

Figure 1: Annual medians and the middle 50% of firearm mortality rates
across the 50 states and DC. The shaded band describes geographic
variation, not a confidence interval.

The median firearm mortality rate increased from 11.5 in 2014 to 13.1 in
2017 and remained near 13 until 2019. It increased more sharply from
12.8 in 2019 to 16.3 in 2021, a rise of 27.3%. The median subsequently
fell to 14.2 in 2024, a decline of 12.9% from 2021. Despite this
decline, the 2024 median was 23.5% higher than the 2014 median. The
annual mean followed a similar broad pattern and also reached its
highest level in 2021. The rise and subsequent decline are therefore
visible in both measures of central tendency.

The shaded band shows how the distribution of rates across locations
changes over time. It is not a confidence interval for the median.
Because the same 51 locations are represented each year, the pattern is
not explained by a changing composition of locations in the firearm
dataset.

#### Historical reference: 2005

Show R code

``` r

knitr::kable(
  firearm_annual |>
    filter(YEAR == 2005) |>
    select(YEAR, n_valid, mean_rate, median_rate, q1, q3, IQR),
  digits = 2,
  col.names = c("Year", "Locations", "Mean", "Median", "Q1", "Q3", "IQR"),
  caption = "Firearm mortality in 2005, reported separately from the continuous study period."
)
```

| Year | Locations |  Mean | Median |   Q1 |   Q3 |  IQR |
|-----:|----------:|------:|-------:|-----:|-----:|-----:|
| 2005 |        51 | 11.06 |   10.8 | 8.25 | 13.8 | 5.55 |

Firearm mortality in 2005, reported separately from the continuous study
period. {.table .caption-top}

In 2005, the median rate was 10.8 and the IQR was 5.55. The median was
lower than in 2024, but the missing years from 2006 to 2013 prevent a
description of the intervening trajectory. I do not connect 2005 to 2014
in the time-series figure.

### 2. Geographic variation in 2024

Having described the overall temporal pattern, I next examine where
firearm mortality was relatively high or low in the most recent year of
the packaged dataset. A ranked dot plot displays the rates of all 51
locations and avoids focusing exclusively on the extremes.

Show R code

``` r

firearm_latest <- firearm_main |> filter(YEAR == 2024)

ggplot(firearm_latest,
       aes(x = Death.Rate, y = reorder(Location_original, Death.Rate))) +
  geom_vline(xintercept = median(firearm_latest$Death.Rate),
             linetype = "dashed", color = "grey45") +
  geom_point(color = "#0072B2", size = 2.2) +
  labs(title = "Geographic variation in firearm mortality, 2024",
       x = rate_label, y = NULL,
       caption = "Source: CDC/NCHS, cdcfiremort dataset.") +
  report_theme +
  theme(panel.grid.major.y = element_line(color = "grey90"),
        axis.text.y = element_text(size = 9))
```

![](firearm-analysis_files/figure-html/fig-geographic-1.png)

Figure 2: Firearm mortality rates in all 50 states and DC in 2024. The
dashed line indicates the median across locations.

In 2024, Mississippi had the highest reported rate (28.0), followed by
New Mexico (26.6), Alaska (24.4), Alabama (23.7), and Wyoming (23.4).
Hawaii (3.7), Massachusetts (3.8), New Jersey (4.0), New York (4.4), and
Rhode Island (4.6) had the lowest reported rates. The Mississippi rate
was approximately 7.6 times the Hawaii rate, illustrating substantial
geographic variation even after the decline from the 2021 peak in the
median.

These are rankings of reported age-adjusted rates, not rankings of
individual risk or statistical significance. The absence of confidence
intervals prevents a formal assessment of whether neighboring positions
in the ranking are meaningfully different.

### 3. Changes within individual locations

The annual median does not tell us whether changes are widespread or
concentrated in a few locations. To address this question, I calculate
differences in each location’s reported rates between the selected
endpoint years. This compares each location with itself rather than
comparing different groups of locations.

Show R code

``` r

firearm_changes <- firearm_main |>
  filter(YEAR %in% c(2014, 2019, 2021, 2024)) |>
  select(Location, YEAR, Death.Rate) |>
  pivot_wider(names_from = YEAR, values_from = Death.Rate,
              names_prefix = "rate_") |>
  mutate(change_2014_2024 = rate_2024 - rate_2014,
         change_2019_2021 = rate_2021 - rate_2019,
         change_2021_2024 = rate_2024 - rate_2021)

change_summary <- firearm_changes |>
  pivot_longer(cols = starts_with("change_"),
               names_to = "Period", values_to = "Change") |>
  group_by(Period) |>
  summarise(Available = sum(!is.na(Change)),
            Increased = sum(Change > 0, na.rm = TRUE),
            Decreased = sum(Change < 0, na.rm = TRUE),
            Unchanged = sum(Change == 0, na.rm = TRUE),
            Median_change = median(Change, na.rm = TRUE),
            .groups = "drop") |>
  mutate(Period = recode(Period,
                         change_2014_2024 = "2014–2024",
                         change_2019_2021 = "2019–2021",
                         change_2021_2024 = "2021–2024"))

knitr::kable(change_summary, digits = 2,
             col.names = c("Period", "Locations", "Increased", "Decreased",
                           "Unchanged", "Median paired change"),
             caption = "Changes within locations between selected endpoint years. Changes are in deaths per 100,000 population.")
```

| Period    | Locations | Increased | Decreased | Unchanged | Median paired change |
|:----------|----------:|----------:|----------:|----------:|---------------------:|
| 2014–2024 |        51 |        48 |         3 |         0 |                  3.2 |
| 2019–2021 |        51 |        48 |         2 |         1 |                  2.6 |
| 2021–2024 |        51 |         5 |        46 |         0 |                 -1.7 |

Changes within locations between selected endpoint years. Changes are in
deaths per 100,000 population. {.table .caption-top}

Between 2014 and 2024, firearm mortality increased in 48 of 51 locations
(94.1%), with a median within-location increase of 3.2 deaths per
100,000. Between 2019 and 2021, 48 locations experienced an increase,
two experienced a decrease, and one had no change in the reported rate.
The median paired increase was 2.6. Between 2021 and 2024, rates
decreased in 46 of 51 locations (90.2%), with a median paired change of
-1.7.

Both the rise and the later decline were therefore widespread, rather
than confined to a few high-rate locations. Nevertheless, the long-term
changes were not uniform: New Mexico experienced the largest increase
between 2014 and 2024 (+10.6), followed by Mississippi (+9.7) and DC
(+8.0). Only New Jersey (-1.3), California (-0.4), and North Dakota
(-0.1) had lower reported rates in 2024 than in 2014. Small changes
should be interpreted cautiously given the rounding and unknown
precision of the rates. The median paired change is calculated from
location-specific differences and is not the difference between the
annual medians.

#### Illustrative state trajectories

I examine the same four states as in the homicide vignette (California,
New York, Mississippi and Tennessee) to illustrate contrasting trends
while maintaining comparability between the two articles. These states
are examples rather than a representative sample or an exhaustive
classification of state trajectories.

Show R code

``` r

selected_states <- c("CA", "NY", "MS", "TN")
selected_names <- c(CA = "California", NY = "New York",
                    MS = "Mississippi", TN = "Tennessee")

state_trends <- firearm_main |>
  filter(Location %in% selected_states) |>
  mutate(State = factor(unname(selected_names[Location]),
                        levels = unname(selected_names)))

ggplot(state_trends, aes(x = YEAR, y = Death.Rate, color = State)) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 1.8) +
  scale_color_manual(values = c("California" = "#0072B2",
                                "New York" = "#009E73",
                                "Mississippi" = "#D55E00",
                                "Tennessee" = "#8056A1")) +
  scale_x_continuous(breaks = 2014:2024) +
  labs(title = "Contrasting state mortality trajectories",
       x = "Year", y = rate_label, color = NULL,
       caption = "Source: CDC/NCHS, cdcfiremort dataset.") +
  report_theme
```

![](firearm-analysis_files/figure-html/fig-state-trends-1.png)

Figure 3: Annual firearm mortality rates in four illustrative states,
2014–2024.

Show R code

``` r

knitr::kable(
  firearm_changes |>
    filter(Location %in% selected_states) |>
    mutate(State = unname(selected_names[Location])) |>
    select(State, rate_2014, rate_2019, rate_2021, rate_2024,
           change_2014_2024) |>
    arrange(State),
  digits = 1,
  col.names = c("State", "2014", "2019", "2021", "2024", "2014–2024 change"),
  caption = "Selected state mortality rates and absolute long-term changes."
)
```

| State       | 2014 | 2019 | 2021 | 2024 | 2014–2024 change |
|:------------|-----:|-----:|-----:|-----:|-----------------:|
| California  |  7.4 |  7.2 |  9.0 |  7.0 |             -0.4 |
| Mississippi | 18.3 | 24.2 | 33.9 | 28.0 |              9.7 |
| New York    |  4.2 |  3.9 |  5.4 |  4.4 |              0.2 |
| Tennessee   | 15.1 | 18.4 | 22.8 | 19.8 |              4.7 |

Selected state mortality rates and absolute long-term changes. {.table
.caption-top}

Mississippi’s rate increased from 18.3 in 2014 to 33.9 in 2021, then
fell to 28.0 in 2024. Tennessee’s rate increased from 15.1 to 19.8
between 2014 and 2024, also declining after 2021. In contrast,
California’s 2024 rate was slightly below its 2014 value (7.0 compared
with 7.4), while New York’s was slightly above (4.4 compared with 4.2).
All four states had lower rates in 2024 than in 2021, but their
long-term trajectories differed considerably.

### 4. Changes in geographic disparities

Changes in the typical location’s mortality rate and changes in
geographic variation are different questions. I therefore examine both
the IQR and P90–P10 gap over time rather than use the median alone to
assess geographic disparities.

Show R code

``` r

knitr::kable(
  annual_main |> select(YEAR, IQR, P90_P10),
  digits = 2,
  col.names = c("Year", "IQR", "P90–P10 gap"),
  caption = "Absolute geographic dispersion in firearm mortality rates, 2014–2024."
)
```

| Year |  IQR | P90–P10 gap |
|-----:|-----:|------------:|
| 2014 | 5.50 |        10.9 |
| 2015 | 5.50 |        13.8 |
| 2016 | 7.10 |        13.5 |
| 2017 | 5.75 |        16.2 |
| 2018 | 6.50 |        16.1 |
| 2019 | 6.90 |        16.8 |
| 2020 | 9.00 |        17.5 |
| 2021 | 8.90 |        18.5 |
| 2022 | 7.85 |        17.0 |
| 2023 | 6.70 |        17.3 |
| 2024 | 7.10 |        17.1 |

Absolute geographic dispersion in firearm mortality rates, 2014–2024.
{.table .caption-top}

Show R code

``` r

dispersion_long <- annual_main |>
  select(YEAR, IQR, P90_P10) |>
  pivot_longer(-YEAR, names_to = "Measure", values_to = "Gap") |>
  mutate(Measure = recode(Measure, P90_P10 = "P90–P10 gap"))

ggplot(dispersion_long, aes(x = YEAR, y = Gap, color = Measure)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_color_manual(values = c("IQR" = "#0072B2", "P90–P10 gap" = "#D55E00")) +
  scale_x_continuous(breaks = 2014:2024) +
  labs(title = "Changes in geographic disparities",
       x = "Year", y = "Difference in deaths per 100,000", color = NULL,
       caption = "Source: CDC/NCHS, cdcfiremort dataset.") +
  report_theme
```

![](firearm-analysis_files/figure-html/fig-dispersion-1.png)

Figure 4: Changes in two measures of absolute geographic disparities in
firearm mortality.

The IQR increased from 5.5 in 2014 to a maximum of 9.0 in 2020, remained
high at 8.9 in 2021, and declined to 7.1 in 2024. The P90–P10 gap
increased from 10.9 in 2014 to 18.5 in 2021, then fell to 17.1 in 2024.
Both measures remained above their 2014 levels, although their peaks
occurred in different years. This difference suggests that changes in
the central part of the distribution did not exactly coincide with
changes across its broader range.

The overall conclusion is that absolute geographic disparities widened
during the study period and had only partly narrowed by 2024. The recent
decline in the median rate did not eliminate these disparities. Because
both statistics describe absolute differences, the analysis does not
establish how relative geographic disparities changed.

### 5. Comparison with homicide mortality

The preceding results describe firearm mortality independently. I now
compare it with homicide mortality, as proposed, using matched locations
and years. Firearm mortality includes firearm suicides, firearm
homicides and other firearm-related deaths; homicide mortality includes
both firearm and nonfirearm homicides. The outcomes therefore overlap
but are not interchangeable. Neither their sum nor their difference
estimates a mutually exclusive cause-of-death category.

#### Match the two datasets

After harmonizing location names and the death count column, I check the
matching keys in both directions. I then retain only location-year
observations with both mortality rates available. Firearm data that lack
a corresponding usable homicide rate are excluded only from this
comparison, not from the preceding firearm analysis.

Show R code

``` r

keys <- c("YEAR", "Location")

unmatched_firearm <- anti_join(firearm_main, homicide_reference, by = keys)
unmatched_homicide <- anti_join(homicide_reference, firearm_main, by = keys)
stopifnot(nrow(unmatched_firearm) == 0, nrow(unmatched_homicide) == 0)

mortality_joined <- firearm_main |>
  select(YEAR, Location, firearm_rate = Death.Rate) |>
  inner_join(
    homicide_reference |> select(YEAR, Location, homicide_rate = Death.Rate),
    by = keys
  )

mortality_comparison <- mortality_joined |>
  filter(!is.na(firearm_rate), !is.na(homicide_rate))

matching_summary <- data.frame(
  Matched_keys = nrow(mortality_joined),
  Complete_pairs = nrow(mortality_comparison),
  Excluded_missing_rates = nrow(mortality_joined) - nrow(mortality_comparison),
  Unmatched_firearm_keys = nrow(unmatched_firearm),
  Unmatched_homicide_keys = nrow(unmatched_homicide)
)
knitr::kable(matching_summary,
             caption = "Matching and availability of paired mortality rates, 2014–2024.")
```

| Matched_keys | Complete_pairs | Excluded_missing_rates | Unmatched_firearm_keys | Unmatched_homicide_keys |
|---:|---:|---:|---:|---:|
| 561 | 532 | 29 | 0 | 0 |

Matching and availability of paired mortality rates, 2014–2024. {.table
.caption-top}

All 561 location-year keys match successfully. Of these, 532 have both
rates available; 29 are excluded because the cleaned homicide rate is
unavailable. The number of complete pairs varies from 45 to 51 per year.
Matching ensures that the firearm and homicide summaries within a given
year describe the same locations. It does not ensure that the set of
locations is identical across different years.

#### Compare temporal patterns on matched locations

Show R code

``` r

safe_cor <- function(x, y, method) {
  if (length(x) > 2 && sd(x) > 0 && sd(y) > 0) {
    cor(x, y, method = method)
  } else {
    NA_real_
  }
}

comparison_annual <- mortality_comparison |>
  group_by(YEAR) |>
  summarise(n_matched = n(),
            median_firearm = median(firearm_rate),
            median_homicide = median(homicide_rate),
            IQR_firearm = IQR(firearm_rate),
            IQR_homicide = IQR(homicide_rate),
            Pearson_r = safe_cor(firearm_rate, homicide_rate, "pearson"),
            Spearman_r = safe_cor(firearm_rate, homicide_rate, "spearman"),
            .groups = "drop")

knitr::kable(
  comparison_annual,
  digits = 3,
  col.names = c("Year", "Pairs", "Firearm median", "Homicide median",
                "Firearm IQR", "Homicide IQR", "Pearson r", "Spearman r"),
  caption = "Annual summaries and descriptive correlations among locations with both mortality rates available."
)
```

| Year | Pairs | Firearm median | Homicide median | Firearm IQR | Homicide IQR | Pearson r | Spearman r |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 2014 | 48 | 11.60 | 4.85 | 5.575 | 3.450 | 0.573 | 0.594 |
| 2015 | 48 | 12.05 | 5.55 | 5.400 | 3.775 | 0.630 | 0.672 |
| 2016 | 46 | 13.15 | 6.30 | 6.300 | 4.650 | 0.650 | 0.682 |
| 2017 | 45 | 13.40 | 6.50 | 5.900 | 4.800 | 0.679 | 0.711 |
| 2018 | 48 | 13.25 | 6.00 | 6.500 | 4.125 | 0.646 | 0.677 |
| 2019 | 50 | 12.95 | 5.60 | 7.175 | 4.975 | 0.696 | 0.695 |
| 2020 | 49 | 14.60 | 7.30 | 8.500 | 5.500 | 0.702 | 0.727 |
| 2021 | 48 | 16.40 | 7.30 | 7.850 | 6.600 | 0.725 | 0.726 |
| 2022 | 49 | 15.60 | 7.20 | 7.600 | 5.900 | 0.766 | 0.769 |
| 2023 | 50 | 14.50 | 6.50 | 6.500 | 4.825 | 0.786 | 0.766 |
| 2024 | 51 | 14.20 | 5.60 | 7.100 | 4.350 | 0.694 | 0.741 |

Annual summaries and descriptive correlations among locations with both
mortality rates available. {.table .caption-top style="width:100%;"}

Show R code

``` r

matched_trends <- comparison_annual |>
  select(YEAR, median_firearm, median_homicide) |>
  pivot_longer(-YEAR, names_to = "Outcome", values_to = "Median") |>
  mutate(Outcome = recode(Outcome, median_firearm = "Firearm mortality",
                          median_homicide = "Homicide mortality"))

ggplot(matched_trends, aes(x = YEAR, y = Median, color = Outcome)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2.2) +
  scale_color_manual(values = c("Firearm mortality" = "#0072B2",
                                "Homicide mortality" = "#D55E00")) +
  scale_x_continuous(breaks = 2014:2024) +
  labs(title = "Matched temporal trends for the two outcomes",
       subtitle = "45–51 complete location pairs per year",
       x = "Year", y = rate_label, color = NULL,
       caption = "Source: CDC/NCHS, cdcfiremort and cdcmurd datasets.") +
  report_theme
```

![](firearm-analysis_files/figure-html/fig-matched-trends-1.png)

Figure 5: Comparison of annual median firearm and homicide mortality
rates using the same available locations within each year.

Both outcomes show a rise around 2020–2021 and a decline through 2024.
The matched median firearm rate increased from approximately 11.6 in
2014 to 16.4 in 2021 before falling to 14.2 in 2024. The matched
homicide median increased from 4.85 in 2014 to 7.30 in 2021 and declined
to 5.60 in 2024. The homicide median also reached 7.30 in 2020. The two
outcomes thus share a broad temporal pattern, but their levels and
magnitudes of change differ. The matched firearm medians are not always
identical to the full-coverage firearm medians because the matched
analysis excludes some locations.

#### Examine the geographic association between outcomes

The correlations in the annual comparison table are positive in every
year. Pearson correlations range from 0.573 in 2014 to a maximum of
0.786 in 2023; the 2024 value is 0.694. Spearman correlations are also
positive, ranging from 0.594 to 0.769, with a value of 0.741 in 2024.
The coefficients suggest that locations with higher firearm mortality
often have higher homicide mortality, but they do not imply that the two
outcomes have the same geographic distribution. Changes in the annual
coefficients should not be interpreted as changes in a causal
relationship, particularly because the matched sample varies by year.

For 2024, all 51 locations have both rates available. A scatterplot
allows us to examine the relationship directly and identify locations
that do not follow the general pattern.

Show R code

``` r

matched_2024 <- mortality_comparison |> filter(YEAR == 2024)
labels_2024 <- matched_2024 |> filter(Location %in% c("MS", "DC", "WY", "AK"))

ggplot(matched_2024, aes(x = homicide_rate, y = firearm_rate)) +
  geom_point(color = "#0072B2", size = 2.5, alpha = 0.8) +
  geom_text(data = labels_2024, aes(label = Location),
            nudge_y = 0.9, size = 3.5, color = "grey25") +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.12))) +
  labs(title = "Firearm and homicide mortality in 2024",
       subtitle = sprintf("51 locations | Pearson r = %.3f; Spearman r = %.3f",
                          safe_cor(matched_2024$firearm_rate,
                                   matched_2024$homicide_rate, "pearson"),
                          safe_cor(matched_2024$firearm_rate,
                                   matched_2024$homicide_rate, "spearman")),
       x = "Age-adjusted homicide deaths per 100,000",
       y = "Age-adjusted firearm deaths per 100,000",
       caption = "Source: CDC/NCHS, cdcfiremort and cdcmurd datasets.") +
  report_theme
```

![](firearm-analysis_files/figure-html/fig-matched-scatter-1.png)

Figure 6: Geographic association between homicide and firearm mortality
rates in 2024. Each point is one state or DC; selected contrasting
locations are labeled for illustration.

Mississippi had high rates for both outcomes (28.0 firearm and 19.7
homicide deaths per 100,000). Wyoming had a relatively high firearm
mortality rate (23.4) but a much lower homicide rate (4.8). DC had a
higher homicide mortality rate (23.3) than firearm mortality rate
(19.7). These examples help explain why the geographic rankings differ
despite the positive overall association. They do not establish which
specific causes or intents account for those differences, because the
packaged datasets do not provide a mutually exclusive breakdown of
firearm and nonfirearm deaths by intent.

## Discussion

The main firearm analysis indicates that the rise in mortality around
2020–2021 was widespread across locations, as was the subsequent
decline. However, firearm mortality in 2024 remained elevated relative
to 2014 for 48 of 51 locations. The IQR and P90–P10 gap also remained
above their 2014 values. Taken together, the results suggest that the
recent decline did not reverse the longer-term increase or remove
substantial geographic disparities.

The comparison with homicide mortality provides additional context. Both
outcomes increased around the same period and subsequently declined, but
their magnitudes and geographic patterns were not identical. In
particular, locations such as Wyoming and DC illustrate why firearm
mortality should not be treated simply as another measure of homicide
mortality. This is consistent with the importance of distinguishing
death mechanisms and population groups emphasized in previous work
([Goldstick et al. 2019](#ref-Goldstick2019); [Riddell et al.
2018](#ref-Riddell2018)). The present analysis does not reproduce the
demographic stratification of those studies; instead, it describes
recent patterns using the aggregate course datasets.

The period of increasing mortality coincides with the COVID-19 pandemic,
but this temporal correspondence does not establish that the pandemic
caused the changes. The study does not measure changes in policies,
economic circumstances, access to firearms, mental health or other
potential explanatory factors. These questions would require additional
data and a different study design.

### Limitations and future directions

First, the analysis uses aggregate state-year and DC-year observations.
Age adjustment accounts for differences in age structure, but the data
do not permit adjustment for socioeconomic conditions, firearm
legislation, demographic composition or other state-specific and
time-varying factors. The unit of analysis is a geographic location
rather than an individual, so the findings should not be interpreted as
individual-level associations or causal effects. Repeated measurements
within locations are also not independent; no inferential model assuming
independent observations is fitted here.

Second, the dataset does not provide population denominators,
age-specific rates, standard errors or confidence intervals. Although
all firearm mortality rates are available, their precision may differ.
The CDC cautions that rankings based on small numbers of deaths may be
unstable. I report descriptive differences rather than statistical
significance. The annual summaries give each location equal weight, and
the inclusion of DC as a relatively urban jurisdiction may affect
geographic distributions. A future analysis could examine results
excluding DC and use more detailed NVSS data to assess uncertainty and
population-weighted trends.

Third, the cross-outcome comparison is restricted to complete pairs,
excluding 29 location-year observations because of unavailable homicide
rates. As shown in the companion homicide vignette, these unavailable
rates are concentrated in a small number of states with low death
counts. Although matching ensures comparable geographic coverage within
each year, it does not eliminate selection due to missing data or
changes in coverage across years. A useful extension would compare
correlations on the same complete set of locations throughout the
period. In addition, the two outcomes share firearm homicides, which may
contribute to their correlation. Without rates separated by death
mechanism and intent, the sources of this association cannot be
determined.

Finally, the packaged data omit 2006–2013, and the selected endpoint
periods and four state examples are exploratory. The analysis does not
estimate formal change points or adjust for multiple comparisons. Future
work could use a longer uninterrupted time series and nonlinear
longitudinal models with location-specific effects and appropriate
treatment of within-location dependence. A more detailed mortality
extract could also distinguish firearm homicide, firearm suicide and
other causes, allowing the geographic differences observed here to be
investigated more directly.

## Conclusion

Firearm mortality increased across most U.S. locations between 2014 and
2024, with a widespread rise between 2019 and 2021 and a widespread
decline between 2021 and 2024. Despite the decline, the 2024 median rate
and measures of absolute geographic disparity remained above their 2014
levels. The matched comparison with homicide mortality showed broadly
similar temporal patterns and positive geographic associations, but also
substantial differences between individual locations. These findings
support examining both outcomes separately and together, while
recognizing their overlapping definitions and the limits of aggregate
descriptive data.

## Data sources

- CDC, National Center for Health Statistics. [Firearm Mortality, Stats
  of the
  States](https://www.cdc.gov/nchs/state-stats/deaths/firearms.html).
  Updated March 3, 2026.
- CDC, National Center for Health Statistics. [Homicide Mortality, Stats
  of the
  States](https://www.cdc.gov/nchs/state-stats/deaths/homicide.html).
  Updated March 4, 2026.
- CDC WONDER. [Underlying Cause of Death: Data
  Documentation](https://wonder.cdc.gov/wonder/help/ucd-expanded.html).
- BST260. [Project template and dataset
  information](https://vjcitn.github.io/bst260project-template/articles/instructions.html).
  The datasets `cdcfiremort` and `cdcmurd` are distributed with the
  course package and included in the [finalproject
  repository](https://github.com/a-l-i-c-e-CE605/finalproject).

## Acknowledgment of AI assistance

ChatGPT6.2 was used for plot creation and data source + reference
organization. Prompt for creation plot (I attached my half-done qmd file
and final project link): Based on the attached dataset, project
instructions, and research proposal, identify appropriate statistical
visualizations that address my research questions. Label which section
each plot should belong to. Give me a qmd file with my analysis and all
appropriate plots.

Prompt for data source + reference: Help me organize a data resource and
well-formatted references section that will render will for my qmd.
Include these sources and other relevent sources that came up in our
discussion. Give me a code chunk to be pasted in my qmd:
https://www.cdc.gov/nchs/state-stats/deaths/firearms.html,
https://www.cdc.gov/nchs/state-stats/deaths/homicide.html,
https://wonder.cdc.gov/wonder/help/ucd-expanded.html.

## References

Goldstick, Jason E., April Zeoli, Christina Mair, and Rebecca M.
Cunningham. 2019. “US Firearm-Related Mortality: National, State, and
Population Trends, 1999–2017.” *Health Affairs* 38 (10): 1646–52.
<https://doi.org/10.1377/hlthaff.2019.00258>.

Riddell, Corinne A., Sam Harper, Magdalena Cerdá, and Jay S. Kaufman.
2018. “Comparison of Rates of Firearm and Nonfirearm Homicide and
Suicide in Black and White Non-Hispanic Men, by U.S. State.” *Annals of
Internal Medicine* 168 (10): 712–20. <https://doi.org/10.7326/M17-2976>.
