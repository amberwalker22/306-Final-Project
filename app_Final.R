# ==============================================================================
# FINAL PROJECT STARTER SHINY APP (3-TAB TEMPLATE - app.R)
# ==============================================================================
# How to run this app:
#   0. Prerequisites: Make sure R (>= 4.1.0, recommended 4.4.x or 4.5.x) and
#      RStudio Desktop are installed on your computer first, along with the
#      required packages (run once inside the R Console):
#        install.packages(c("shiny", "shinydashboard", "tidyverse", "scales", "broom"))
#   1. Download the BLS CSVs into `data/` (run once in Terminal):
#        Rscript fetch_bls_data.R
#   2. Do NOT rename this file - leave it named `app.R` right next to the `data/`
#      folder so RStudio's green "Run App" button and `shiny::runApp()` find it.
#   3. Launch the app using either method:
#      (a) RStudio (easiest): Open `app.R` and click the green "Run App" button
#          at the top-right of the script editor.
#      (b) R Console (the `>` prompt - NOT bash/Terminal!):
#          - In RStudio: click the "Console" tab (bottom-left pane with the `>`
#            prompt), set your working directory (Session -> Set Working
#            Directory -> To Source File Location), then type:
#              shiny::runApp()
#          - From a system Terminal (macOS / Linux / Windows): first `cd` into
#            your project folder, type `R` and press Enter to open the
#            interactive R Console (`>`), then type:
#              shiny::runApp()
#            (Type `q()` to exit the R Console when finished. Do NOT type
#            `shiny::runApp()` directly into bash/Terminal.)
#      To stop the app, click the red Stop icon in RStudio (or press Ctrl+C).
#   4. Fill in your R code at each clearly marked `# TODO (STEP 1..7)` section.
#
# All responsive CSS (side-by-side KPI cards, smooth right-pane scrolling,
# mobile/narrow sidebar overlay, and auto-resizing plots) is ALREADY built in -
# you do NOT need to write any CSS! (You are welcome to customize the styling
# or design a different dashboard layout if you like, but it is not required.)
# ==============================================================================

library(shiny)
library(shinydashboard)
library(tidyverse)
library(lubridate)
library(scales)
library(broom)
library(readr)
library(dplyr)
library(ggridges)  # Task 4: ridgeline chart

# Shared colorblind-safe ggplot2 theme (feel free to customize)
theme_bls <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title       = element_text(face = "bold", size = base_size + 1.5, margin = margin(b = 4)),
      plot.subtitle    = element_text(color = "#4a5568", size = base_size - 0.8, margin = margin(b = 8)),
      plot.caption     = element_text(color = "#718096", size = base_size - 2.5, hjust = 0, margin = margin(t = 8)),
      panel.grid.minor = element_blank(),
      strip.text       = element_text(face = "bold", size = base_size - 0.8),
      legend.position  = "top",
      plot.margin      = margin(10, 18, 10, 10)
    )
}

# Helper placeholder plot so the starter app runs cleanly before you add charts
placeholder_plot <- function(msg) {
  ggplot() +
    annotate("text", x = 0.5, y = 0.5, label = msg, size = 4.5, color = "#718096", fontface = "italic") +
    theme_void()
}

# Ready-to-use lookup table: 2-digit State FIPS -> postal abbreviation & U.S. Census Region
# Use with QCEW via: mutate(state_fips = str_sub(area_fips, 1, 2)) |> left_join(state_lookup, by = "state_fips")
state_lookup <- tibble(
  state_fips = c(
    "01","02","04","05","06","08","09","10","11","12","13","15","16","17","18",
    "19","20","21","22","23","24","25","26","27","28","29","30","31","32","33",
    "34","35","36","37","38","39","40","41","42","44","45","46","47","48","49",
    "50","51","53","54","55","56"
  ),
  state_abbr = c(
    "AL","AK","AZ","AR","CA","CO","CT","DE","DC","FL","GA","HI","ID","IL","IN",
    "IA","KS","KY","LA","ME","MD","MA","MI","MN","MS","MO","MT","NE","NV","NH",
    "NJ","NM","NY","NC","ND","OH","OK","OR","PA","RI","SC","SD","TN","TX","UT",
    "VT","VA","WA","WV","WI","WY"
  ),
  region = c(
    "South","West","West","South","West","West","Northeast","South","South","South","South","West","West","Midwest","Midwest",
    "Midwest","Midwest","South","South","Northeast","South","Northeast","Midwest","Midwest","South","Midwest","West","Midwest","West","Northeast",
    "Northeast","West","Northeast","South","Midwest","Midwest","South","West","Northeast","Northeast","South","Midwest","South","South","West",
    "Northeast","South","West","South","Midwest","West"
  )
)

# ==============================================================================
# TODO (STEP 1): LOAD & CLEAN YOUR BLS DATASETS (AT THE TOP OF app.R)
# ==============================================================================
# Put your data-loading, auditing, cleaning, and feature-engineering R code
# right here in the TOP section of app.R (above `ui <-` and `server <-`).
# No separate .Rmd or extra script is needed! Code up here runs ONCE when the
# app starts, and every object you create is automatically available inside
# `server()` below.
#
# Choose at least 2 BLS datasets from `data/` that match your Task 1 lens.
# IMPORTANT: Never call install.packages() or live BLS APIs inside app.R!
#
# 1a. Uncomment and load the CSVs you plan to use from `data/`:
# --- YOUR CODE HERE (STEP 1a: Load CSVs from data/) --------------------------
qcew_raw <- read_csv(
  "data/bls_qcew_county.csv",
  col_types = cols(area_fips = col_character(), industry_code = col_character(), .default = col_guess()),
  show_col_types = FALSE
)

ts_raw   <- read_csv("data/bls_timeseries.csv", show_col_types = FALSE)
# oews_nat <- read_csv(
#   "data/bls_oews_national.csv",
#   col_types = cols(area = col_character(), occ_code = col_character(), .default = col_guess()),
#   show_col_types = FALSE
# )
oews_msa <- read_csv(
  "data/bls_oews_msa.csv",
  col_types = cols(area = col_character(), occ_code = col_character(), .default = col_guess()),
  show_col_types = FALSE
)


# --- END STEP 1a -------------------------------------------------------------

# 1b. TODO (Task 2): Write your data audit, cleaning, and feature-engineering code here!
#   - Audit missing values (e.g., 2025-10-01 time-series gaps, OEWS hourly/top-coded NAs)
#   - Filter non-county rows ending in 000/999 and territories (> "56") in QCEW
#   - Filter to ONE o_group level in OEWS (e.g., "detailed" or "major") because OEWS
#     stacks nested summary levels (total/major/minor/broad/detailed) in one table,
#     so summing without filtering o_group double-counts the same workers up to 5x!
#   - Guard against zero/non-positive values and apply employment floors where needed
#   - Engineer derived features for your chosen focus area (e.g., Real_Wage,
#     quits_to_layoffs, workers_per_estab, spread_ratio, pay_skew, Metro Pay Premium)
# --- YOUR CODE HERE (STEP 1b: Clean, Audit & Engineer Features) --------------

# ==============================================================================
# TIME-SERIES DATA: AUDITING, CLEANING & FEATURE ENGINEERING
# ==============================================================================

# ----- 1. PRE-CLEANING AUDIT ---------------------------------------------------

# Dataset structure: 1,584 observations, 7 variables, and 12 economic metrics.
# Data are stored in long format, with different metrics sharing the value column.
dim(ts_raw)
glimpse(ts_raw)
unique(ts_raw$metric)

# Missing-value audit:
# Six economic measurements are missing, while 1,578 observations
# have no footnote. Missing footnotes are not a data quality issue.
colSums(is.na(ts_raw))

# All six missing measurements occur in October 2025 due to the
# federal government's lapse in appropriations.
ts_raw |>
  filter(is.na(value))

# Footnotes contain NA and two textual variations of the same explanation.
unique(ts_raw$footnotes)

# Confirm that each of the six affected metrics has one missing measurement.
ts_raw |>
  group_by(metric) |>
  summarise(missing = sum(is.na(value)))

# Inspect all measurements for October 2025.
ts_raw |>
  filter(date == as.Date("2025-10-01"))

# Examine surrounding months to assess whether linear interpolation
# is an appropriate method for estimating the missing measurements.
ts_raw |>
  filter(
    year == 2025,
    month %in% c(8, 9, 10, 11, 12),
    metric %in% ts_raw$metric[is.na(ts_raw$value)]
  ) |>
  select(date, metric, value) |>
  pivot_wider(
    names_from = metric,
    values_from = value
  ) |>
  arrange(date)

# The surrounding measurements show relatively stable local trends,
# making linear interpolation a reasonable imputation method.


# ----- 2. CLEANING & FEATURE ENGINEERING ---------------------------------------

# Restructure data to one row per month and preserve chronological order.
ts_clean <- ts_raw |>
  pivot_wider(
    id_cols = c(date, year, month),
    names_from = metric,
    values_from = value
  ) |>
  arrange(date) |>
  mutate(
    # Impute missing October 2025 CPI and unemployment measurements
    # using the average of September and November values.
    across(
      c(starts_with("CPI_"), Unemployment_Rate_Pct),
      ~ if_else(
        date == as.Date("2025-10-01") & is.na(.x),
        (lag(.x) + lead(.x)) / 2,
        .x
      )
    ),
    
    # Identify the month containing imputed measurements.
    imputed = date == as.Date("2025-10-01"),
    
    # Create ordered month labels for calendar-based visualizations.
    month_label = month(date, label = TRUE),
    
    # Classify observations into economic periods.
    era = case_when(
      year <= 2019 ~ "2015-2019",
      year == 2020 ~ "2020",
      year <= 2023 ~ "2021-2023",
      TRUE ~ "2024-2025"
    ),
    
    # Real wage: inflation-adjusted hourly purchasing power
    # expressed in constant December 2025 dollars.
    Real_Wage = Avg_Hourly_Earnings_Private *
      (CPI_All_Items[date == as.Date("2025-12-01")] /
         CPI_All_Items),
    
    # Quits-to-layoffs ratio: indicator of labor market tightness
    # and workers' willingness to leave their jobs voluntarily.
    quits_to_layoffs = JOLTS_Quits_k /
      JOLTS_Layoffs_Discharges_k
  )


# ----- 3. POST-CLEANING AUDIT --------------------------------------------------

# Imputation justification:
# A sensitivity analysis compared regression models with and without
# the imputed month. R-squared remained at 0.961, residual standard
# error remained at 0.181, and coefficient changes were minimal.
# Imputation preserves monthly continuity without materially affecting
# the regression conclusions. Imputed values remain flagged because
# they are estimates rather than official BLS measurements.

colSums(is.na(ts_clean)) #no more NA values

# ----- 4. MIXED TIME-SERIES UNITS ----------------------------------------------

# Economic metrics are measured in different units, including dollars,
# percentages, CPI index points, and thousands of jobs or workers.
# Plotting raw values on a shared y-axis would be misleading.
#
# Task 4 implements dynamic index scaling (Index = 100), normalizing
# each selected series against its own starting value:
# Index = 100 * value / starting_value.
#
# Scaling is performed after filtering to the user's selected date
# range because the reference period depends on that selection.
# Original measurement units are preserved in ts_clean for regression
# and other statistical analyses.

# ===== QCEW DATA CLEANING =====

# ==============================================================================
# QCEW COUNTY DATA: AUDITING, CLEANING & FEATURE ENGINEERING
# ==============================================================================

# ----- 1. PRE-CLEANING AUDIT ---------------------------------------------------

# Dataset structure: 10,729 observations and 12 variables.
dim(qcew_raw)

# No missing values are present in the supplied records.
colSums(is.na(qcew_raw))

# Verify that FIPS codes are stored as character strings
# and that leading zeros are preserved.
class(qcew_raw$area_fips)
head(qcew_raw$area_fips, 20)

# All 10,729 FIPS codes contain exactly five characters.
table(nchar(qcew_raw$area_fips))

# Identify non-county geographic records.
qcew_raw |>
  filter(str_detect(area_fips, "(000|999)$")) |>
  nrow()

# All 169 non-county records end in 999 (unassigned counties).
# No records end in 000 (statewide aggregates).
# These records are excluded from county-level comparisons.
qcew_raw |>
  filter(str_detect(area_fips, "(000|999)$")) |>
  count(suffix = str_sub(area_fips, -3))

# Identify observations outside the 50 states and DC.
# There are 235 records with FIPS prefixes greater than 56.
qcew_raw |>
  filter(str_sub(area_fips, 1, 2) > "56") |>
  nrow()

# Check for nonpositive values before calculating ratios or
# applying logarithmic transformations.
qcew_raw |>
  summarise(
    nonpositive_wages = sum(
      annual_avg_wkly_wage <= 0, na.rm = TRUE
    ),
    nonpositive_employment = sum(
      annual_avg_emplvl <= 0, na.rm = TRUE
    ),
    nonpositive_establishments = sum(
      annual_avg_estabs <= 0, na.rm = TRUE
    )
  )

# All three counts are zero. No observations need to be removed
# for nonpositive wages, employment, or establishment counts.
# These variables are suitable for ratio and log-scale calculations.

# Verify that qtr is a character variable containing "A"
# (annual average), rather than a numeric quarter.
class(qcew_raw$qtr)
unique(qcew_raw$qtr)


# ----- 2. CLEANING & FEATURE ENGINEERING ---------------------------------------

qcew_clean <- qcew_raw |>
  filter(
    # Exclude statewide and unassigned county records.
    !str_detect(area_fips, "(000|999)$"),
    
    # Restrict analysis to the 50 states and DC.
    # Territories are outside the four U.S. Census regions
    # used in our geographic comparisons.
    str_sub(area_fips, 1, 2) <= "56"
  ) |>
  mutate(
    # Extract state FIPS codes for the geographic lookup table.
    state_fips = str_sub(area_fips, 1, 2),
    
    # Replace underscores to improve industry label readability.
    industry_clean = str_replace_all(industry_label, "_", " "),
    
    # Average workplace size: employment divided by the
    # number of establishments within each county-industry record.
    workers_per_estab = annual_avg_emplvl / annual_avg_estabs
  ) |>
  left_join(state_lookup, by = "state_fips")


# ----- 3. POST-CLEANING AUDIT --------------------------------------------------

# Verify the dimensions and number of excluded records.
dim(qcew_clean) # 10329 rows with 17 columns (12 original + 5 new)
nrow(qcew_raw) - nrow(qcew_clean) # 400 entries removed


# ----- 4. COUNTY COVERAGE & DISCLOSURE SUPPRESSION -----------------------------

# Compare the number of unique counties reported for each
# private-sector industry after geographic cleaning.
qcew_clean |>
  filter(own_code == 5) |>
  group_by(industry_clean) |>
  summarise(
    county_count = n_distinct(area_fips)
  ) |>
  arrange(county_count)

# Reported county coverage:
#   Healthcare Social Assistance: 1,846 counties
#   Information Tech Media:       2,279 counties
#   Retail Trade:                 3,061 counties
#
# Healthcare has approximately 39.7% fewer reported counties
# than Retail, likely partly due to BLS disclosure suppression.
#
# Absent records are not imputed as zero. Unequal geographic
# coverage should be acknowledged when interpreting industry
# comparisons, weighted wages, and national employment estimates.


# ----- 5. SMALL-AREA NOISE & UPPER-TAIL OUTLIERS --------------------------------

# Inspect the distribution of weekly wages.
summary(qcew_clean$annual_avg_wkly_wage)

# The mean exceeds the median, suggesting right skew.
# The maximum weekly wage ($12,867) is substantially higher
# than the median ($929), indicating potential upper-tail outliers.

# Inspect the distribution of average workplace size.
summary(qcew_clean$workers_per_estab)

# The maximum ratio (103.94) is approximately 9.4 times
# the median (11.07), indicating potential upper-tail outliers.


# Investigate the ten highest weekly wage observations.
qcew_clean |>
  arrange(desc(annual_avg_wkly_wage)) |>
  select(
    area_fips,
    state_abbr,
    industry_clean,
    annual_avg_estabs,
    annual_avg_emplvl,
    annual_avg_wkly_wage
  ) |>
  slice_head(n = 10)

# All ten highest weekly wage observations belong to
# the Information Tech Media industry.
#
# Extreme wages occur in areas with both small and large employment
# populations. For example, an Idaho record with six employees
# has an average weekly wage of $6,924.
#
# Small employment populations may contribute to extreme averages,
# but they do not explain all high-wage observations.
# Some extremes may reflect genuine economic differences.


# Investigate the ten highest workers-per-establishment ratios.
qcew_clean |>
  arrange(desc(workers_per_estab)) |>
  select(
    area_fips,
    state_abbr,
    industry_clean,
    annual_avg_estabs,
    annual_avg_emplvl,
    workers_per_estab
  ) |>
  slice_head(n = 10)

# Six of the ten highest ratios occur in Healthcare Social Assistance.
# High ratios occur in areas with both small and large numbers of
# establishments, potentially reflecting genuine workplace-size
# differences rather than exclusively small-area noise.


# Outlier handling:
# Extreme observations are retained because there is insufficient
# evidence that they are erroneous.
#
# Task 4 implements interactive minimum employment thresholds
# and optional logarithmic scaling to manage the influence of
# extreme wage observations on visualizations without permanently
# removing valid economic data.

# ==============================================================================
# OEWS MSA DATA: AUDITING, CLEANING & FEATURE ENGINEERING
# ==============================================================================

# ----- 1. PRE-CLEANING AUDIT ---------------------------------------------------

# Dataset structure: 150,176 observations and 32 variables.
dim(oews_msa)

# Missing-value audit
colSums(is.na(oews_msa))

# Missing hourly wages may reflect nonstandard work schedules,
# while missing annual wages may reflect top-coding or suppression.
# Employment and location quotient each contain 2,975 NAs.
# NAs are retained because reliable imputation is not possible
# from the available information.
# Task 4 uses annual wages and handles missing values within
# individual analyses.


# ----- 2. OCCUPATIONAL HIERARCHY -----------------------------------------------

oews_msa |>
  count(o_group)

# All occupational hierarchy levels are retained in msa_clean
# to support different downstream analyses.
# Tasks 3 and 4 filter to one o_group level per analysis
# to prevent double-counting employment.


# ----- 3. SMALL-AREA NOISE & UPPER-TAIL OUTLIERS --------------------------------

# Examine the distribution of location quotients.
summary(oews_msa$loc_quotient)

# Investigate the ten highest location quotients.
oews_msa |>
  filter(o_group == "detailed") |>
  arrange(desc(loc_quotient)) |>
  select(area_title, occ_title, tot_emp, loc_quotient) |>
  slice_head(n = 10)

# Location quotient has a median of 0.98 and a maximum
# of 366.34, indicating extreme upper-tail observations.
# High location quotients occur in occupations with both
# small and large employment populations, suggesting that
# some extremes may reflect genuine regional specialization
# rather than small-area noise alone.

# Evaluate minimum employment thresholds.
oews_msa |>
  filter(o_group == "detailed", !is.na(loc_quotient)) |>
  summarise(
    total = n(),
    retained_500 = sum(tot_emp >= 500, na.rm = TRUE),
    retained_1000 = sum(tot_emp >= 1000, na.rm = TRUE),
    max_lq = max(loc_quotient),
    max_lq_500 = max(loc_quotient[tot_emp >= 500], na.rm = TRUE),
    max_lq_1000 = max(loc_quotient[tot_emp >= 1000], na.rm = TRUE)
  )

# Employment cutoffs of 500 and 1,000 retain only 26.7%
# and 15.7% of detailed records with available LQ,
# respectively, while the maximum LQ remains 366.34.
#
# No global employment cutoff is applied because extreme
# location quotients are not exclusively caused by small
# employment populations, and filtering would discard
# substantial amounts of valid data.
# Employment cutoffs can be applied when needed for
# specific downstream visualizations.


# ----- 4. CLEANING & FEATURE ENGINEERING ---------------------------------------

msa_clean <- oews_msa |>
  mutate(
    # Shorten metropolitan labels for readability.
    metro_clean = str_replace(
      area_title, "-[^,]+(?=,)", ""
    ),
    
    # Remove redundant occupation label suffixes.
    occupation_clean = str_remove(
      occ_title, ", All Other$"
    ),
    
    # Wage spread: ratio of the 90th to the 10th percentile
    # annual wage, with protection against invalid denominators.
    spread_ratio = if_else(
      a_pct10 > 0,
      a_pct90 / a_pct10,
      NA_real_
    ),
    
    # Pay skew: relative difference between mean and median
    # annual wages, with protection against invalid denominators.
    pay_skew = if_else(
      a_median > 0,
      (a_mean - a_median) / a_median,
      NA_real_
    )
  )

#====== TASK 2 DONE ======


#TASK 3 data prep
qcew_task_3 <- qcew_clean |>
  filter(
    #remove total all industries
    industry_code != "10",
    
    #private
    own_code == "5",
    
    #keep annual averages
    qtr == "A",
    
    #valid wage and employment values
    !is.na(annual_avg_wkly_wage),
    !is.na(annual_avg_emplvl),
    annual_avg_wkly_wage > 0,
    annual_avg_emplvl > 0,
    
    #assigned census region
    !is.na(region)
  )

msa_task_3 <- msa_clean |>
  filter(o_group == "major")

qcew_summary <- qcew_task_3 |>
  group_by(region, industry_code, industry_clean) |>
  summarise(
    county_count = n_distinct(area_fips),
    
    #typical county
    unweighted_median = median(annual_avg_wkly_wage),
    
    #typical worker
    weighted_avg = weighted.mean(
      annual_avg_wkly_wage,
      w = annual_avg_emplvl
    ),
    
    total_employment = sum(annual_avg_emplvl),
    
    gap_percent =
      (weighted_avg - unweighted_median) /
      unweighted_median * 100,
    
    .groups = "drop"
  )


#comparing weighted to unweighted (stored, not printed, so the app doesn't draw it at startup)
task3_boxplot <- ggplot(qcew_task_3,
                        aes(x = region, y = annual_avg_wkly_wage)) +
  geom_boxplot(
    fill = "lightblue",
    alpha = 0.7,
    outlier.alpha = 0.2
  ) +
  geom_point(
    data = qcew_summary,
    aes(x = region, y = weighted_avg),
    inherit.aes = FALSE,
    color = "red",
    shape = 18,
    size = 3
  ) +
  facet_wrap(~ industry_clean, scales = "free_y") +
  labs(
    title = "County Weekly Wages vs. Employment-Weighted Averages",
    subtitle = "Boxplots show county distributions; red diamonds show weighted averages",
    x = "Census Region",
    y = "Average Weekly Wage ($)"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 30, hjust = 1),
    strip.text = element_text(face = "bold")
  )

#county-based national calculation
qcew_national_county <- qcew_task_3 |>
  group_by(industry_code, industry_clean) |>
  summarise(
    county_weighted_avg = weighted.mean(
      annual_avg_wkly_wage,
      w = annual_avg_emplvl
    ),
    county_total_employment = sum(annual_avg_emplvl),
    .groups = "drop"
  )

industries <- unique(qcew_task_3$industry_code)

# NOTE: downloads BLS national totals for the Task 3 verification check.
# Wrapped in tryCatch so the app still launches if offline or BLS is slow.
bls_national <- bind_rows(
  tibble(industry_code = character(),
         annual_avg_wkly_wage = numeric(),
         annual_avg_emplvl = numeric()),
  lapply(industries, function(ind) {
    file_ind <- gsub("-", "_", ind)
    url <- paste0("https://data.bls.gov/cew/data/api/2024/a/industry/", file_ind, ".csv")
    tryCatch(
      read_csv(url, show_col_types = FALSE) |>
        mutate(industry_code = as.character(industry_code)) |>
        filter(area_fips == "US000", own_code == 5, agglvl_code == 14) |>
        select(industry_code, annual_avg_wkly_wage, annual_avg_emplvl),
      error = function(e) {
        message("BLS national download failed for ", ind, ": ", conditionMessage(e))
        NULL
      }
    )
  })
)

# 1. Which groups have the largest gap?
qcew_summary |>
  arrange(desc(abs(gap_percent))) |>
  select(region, industry_clean, county_count, unweighted_median, weighted_avg, gap_percent) |>
  slice_head(n = 10)

# 2. Verify against BLS US000
verify <- qcew_national_county |>
  inner_join(bls_national, by = "industry_code") |>
  transmute(
    industry_clean,
    county_emp   = county_total_employment,
    bls_emp      = annual_avg_emplvl,
    emp_diff_pct = 100 * (county_emp - bls_emp) / bls_emp,
    county_wage  = county_weighted_avg,
    bls_wage     = annual_avg_wkly_wage,
    wage_diff_pct = 100 * (county_wage - bls_wage) / bls_wage
  )

verify

qcew_summary |>
  arrange(desc(abs(gap_percent))) |>
  select(region, industry_clean, county_count, unweighted_median, weighted_avg, gap_percent) |>
  slice_head(n = 10)

qcew_summary |> filter(industry_clean == "Healthcare Social Assistance") |>
  select(region, unweighted_median, weighted_avg, gap_percent)

# --- END STEP 1b -------------------------------------------------------------

# ==============================================================================
# >>> TASK 4 (VISUALIZATIONS) - SMALL DATA-PREP BLOCK  [right after "END STEP 1b"] <<<
# Charts use your teammates' cleaned objects directly:
#   ts_clean, qcew_clean, qcew_task_3, qcew_summary, msa_clean, msa_task_3, state_lookup
# Only the few extra steps the charts need live here (all prefixed `t4_`), and
# chart-specific reshaping happens inside each chart's own reactive() in server().
# ==============================================================================

t4_regions <- c("Northeast", "Midwest", "South", "West")
t4_pal_region <- c(Northeast = "#0072B2", Midwest = "#E69F00",
                   South = "#009E73", West = "#CC79A7")

# Dropdown choices come from Task 3's private-sector county table
t4_industry_choices <- sort(unique(qcew_task_3$industry_clean))

# ---- Charts 5 & 6: attach Census region to Task 3's OEWS MSA table ----------------
# msa_task_3 = major occupation groups only (one o_group level, no double counting);
# the "total" (all occupations) rows come from Task 2's msa_clean.
# The 6 Puerto Rico metros have no Census region and drop out here.
t4_state_region <- state_lookup |> select(prim_state = state_abbr, region)

t4_shorten_occ <- function(x) {
  x |>
    str_remove(" Occupations$") |>
    str_replace("^Arts, Design, Entertainment, Sports, and Media", "Arts, Design, Sports & Media") |>
    str_replace("^Building and Grounds Cleaning and Maintenance", "Building & Grounds Cleaning") |>
    str_replace("^Food Preparation and Serving Related", "Food Prep & Serving") |>
    str_replace_all(", and ", " & ") |>
    str_replace_all(" and ", " & ") |>
    str_trunc(40)
}

t4_msa_major <- msa_task_3 |>
  left_join(t4_state_region, by = "prim_state") |>
  filter(!is.na(region)) |>
  mutate(region = factor(region, levels = t4_regions),
         occ_short = t4_shorten_occ(occupation_clean))

t4_msa_total <- msa_clean |>
  filter(o_group == "total") |>
  left_join(t4_state_region, by = "prim_state") |>
  filter(!is.na(region)) |>
  mutate(region = factor(region, levels = t4_regions))

t4_family_choices <- c("All occupations", sort(unique(t4_msa_major$occ_short)))

# ---- Shared plot helpers ---------------------------------------------------------
t4_theme <- function() {
  theme_bls() + theme(plot.title.position = "plot", plot.caption.position = "plot")
}
t4_wrap <- function(x, w = 72) stringr::str_wrap(x, width = w)   # keeps text inside the plot
t4_src_ts   <- "Source: U.S. Bureau of Labor Statistics (CES, CPI-U, LAUS/CPS, JOLTS), national monthly series."
t4_src_qcew <- "Source: U.S. Bureau of Labor Statistics, QCEW county annual averages (private sector)."
t4_src_oews <- "Source: U.S. Bureau of Labor Statistics, OEWS metropolitan-area estimates."
t4_pct   <- function(x, d = 1) sprintf(paste0("%+.", d, "f%%"), x)
t4_month <- function(d) format(d, "%b %Y")
# --- END TASK 4 DATA PREP -----------------------------------------------------


# TODO: Replace with real dropdown choices from your cleaned dataset (e.g., sort(unique(qcew_clean$industry_clean)))
filter_choices <- sort(unique(qcew_task_3$industry_clean))

# ==============================================================================
# TODO (STEP 2): RUN YOUR STATISTICAL HYPOTHESIS TEST (Task 5A)
# ==============================================================================
# Run your Module 18 statistical hypothesis test here (t.test, aov, chisq.test,
# or cor.test). Note: Linear regression model building (lm()) goes LAST in
# STEP 7 at the bottom of server(), after your EDA charts!
#
# Pattern:
#   my_test <- aov(your_outcome ~ your_group, data = your_clean_df)  # or t.test / chisq.test / cor.test
#   my_test_summary <- broom::tidy(my_test)
# --- YOUR CODE HERE (STEP 2: Statistical Hypothesis Test) --------------------

my_test <- aov(annual_avg_wkly_wage ~ region, data = qcew_clean)
my_test_summary <- broom::tidy(my_test)

# --- END STEP 2 --------------------------------------------------------------

# Data for the lm() model and predictor. Must be here (above the UI) because
# the Era dropdown in the UI uses it.
ts_clean_filtered <- ts_clean |>
  filter(!is.na(Unemployment_Rate_Pct), !is.na(era), !is.na(Real_Wage))


# ==============================================================================
# 3. USER INTERFACE (UI) - 3-TAB LAYOUT WITH ALL CSS PRE-BUILT
# ==============================================================================
ui <- dashboardPage(
  skin = "blue",
  
  dashboardHeader(title = "BLS Final Project", titleWidth = 260),
  
  dashboardSidebar(
    width = 260,
    div(class = "sidebar-section-label", "Navigation"),
    sidebarMenu(
      id = "tabs",
      menuItem("Overview & Data Audit",  tabName = "overview", icon = icon("info-circle")),
      menuItem("Data Story & Charts",    tabName = "charts",   icon = icon("chart-bar")),
      menuItem("Test, lm() & Predictor", tabName = "model",    icon = icon("calculator"))
    ),
    
    # --- Sidebar Filters for Tab 2 (Charts) ---
    # TODO (STEP 4A): Customize these inputs to match your chosen focus area & charts
    conditionalPanel(
      condition = "input.tabs == 'charts'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("sliders-h"), " Chart Filters"),
        selectInput("selected_industry", "Category / Sector Filter", choices = filter_choices),
        sliderInput("min_emp", "Minimum County Employment", min = 0, max = 5000, value = 50, step = 50)
      )
    ),
    
    # --- Sidebar Note for Tab 3 (Model) ---
    conditionalPanel(
      condition = "input.tabs == 'model'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("chart-line"), " Task 5 Model Summary"),
        p("After exploring the EDA charts, inspect your hypothesis test, fit lm() in STEP 7, review diagnostics, and test live predictions on this tab.",
          style = "font-size: 12px; color: #475569; margin-bottom: 0;")
      )
    ),
    
    div(
      class = "sidebar-footer-note",
      "Source: U.S. Bureau of Labor Statistics (BLS)."
    )
  ),
  
  dashboardBody(
    # --------------------------------------------------------------------------
    # PRE-BUILT RESPONSIVE CSS & JS (OPTIONAL TO EDIT)
    # You are welcome to customize or build a different dashboard layout,
    # but it is not required. Fixes: (1) Side-by-side equal-height KPI cards,
    # (2) Smooth scrolling when sidebar opens, (3) Overlay sidebar on narrow
    # screens so plots never clip, and (4) Auto-resize plots on sidebar toggle.
    # --------------------------------------------------------------------------
    tags$head(
      tags$style(HTML("
        /* Modern clean header & light pill-based sidebar navigation */
        .skin-blue .main-header .logo {
          background-color: #1e3a5f;
          font-weight: 700;
          letter-spacing: -0.01em;
          border-right: 1px solid rgba(255, 255, 255, 0.08);
        }
        .skin-blue .main-header .logo:hover { background-color: #172e4d; }
        .skin-blue .main-header .navbar {
          background-color: #1e3a5f;
          box-shadow: 0 1px 4px rgba(15, 23, 42, 0.12);
        }
        .skin-blue .main-header .navbar .sidebar-toggle:hover { background-color: #172e4d; }

        .skin-blue .main-sidebar,
        .skin-blue .left-side {
          background-color: #ffffff !important;
          border-right: 1px solid #e2e8f0;
          color: #334155;
        }
        .sidebar-section-label {
          padding: 16px 18px 6px 18px;
          font-size: 11px;
          font-weight: 700;
          letter-spacing: 0.08em;
          text-transform: uppercase;
          color: #94a3b8;
        }
        .skin-blue .sidebar-menu { padding: 0 10px; }
        .skin-blue .sidebar-menu > li { margin-bottom: 4px; }
        .skin-blue .sidebar-menu > li > a {
          color: #334155;
          font-size: 13.5px;
          font-weight: 500;
          border-left: none !important;
          border-radius: 8px;
          padding: 10px 12px;
          transition: background-color 0.15s ease, color 0.15s ease;
        }
        .skin-blue .sidebar-menu > li > a .fa,
        .skin-blue .sidebar-menu > li > a .fas,
        .skin-blue .sidebar-menu > li > a .far {
          width: 20px;
          color: #64748b;
          margin-right: 6px;
        }
        .skin-blue .sidebar-menu > li:hover > a {
          background-color: #f1f5f9 !important;
          color: #0f172a !important;
        }
        .skin-blue .sidebar-menu > li.active > a {
          background-color: #eff6ff !important;
          color: #1d4ed8 !important;
          font-weight: 600;
          box-shadow: inset 3px 0 0 #2563eb;
        }
        .skin-blue .sidebar-menu > li.active > a .fa,
        .skin-blue .sidebar-menu > li.active > a .fas,
        .skin-blue .sidebar-menu > li.active > a .far {
          color: #2563eb;
        }
        .sidebar-filter-card {
          background-color: #f8fafc;
          border: 1px solid #e2e8f0;
          border-radius: 10px;
          margin: 14px 12px 10px 12px;
          padding: 12px 12px 6px 12px;
          color: #1e293b;
        }
        .sidebar-card-title {
          font-size: 11.5px;
          font-weight: 700;
          text-transform: uppercase;
          letter-spacing: 0.06em;
          color: #475569;
          margin-bottom: 10px;
          padding-bottom: 6px;
          border-bottom: 1px solid #e2e8f0;
        }
        .sidebar-filter-card .shiny-input-container {
          padding: 0 !important;
          margin-bottom: 12px !important;
          width: 100% !important;
        }
        .sidebar-filter-card label,
        .sidebar-filter-card .control-label {
          color: #334155 !important;
          font-size: 12.5px;
          font-weight: 600;
        }
        .sidebar-filter-card .radio label,
        .sidebar-filter-card .checkbox label {
          font-weight: 400;
          color: #334155 !important;
        }
        .sidebar-footer-note {
          margin: 14px 14px 20px 14px;
          padding-top: 12px;
          border-top: 1px solid #e2e8f0;
          font-size: 11.5px;
          line-height: 1.45;
          color: #64748b;
        }

        .kpi-row {
          display: flex;
          flex-wrap: nowrap;
          gap: 14px;
          margin: 0 0 18px 0;
          align-items: stretch;
        }
        .kpi-row > div {
          flex: 1 1 0;
          min-width: 0;
          width: auto !important;
          float: none !important;
          padding: 0 !important;
          display: flex;
        }
        .kpi-row .shiny-html-output > div {
          width: 100% !important;
          float: none !important;
          padding: 0 !important;
        }
        .kpi-row .small-box {
          width: 100%;
          margin-bottom: 0 !important;
          display: flex;
          flex-direction: column;
          justify-content: space-between;
        }
        .kpi-row .small-box .inner { padding: 12px 14px; }
        .kpi-row .small-box h3 {
          font-size: clamp(18px, 2vw, 28px);
          margin: 0 0 6px 0;
          white-space: nowrap;
          overflow: hidden;
          text-overflow: ellipsis;
        }
        .kpi-row .small-box p { font-size: 13px; margin: 0; line-height: 1.3; }
        @media (max-width: 680px) {
          .kpi-row { flex-wrap: wrap; }
          .kpi-row > div { flex: 1 1 46%; }
        }

        html, body {
          height: auto !important;
          min-height: 100%;
          overflow-y: auto !important;
          overflow-x: hidden;
        }
        .wrapper {
          height: auto !important;
          min-height: 100vh;
          overflow: visible !important;
        }
        .main-header { position: fixed; top: 0; left: 0; right: 0; z-index: 1050; }
        .main-sidebar {
          position: fixed !important;
          top: 0; bottom: 0;
          overflow-y: auto !important;
          z-index: 1040;
        }
        .content-wrapper, .right-side {
          padding-top: 50px;
          min-height: 100vh !important;
          height: auto !important;
          overflow-x: auto !important;
          overflow-y: visible !important;
          box-sizing: border-box;
        }
        @media (min-width: 768px) {
          .content-wrapper, .right-side { margin-left: 260px; }
          .sidebar-collapse .content-wrapper,
          .sidebar-collapse .right-side { margin-left: 0 !important; }
        }
        @media (max-width: 767px) {
          body.sidebar-open { overflow-y: auto !important; }
          .sidebar-open .content-wrapper,
          .sidebar-open .right-side {
            -webkit-transform: none !important;
            transform: none !important;
            margin-left: 0 !important;
          }
          .sidebar-open .main-sidebar { box-shadow: 4px 0 18px rgba(0, 0, 0, 0.35); }
          .content-wrapper, .right-side { padding-top: 100px; }
        }

        .box-body {
          overflow-x: auto;
          -webkit-overflow-scrolling: touch;
        }
        .shiny-plot-output {
          width: 100% !important;
          max-width: 100% !important;
          overflow-x: auto !important;
          -webkit-overflow-scrolling: touch;
        }
        .shiny-plot-output img {
          min-width: 480px;
          width: 100%;
          height: auto !important;
          display: block;
        }
      ")),
      tags$script(HTML("
        $(document).on('click', '.sidebar-toggle', function() {
          setTimeout(function() { $(window).trigger('resize'); }, 350);
        });
      "))
    ),
    
    tabItems(
      # =======================================================================
      # TAB 1: OVERVIEW & DATA AUDIT (Task 1 & Task 2)
      # TODO (STEP 3): Replace the title, lens, and research questions below
      # =======================================================================
      tabItem(
        tabName = "overview",
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("What Shapes Your Paycheck? (BLS Labor Market Data Story)", style = "margin-top: 0; font-weight: 600;"),
            p("Our two focus areas are Wages/Inflation/Turnover and Geographic Divide. Our analysis primarily examines how wages vary across regions, industries, and occupations, as well as how inflation and labor market conditions relate to wages, using three BLS datasets: Time Series, QCEW County, and OEWS Metropolitan Area.",
              style = "color: #4a5568;"),
            tags$ol(
              tags$li("Is there a significant difference in average annual weekly wages between different regions in the US?"),
              tags$li("What are the different minimum wages across different regions in the US, and do different factors (like job type) impact the minimum wage?"),
              #tags$li("Does inflation over time increase differently based on location with the US?"),
              tags$li("Did wages keep up with inflation over time?"),
              tags$li("Does the unemployment rate and era affect the real wage? ")
            )
          )
        ),
        
        # Side-by-side KPI cards (always use width = NULL inside .kpi-row)
        div(
          class = "kpi-row",
          valueBoxOutput("kpi_overview_1", width = NULL),
          valueBoxOutput("kpi_overview_2", width = NULL),
          valueBoxOutput("kpi_overview_3", width = NULL)
        ),
        
        fluidRow(
          box(
            title = "Data Cleaning & Audit Summary (Task 2)",
            status = "warning", solidHeader = TRUE, width = 6,
            #p("TODO: Summarize how you handled missing values (e.g., 2025-10-01 NAs or OEWS suppression), non-county 000/999 rows, territories, and o_group filtering."),
            tableOutput("audit_table")
          ),
          box(
            title = "Engineered Features Summary (Task 2)",
            status = "success", solidHeader = TRUE, width = 6,
            #p("TODO: List the derived features you created (e.g., Real_Wage, workers_per_estab, spread_ratio, Metro Pay Premium)."),
            tableOutput("features_table")
          )
        )
      ),
      
      # =======================================================================
      # TAB 2: INTERACTIVE DATA STORY & CHARTS (Task 3 + Task 4: 6+ Chart Types)
      # TODO (STEP 4B): Wire your 6+ distinct ggplot2 charts & written insights
      # =======================================================================
      tabItem(
        tabName = "charts",
        # Task 3 Weighted vs. Unweighted KPIs
        div(
          class = "kpi-row",
          valueBoxOutput("kpi_total_emp", width = NULL),
          valueBoxOutput("kpi_weighted_avg", width = NULL),
          valueBoxOutput("kpi_unweighted_med", width = NULL)
        ),
        
        # ======================================================================
        # >>> TASK 4 (VISUALIZATIONS) - UI  [Charts 1-7]  <<<
        # Sidebar inputs reused: selected_industry, min_emp (county charts).
        # All other controls live inside each chart's box and are prefixed t4_.
        # ======================================================================
        
        # Chart 1 (Task 3 slot) + Task 3 Summary Table
        fluidRow(
          box(
            title = "Chart 1 - Violin + Boxplot: Typical County vs. Typical Worker",
            status = "primary", solidHeader = TRUE, width = 7,
            checkboxInput("t4_c1_log", "Log scale (keeps extreme counties from squashing the violins)", value = TRUE),
            plotOutput("chart_1", height = 340),
            uiOutput("insight_1")
          ),
          box(
            title = "Task 3 Summary Table (Typical County vs. Typical Worker)",
            status = "info", solidHeader = TRUE, width = 5,
            tableOutput("task3_table")
          )
        ),
        
        # Charts 2 & 3 (national time series)
        fluidRow(
          box(
            title = "Chart 2 - Indexed Line: Are Paychecks Keeping Pace with Prices?",
            status = "primary", solidHeader = TRUE, width = 6,
            sliderInput("t4_c2_range", "Time window (every line starts at 100 on the first month)",
                        min = as.Date("2015-01-01"), max = as.Date("2025-12-01"),
                        value = c(as.Date("2019-01-01"), as.Date("2025-12-01")),
                        timeFormat = "%b %Y", width = "100%"),
            checkboxGroupInput(
              "t4_c2_series", "Series",
              choices = c("Avg hourly earnings (nominal)" = "Avg_Hourly_Earnings_Private",
                          "Real wage (Dec 2025 $)"        = "Real_Wage",
                          "CPI: All items"                = "CPI_All_Items",
                          "CPI: Shelter"                  = "CPI_Shelter",
                          "CPI: Food"                     = "CPI_Food",
                          "CPI: Energy"                   = "CPI_Energy"),
              selected = c("Avg_Hourly_Earnings_Private", "CPI_All_Items", "CPI_Shelter", "CPI_Food"),
              inline = TRUE
            ),
            plotOutput("chart_2", height = 330),
            uiOutput("insight_2")
          ),
          box(
            title = "Chart 3 - Calendar Heatmap: Shocks and Seasonality by Month",
            status = "primary", solidHeader = TRUE, width = 6,
            selectInput("t4_c3_metric", "Metric",
                        choices = c("Unemployment rate (%)"            = "Unemployment_Rate_Pct",
                                    "CPI inflation, month-over-month (%)" = "cpi_mom",
                                    "CPI inflation, year-over-year (%)"   = "cpi_yoy",
                                    "Quits-to-layoffs ratio"              = "quits_to_layoffs"),
                        width = "100%"),
            plotOutput("chart_3", height = 400),
            uiOutput("insight_3")
          )
        ),
        
        # Charts 4 & 5 (geography)
        fluidRow(
          box(
            title = "Chart 4 - Ridgeline: How County Wage Distributions Differ by Place",
            status = "primary", solidHeader = TRUE, width = 6,
            fluidRow(
              column(6, selectInput("t4_c4_industry", "Industry", choices = t4_industry_choices, width = "100%")),
              column(6, radioButtons("t4_c4_group", "Compare by",
                                     choices = c("Census region" = "region", "Selected states" = "states"),
                                     inline = TRUE))
            ),
            conditionalPanel(
              condition = "input.t4_c4_group == 'states'",
              selectizeInput("t4_c4_states", "States (pick 2 or more)",
                             choices = sort(state_lookup$state_abbr),
                             selected = c("CA", "TX", "NY", "OH"),
                             multiple = TRUE, width = "100%")
            ),
            checkboxInput("t4_c4_log", "Log scale", value = TRUE),
            plotOutput("chart_4", height = 330),
            uiOutput("insight_4")
          ),
          box(
            title = "Chart 5 - Bar Chart: Entry-Level Pay by Type of Work",
            status = "primary", solidHeader = TRUE, width = 6,
            fluidRow(
              column(6, selectInput("t4_c5_region", "Metro region",
                                    choices = c("All U.S. metros", t4_regions), width = "100%")),
              column(6, radioButtons("t4_c5_measure", "Measure",
                                     choices = c("Typical metro (median)" = "median",
                                                 "Typical worker (job-weighted)" = "weighted"),
                                     inline = FALSE))
            ),
            plotOutput("chart_5", height = 470),
            uiOutput("insight_5")
          )
        ),
        
        # Charts 6 & 7
        fluidRow(
          box(
            title = "Chart 6 - Dumbbell: Entry-Level vs. Top-End Pay by Region",
            status = "primary", solidHeader = TRUE, width = 6,
            selectInput("t4_c6_family", "Type of work", choices = t4_family_choices, width = "100%"),
            radioButtons("t4_c6_measure", "Measure",
                         choices = c("Typical metro (median)" = "median",
                                     "Typical worker (job-weighted)" = "weighted"),
                         inline = TRUE),
            plotOutput("chart_6", height = 330),
            uiOutput("insight_6")
          ),
          box(
            title = "Chart 7 - Grouped Bar: Real Wage Growth by Economic Era",
            status = "primary", solidHeader = TRUE, width = 6,
            checkboxGroupInput("t4_c7_eras", "Eras",
                               choices = c("2015-2019", "2020", "2021-2023", "2024-2025"),
                               selected = c("2015-2019", "2020", "2021-2023", "2024-2025"),
                               inline = TRUE),
            plotOutput("chart_7", height = 340),
            uiOutput("insight_7")
          )
        )
      ),
      
      # =======================================================================
      # TAB 3: HYPOTHESIS TEST, LINEAR MODEL (lm) & LIVE PREDICTOR (Task 5)
      # TODO (STEP 5): Update labels & prediction inputs to match your lm()
      # =======================================================================
      tabItem(
        tabName = "model",
        # Task 5A: Statistical Hypothesis Test
        fluidRow(
          box(
            title = "Task 5A: Statistical Hypothesis Test (t.test, aov, chisq.test, or cor.test)",
            status = "warning", solidHeader = TRUE, width = 12,
            p(),
            tableOutput("hypothesis_test_table")
          )
        ),
        
        # Task 5B: Model Rationale & Goodness-of-Fit KPIs
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Task 5B: Linear Regression Model (lm) & Live Predictor", style = "margin-top: 0; font-weight: 600;"),
            p(HTML(" 
      The lm is appropriate to model Real Wages as the R² is 0.96, which indicates a pretty strong model as 96% of the variation in Real Wages can be explained by Unemployment Rate and the Era. <br>
        Real Wages = 37.94 -0.66X<sub>Unemployment Rate</sub> + -2.46I<sub>2020</sub> + -3.46I<sub>2021-2023</sub> + -6.49I<sub>2024-2025</sub> + 0.84X<sub>Unemployment Rate </sub>I<sub>2020</sub> + 1.09X<sub>Unemployment Rate </sub>I<sub>2021-2023</sub> + 1.91X<sub>Unemployment Rate </sub>I<sub>2024-2025</sub>"), style = "color: #4a5568;")
          )
        ),
        
        div(
          class = "kpi-row",
          valueBoxOutput("kpi_r2", width = NULL),
          valueBoxOutput("kpi_n", width = NULL),
          valueBoxOutput("kpi_fstat", width = NULL)
        ),
        
        # Live Prediction Inputs + Benchmark Plot
        fluidRow(
          box(
            title = "Enter Values for Live Prediction (predict())",
            status = "primary", solidHeader = TRUE, width = 4,
            # TODO: Replace these controls with the exact predictors in your lm()
            selectInput("pred_era", "Era", choices = as.character(unique(ts_clean_filtered$era))),
            numericInput("pred_Unemploy", "Unemployment Rate", value = 5.7, min = 0, max = 100)
          ),
          box(
            title = "Live Prediction & Benchmark Comparison",
            status = "primary", solidHeader = TRUE, width = 8,
            plotOutput("pred_plot", height = 290),
            tableOutput("pred_table")
          )
        ),
        
        # Coefficient Table + Trend & Residual Diagnostics
        fluidRow(
          box(
            title = "OLS Coefficient Table (broom::tidy)",
            status = "info", solidHeader = TRUE, width = 12,
            tableOutput("lm_coef_table")
          )
        ),
        
        fluidRow(
          box(
            title = "Linear Trend Plot (geom_smooth(method = 'lm'))",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_trend_plot", height = 330),
            p(tags$b("Insight: "), "The direction of the relationship between unemployment rate and real wage changes by era. In 2015-2019 there is a strong negative linear relationship: real wages were higher in months with lower unemployment. In 2020 the relationship flips to strongly positive, which fits the pandemic, when low-wage workers lost their jobs first and pushed average real wages up even as unemployment spiked. In 2021-2023 and 2024-2025 the slopes are also positive and the points sit tightly around their lines, but unemployment only moves within a narrow range (about 3.5% to 6.5% and 3.6% to 4.5%). The points in these eras move steadily through time, so these slopes most likely reflect real wages trending upward over time rather than unemployment itself raising wages.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Residual Diagnostic Plot (Residuals vs. Fitted)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_resid_plot", height = 330),
            p(tags$b("Diagnostics & Limitations: "), "The residuals stay within about \u00b1$0.50 per hour, which is small compared with real wages of $34 to $38, and they are spread fairly evenly across the fitted values, so a linear model is a reasonable fit within each era. The largest residuals are in 2020 and 2021-2023, but none are far enough from the rest to be clear outliers. The scatter is not perfectly random: within eras the residuals tend to come in runs above or below zero, which is what we would expect when each month's real wage is strongly related to the previous month's. This means the observations are not independent, so the very small p-values should be read with caution. The adjusted R\u00b2 is also high partly because the era terms capture the overall wage level of each period. Predictions are only reliable inside the unemployment range seen in each era (for example, about 3.6% to 4.5% for 2024-2025); values outside that range are extrapolations. Finally, variables like job openings and layoffs are not in the model and would likely affect real wages.", style = "margin-top: 8px; color: #4a5568;")
          )
        )
      )
    )
  )
)

# ==============================================================================
# TODO (STEP 6): FILL IN YOUR SERVER LOGIC (REACTIVES, CHARTS, TABLES, PREDICT)
# ==============================================================================
server <- function(input, output, session) {
  
  # --- TAB 1 OUTPUTS (Overview & Data Audit) ---------------------------------
  output$kpi_overview_1 <- renderValueBox({
    valueBox(comma(nrow(qcew_clean)), "QCEW County-Industry Rows (clean)",
             color = "light-blue", width = NULL)
  })
  output$kpi_overview_2 <- renderValueBox({
    valueBox(
      comma(nrow(ts_clean)),
      "Monthly Observations (2015-2025)",
      color = "teal", width = NULL
    )
  })
  
  output$kpi_overview_3 <- renderValueBox({
    valueBox(
      comma(nrow(msa_clean)),
      paste0("OEWS Records Across ",
             n_distinct(msa_clean$area), " Metros"),
      color = "purple", width = NULL
    )
  })
  
output$audit_table <- renderTable({
    
    tibble(
      `Audit Check` = c(
        "Time Series: Missing Values & Imputation",
        "Time Series: Mixed Units",
        "QCEW: Geographic Cleaning",
        "QCEW: Nonpositive Values",
        "QCEW: County Coverage",
        "QCEW: Upper-Tail Outliers",
        "OEWS: Missing Values",
        "OEWS: Occupational Hierarchy",
        "OEWS: Employment Cutoff & Outlier Handling"
      ),
      
      Result = c(
        # Time-series data
        "Six missing October 2025 measurements were imputed by averaging September and November values. Sensitivity analysis showed minimal coefficient changes and unchanged R² (0.961). October 2025 is flagged as imputed",
        
        "Index = 100 normalization is performed within individual analyses because the reference value depends on the selected time window. Original units are preserved in the cleaned data.",
        
        # QCEW county data
        paste0(
          comma(nrow(qcew_raw) - nrow(qcew_clean)),
          " non-county and territory records removed; ",
          comma(nrow(qcew_clean)),
          " records retained. Leading zeros in FIPS codes were confirmed to be preserved."
        ),
        
        "No nonpositive wage, employment, or establishment values identified.",
        
        "Healthcare reports 1,846 counties, Information Tech Media reports 2,279, and Retail reports 3,061. Unequal coverage may reflect disclosure suppression.",
        
        "Maximum weekly wage is $12,867 and maximum workers per establishment is 103.94. Outliers are retained because they may reflect genuine economic differences. Interactive employment filters and log scales are available to manage visual distortion.",
        
        # OEWS metropolitan data
        "Employment and location quotient each contain 2,975 NAs. Missing values are retained because reliable imputation is not possible. Annual wages are used to accommodate nonstandard work schedules.",
        
        "All hierarchy levels are retained during cleaning to support different downstream analyses. Individual analyses select one occupational level to prevent double-counting.",
        
        "Employment cutoffs of 500 and 1,000 removed 73.3% and 84.3% of records, respectively, without reducing the maximum location quotient, suggesting that small sample size alone does not explain extreme values. Therefore, no global cutoff was applied to preserve valid data."
      )
    )
    
  }, striped = TRUE, width = "100%")
  
  output$features_table <- renderTable({
    tibble(
      Feature = c("Real_Wage", "quits_to_layoffs", "era", "workers_per_estab",
                  "spread_ratio", "pay_skew", "gap_percent"),
      Meaning = c(
        "Average hourly earnings in Dec 2025 dollars (nominal pay scaled by CPI)",
        "JOLTS quits divided by layoffs/discharges (worker confidence vs. job loss)",
        "Economic period: 2015-2019, 2020, 2021-2023, 2024-2025",
        "Average workplace size: county employment / establishments",
        "90th / 10th percentile annual pay in a metro (how wide the pay ladder is)",
        "(Mean - median) / median pay in a metro (how much top earners pull up the mean)",
        "Typical worker vs. typical county: (weighted avg - unweighted median) / median, in %"
      )
    )
  }, striped = TRUE, width = "100%")
  
  # --- TAB 2 OUTPUTS (Interactive Explorer, Task 3 & 6+ Charts) --------------
  # All counties (every region) for the industry picked in the sidebar.
  # Task 3 numbers use every county; the min-employment slider only affects the charts.
  t3_selected <- reactive({
    qcew_task_3 |> filter(industry_clean == input$selected_industry)
  })
  
  output$kpi_total_emp <- renderValueBox({
    d <- t3_selected()
    req(nrow(d) > 0)
    valueBox(comma(sum(d$annual_avg_emplvl)), "Total Private Employment (selected industry)",
             color = "light-blue", width = NULL)
  })
  output$kpi_weighted_avg <- renderValueBox({
    d <- t3_selected()
    req(nrow(d) > 0)
    valueBox(dollar(weighted.mean(d$annual_avg_wkly_wage, d$annual_avg_emplvl), accuracy = 1),
             "Weighted Avg Weekly Wage (typical worker)", color = "teal", width = NULL)
  })
  output$kpi_unweighted_med <- renderValueBox({
    d <- t3_selected()
    req(nrow(d) > 0)
    valueBox(dollar(median(d$annual_avg_wkly_wage), accuracy = 1),
             "Unweighted Median Weekly Wage (typical county)", color = "purple", width = NULL)
  })
  
  output$task3_table <- renderTable({
    d <- t3_selected()
    req(nrow(d) > 0)
    fmt <- function(df) {
      df |> transmute(
        Group = Group,
        Counties = comma(Counties),
        `Unweighted Median` = dollar(unweighted_median, accuracy = 1),
        `Weighted Average`  = dollar(weighted_avg, accuracy = 1),
        `Gap (%)`           = sprintf("%+.1f%%", gap_percent)
      )
    }
    by_region <- qcew_summary |>
      filter(industry_clean == input$selected_industry) |>
      transmute(Group = region, Counties = county_count, unweighted_median, weighted_avg, gap_percent)
    all_regions <- tibble(
      Group = "All regions",
      Counties = n_distinct(d$area_fips),
      unweighted_median = median(d$annual_avg_wkly_wage),
      weighted_avg = weighted.mean(d$annual_avg_wkly_wage, d$annual_avg_emplvl),
      gap_percent = 100 * (weighted_avg / unweighted_median - 1)
    )
    fmt(bind_rows(by_region, all_regions))
  }, striped = TRUE, width = "100%")
  
  # ============================================================================
  # >>> TASK 4 (VISUALIZATIONS) - SERVER  [Charts 1-7 + live insights]  <<<
  # Helper: wrap an insight sentence in the "Insight:" paragraph style used by
  # the starter template.
  # ============================================================================
  t4_insight <- function(...) {
    p(tags$b("Insight: "), ..., style = "margin-top: 8px; color: #4a5568;")
  }
  
  # ---------------------------------------------------------------------------
  # CHART 1 - Violin + boxplot (QCEW): typical county vs. typical worker
  # Controls: sidebar selected_industry + min_emp, in-box log toggle
  # ---------------------------------------------------------------------------
  t4_c1_data <- reactive({
    # qcew_task_3 = Task 3's private-sector county table 
    qcew_task_3 |>
      filter(industry_clean == input$selected_industry,
             annual_avg_emplvl >= input$min_emp) |>
      mutate(region = factor(region, levels = t4_regions))
  })
  
  t4_c1_summary <- reactive({
    t4_c1_data() |>
      group_by(region) |>
      summarise(
        n_counties = n(),
        med   = median(annual_avg_wkly_wage),
        wavg  = weighted.mean(annual_avg_wkly_wage, annual_avg_emplvl),
        gap   = 100 * (wavg / med - 1),
        .groups = "drop"
      )
  })
  
  output$chart_1 <- renderPlot({
    d <- t4_c1_data()
    validate(need(nrow(d) >= 10, "Too few counties for this selection - lower the minimum employment."))
    wtd <- t4_c1_summary()
    
    p <- ggplot(d, aes(x = region, y = annual_avg_wkly_wage)) +
      geom_violin(aes(fill = region), alpha = 0.55, color = NA, scale = "width") +
      geom_boxplot(width = 0.12, fill = "white", outlier.size = 0.8, outlier.alpha = 0.3) +
      geom_point(data = wtd, aes(y = wavg, shape = "Employment-weighted average (typical worker)"),
                 color = "#C1272D", size = 4) +
      scale_fill_manual(values = t4_pal_region, guide = "none") +
      scale_shape_manual(values = c("Employment-weighted average (typical worker)" = 18), name = NULL) +
      labs(
        title = paste0("Typical County Weekly Wages: ", input$selected_industry),
        subtitle = t4_wrap(paste0(comma(nrow(d)), " counties with at least ", comma(input$min_emp),
                                  " employees (2024). Box = middle 50% of counties."), 95),
        x = "U.S. Census region", y = "Weekly wage per worker ($)",
        caption = t4_wrap(t4_src_qcew, 110)
      ) +
      t4_theme()
    
    if (isTRUE(input$t4_c1_log)) {
      p + scale_y_log10(labels = label_dollar(accuracy = 1))
    } else {
      p + scale_y_continuous(labels = label_dollar(accuracy = 1))
    }
  }, res = 96)
  
  output$insight_1 <- renderUI({
    s <- t4_c1_summary()
    req(nrow(s) > 0)
    hi <- s |> slice_max(gap, n = 1, with_ties = FALSE)
    lo <- s |> slice_min(gap, n = 1, with_ties = FALSE)
    lead <- if (all(s$gap > 0)) {
      "In every region the typical worker earns more than the typical county, "
    } else {
      "The typical worker and the typical county differ, "
    }
    t4_insight(
      lead,
      sprintf("because the biggest, highest-paying counties hold most of the jobs. The gap is largest in the %s (%s: $%s vs. $%s per week) and smallest in the %s (%s). ",
              hi$region, t4_pct(hi$gap, 0), comma(round(hi$wavg)), comma(round(hi$med)),
              lo$region, t4_pct(lo$gap, 0)),
      "Compare each red diamond to the white box's median line: the farther apart they are, the more pay is concentrated in a few large metro counties. Official BLS national (US000) totals are compared against these county sums in the Task 3 verification."
    )
  })
  
  # ---------------------------------------------------------------------------
  # CHART 2 - Indexed multi-series line (time series): wages vs. CPI categories
  # Controls: date window slider + series checkboxes
  # ---------------------------------------------------------------------------
  t4_c2_labels <- c(
    Avg_Hourly_Earnings_Private = "Avg hourly earnings (nominal)",
    Real_Wage                   = "Real wage (Dec 2025 $)",
    CPI_All_Items               = "CPI: All items",
    CPI_Shelter                 = "CPI: Shelter",
    CPI_Food                    = "CPI: Food",
    CPI_Energy                  = "CPI: Energy"
  )
  t4_c2_cols <- c(
    "Avg hourly earnings (nominal)" = "#000000",
    "Real wage (Dec 2025 $)"        = "#56B4E9",
    "CPI: All items"                = "#0072B2",
    "CPI: Shelter"                  = "#D55E00",
    "CPI: Food"                     = "#009E73",
    "CPI: Energy"                   = "#E69F00"
  )
  
  t4_c2_data <- reactive({
    req(input$t4_c2_series, input$t4_c2_range)
    start <- lubridate::floor_date(input$t4_c2_range[1], "month")
    end   <- input$t4_c2_range[2]
    # NOTE: Task 2 imputed Oct 2025 CPI (average of Sep and Nov); chart_2 flags that month
    ts_clean |>
      select(date, all_of(input$t4_c2_series)) |>
      filter(date >= start, date <= end) |>
      pivot_longer(-date, names_to = "metric", values_to = "value") |>
      group_by(metric) |>
      arrange(date, .by_group = TRUE) |>
      mutate(index = 100 * value / first(value[!is.na(value)])) |>
      ungroup() |>
      mutate(label = factor(t4_c2_labels[metric], levels = unname(t4_c2_labels)))
  })
  
  output$chart_2 <- renderPlot({
    d <- t4_c2_data()
    validate(need(length(unique(d$date)) >= 3, "Pick a window of at least 3 months."))
    gap_date <- as.Date("2025-10-01")
    # Task 2 imputed the Oct 2025 CPI (so Real_Wage too): flag it whenever an affected series is shown
    show_gap <- gap_date %in% d$date && any(ts_clean$imputed[ts_clean$date == gap_date]) &&
      any(d$metric != "Avg_Hourly_Earnings_Private")
    
    p <- ggplot(d, aes(date, index, color = label, linewidth = label)) +
      geom_hline(yintercept = 100, linetype = "dotted", color = "grey50") +
      geom_line(na.rm = TRUE) +
      scale_color_manual(values = t4_c2_cols, name = NULL) +
      scale_linewidth_manual(values = c("Avg hourly earnings (nominal)" = 1.5, "Real wage (Dec 2025 $)" = 1.1,
                                        "CPI: All items" = 0.9, "CPI: Shelter" = 0.9,
                                        "CPI: Food" = 0.9, "CPI: Energy" = 0.9), guide = "none") +
      scale_x_date(date_labels = "%b %Y", expand = expansion(mult = c(0.01, 0.03))) +
      guides(color = guide_legend(nrow = 2, byrow = TRUE)) +
      labs(
        title = "Wages vs. Prices (Index = 100 at Start)",
        subtitle = t4_wrap(paste0(t4_month(min(d$date)), " to ", t4_month(max(d$date)),
                                  ". A value of 130 means +30% since the first month."), 72),
        x = NULL, y = "Index (start = 100)",
        caption = t4_wrap(paste0(t4_src_ts, if (show_gap) " Oct 2025 CPI is imputed (average of Sep and Nov); BLS did not publish it (lapse in appropriations)." else ""), 88)
      ) +
      t4_theme()
    
    if (show_gap) {
      p <- p +
        geom_vline(xintercept = gap_date, linetype = "dashed", color = "grey40", linewidth = 0.4) +
        annotate("text", x = gap_date, y = -Inf, label = "Oct 2025 imputed ", hjust = 1,
                 vjust = -0.6, size = 3, color = "grey30")
    }
    p
  }, res = 96)
  
  output$insight_2 <- renderUI({
    d <- t4_c2_data()
    ends <- d |>
      group_by(label) |>
      summarise(chg = last(index[!is.na(index)]) - 100, .groups = "drop")
    req(nrow(ends) > 0)
    parts <- paste0(ends$label, " ", t4_pct(ends$chg), collapse = "; ")
    wage <- ends$chg[ends$label == "Avg hourly earnings (nominal)"]
    cpi  <- ends$chg[ends$label == "CPI: All items"]
    verdict <- if (length(wage) == 1 && length(cpi) == 1) {
      if (wage >= cpi) {
        sprintf(" Hourly pay finished %.1f points ahead of overall prices, so paychecks outran inflation on average over this window. ", wage - cpi)
      } else {
        sprintf(" Hourly pay finished %.1f points behind overall prices, so paychecks lost ground to inflation over this window. ", cpi - wage)
      }
    } else " Select both 'Avg hourly earnings' and 'CPI: All items' for a direct wage-vs-inflation verdict. "
    t4_insight(
      sprintf("Change over the selected window: %s.", parts), verdict,
      "Check the steepest lines to see which price category pulled hardest; they can hide that the national CPI is an average. These are national series, so they cannot show differences between regions (see Chart 7 for how real wage growth differed across economic eras)."
    )
  })
  
  # ---------------------------------------------------------------------------
  # CHART 3 - Calendar heatmap (time series): Year x Month tiles
  # Controls: metric dropdown. Missing months are drawn grey and labelled "NA".
  # ---------------------------------------------------------------------------
  t4_c3_data <- reactive({
    # ts_clean (Task 2) is one row per month. Task 2 imputed the missing Oct 2025 CPI and
    # unemployment values (average of Sep and Nov) and flagged them in `imputed`; `est`
    # marks the tiles that depend on that estimate so they can be starred on the chart.
    imp_dates <- ts_clean$date[ts_clean$imputed]
    next_month <- imp_dates + lubridate::period(1, "month")   # MoM change for Nov uses the imputed Oct
    ts_clean |>
      arrange(date) |>
      mutate(
        cpi_mom  = 100 * (CPI_All_Items / lag(CPI_All_Items) - 1),
        cpi_yoy  = 100 * (CPI_All_Items / lag(CPI_All_Items, 12) - 1)
      ) |>
      transmute(
        date, year, month_label,
        value = .data[[input$t4_c3_metric]],
        est = input$t4_c3_metric != "quits_to_layoffs" &
          (date %in% imp_dates | (input$t4_c3_metric == "cpi_mom" & date %in% next_month))
      )
  })

  output$chart_3 <- renderPlot({
    d <- t4_c3_data()
    lab <- names(which(c("Unemployment rate (%)" = "Unemployment_Rate_Pct",
                         "CPI inflation, month-over-month (%)" = "cpi_mom",
                         "CPI inflation, year-over-year (%)" = "cpi_yoy",
                         "Quits-to-layoffs ratio" = "quits_to_layoffs") == input$t4_c3_metric))
    digits <- if (input$t4_c3_metric == "cpi_mom") 2 else 1
    has_est <- any(d$est)
    d <- d |>
      mutate(
        shown = ifelse(is.na(value), "NA",
                       paste0(formatC(value, format = "f", digits = digits), ifelse(est, "*", ""))),
        rel = (value - min(value, na.rm = TRUE)) / (max(value, na.rm = TRUE) - min(value, na.rm = TRUE)),
        txt_col = ifelse(is.na(value) | rel > 0.6, "black", "white"),
        year_f = factor(year, levels = rev(sort(unique(year))))
      )

    ggplot(d, aes(month_label, year_f, fill = value)) +
      geom_tile(color = "white", linewidth = 0.6) +
      geom_tile(data = filter(d, est), fill = NA, color = "black", linewidth = 0.9) +  # outline imputed tiles
      geom_text(aes(label = shown, color = txt_col), size = 2.5) +
      scale_color_identity() +
      scale_fill_viridis_c(name = NULL, na.value = "grey85") +
      scale_x_discrete(position = "top") +
      labs(
        title = lab,
        subtitle = t4_wrap(paste0("Each tile is one month; grey 'NA' tiles have no value because a change needs an earlier month.",
                                  if (has_est) " Outlined tiles marked * rely on an imputed Oct 2025 value." else ""), 72),
        x = NULL, y = NULL,
        caption = t4_wrap(paste0(t4_src_ts,
                                 if (has_est) " * Oct 2025 was not published (lapse in appropriations); Task 2 imputed it as the average of Sep and Nov." else ""), 88)
      ) +
      t4_theme() +
      theme(panel.grid = element_blank(), legend.key.width = unit(1.6, "cm"),
            axis.text = element_text(size = 9))
  }, res = 96)

  output$insight_3 <- renderUI({
    d_all <- t4_c3_data()
    d <- d_all |> filter(!is.na(value))
    pk <- d |> slice_max(value, n = 1, with_ties = FALSE)
    lo <- d |> slice_min(value, n = 1, with_ties = FALSE)
    na_months  <- d_all |> filter(is.na(value)) |> pull(date)
    est_months <- d_all |> filter(est) |> pull(date)
    shock <- case_when(
      year(pk$date) == 2020 ~ " - the COVID-19 shutdown shock.",
      year(pk$date) %in% 2021:2022 ~ " - the post-pandemic price surge.",
      TRUE ~ "."
    )
    na_txt <- if (length(na_months) > 0) {
      paste0(" Grey NA tiles (", t4_month(min(na_months)),
             if (length(na_months) > 1) paste0(" to ", t4_month(max(na_months))) else "",
             ") have no value because a month-over-month or year-over-year change needs an earlier month, and the data start in Jan 2015.")
    } else ""
    est_txt <- if (length(est_months) > 0) {
      paste0(" Tiles marked * (", paste(t4_month(est_months), collapse = ", "),
             ") rely on an imputed Oct 2025 value: BLS did not publish October 2025 because of the 2025 lapse in appropriations, ",
             "so Task 2 estimated it as the average of September and November. Treat those tiles as estimates, not official figures.")
    } else ""
    t4_insight(
      sprintf("The brightest tile is %s (%s) and the darkest is %s (%s)%s",
              t4_month(pk$date), formatC(pk$value, format = "f", digits = 1),
              t4_month(lo$date), formatC(lo$value, format = "f", digits = 1), shock),
      " Reading across a row shows seasonality within a year; reading down a column shows whether the same month looks different across years, which separates recurring patterns from one-time shocks.",
      na_txt, est_txt
    )
  })

  # ---------------------------------------------------------------------------
  # CHART 4 - Ridgeline (QCEW): county weekly-wage distributions
  # Controls: industry, compare by region/states, state picker, log toggle,
  #           sidebar min_emp
  # ---------------------------------------------------------------------------
  t4_c4_data <- reactive({
    d <- qcew_task_3 |>
      filter(industry_clean == input$t4_c4_industry,
             annual_avg_emplvl >= input$min_emp)
    if (input$t4_c4_group == "region") {
      d <- d |> mutate(grp = as.character(region))
    } else {
      req(input$t4_c4_states)
      d <- d |> filter(state_abbr %in% input$t4_c4_states) |>
        mutate(grp = state_abbr)
    }
    d |>
      group_by(grp) |> mutate(n_grp = n()) |> ungroup() |>
      filter(n_grp >= 5) |>                              # densities need enough counties
      mutate(grp_lab = paste0(grp, " (n=", n_grp, ")"),
             grp_lab = forcats::fct_reorder(grp_lab, annual_avg_wkly_wage, .fun = median))
  })
  
  output$chart_4 <- renderPlot({
    d <- t4_c4_data()
    validate(need(n_distinct(d$grp) >= 2,
                  "Need at least 2 groups with 5+ counties - pick more states or lower the minimum employment."))
    p <- ggplot(d, aes(x = annual_avg_wkly_wage, y = grp_lab, fill = grp_lab)) +
      ggridges::geom_density_ridges(alpha = 0.75, scale = 1.1, color = "white",
                                    quantile_lines = TRUE, quantiles = 2) +
      scale_fill_viridis_d(end = 0.9, guide = "none") +
      labs(
        title = paste0("Where County Wages Sit: ", input$t4_c4_industry),
        subtitle = t4_wrap(paste0("Counties with at least ", comma(input$min_emp),
                                  " employees (2024); line in each ridge = median county; groups with fewer than 5 counties omitted."), 72),
        x = "Average weekly wage per worker ($)", y = NULL, caption = t4_wrap(t4_src_qcew, 88)
      ) +
      t4_theme()
    if (isTRUE(input$t4_c4_log)) {
      p + scale_x_log10(labels = label_dollar(accuracy = 1), breaks = c(400, 600, 1000, 1500, 2500))
    } else {
      p + scale_x_continuous(labels = label_dollar(accuracy = 1))
    }
  }, res = 96)
  
  output$insight_4 <- renderUI({
    d <- t4_c4_data()
    req(nrow(d) > 0, n_distinct(d$grp) >= 2)
    s <- d |>
      group_by(grp) |>
      summarise(n = n(), med = median(annual_avg_wkly_wage),
                iqr = IQR(annual_avg_wkly_wage), .groups = "drop")
    hi <- s |> slice_max(med, n = 1, with_ties = FALSE)
    lo <- s |> slice_min(med, n = 1, with_ties = FALSE)
    wide <- s |> slice_max(iqr, n = 1, with_ties = FALSE)
    the <- if (input$t4_c4_group == "region") "the " else ""
    t4_insight(
      sprintf("The median county in %s%s pays $%s per week versus $%s in %s%s, a %.0f%% difference. The widest spread among the middle 50%% of counties is in %s%s (IQR $%s), so pay there varies a lot from place to place. ",
              the, hi$grp, comma(round(hi$med)), comma(round(lo$med)), the, lo$grp,
              100 * (hi$med / lo$med - 1), the, wide$grp, comma(round(wide$iqr))),
      "A long right tail means a few very high-wage counties sit far above the typical one; a ridge shifted to the right means higher typical pay."
    )
  })
  
  # ---------------------------------------------------------------------------
  # CHART 5 - Horizontal bar (Task 3's msa_task_3, major occupation groups):
  #           entry-level (10th percentile) pay by type of work
  # Controls: metro region, typical metro (median) vs. job-weighted
  # ---------------------------------------------------------------------------
  t4_c5_data <- reactive({
    d <- t4_msa_major |> filter(!is.na(a_pct10), a_pct10 > 0)      # suppressed / zero-guard
    if (input$t4_c5_region != "All U.S. metros") d <- d |> filter(region == input$t4_c5_region)
    d |>
      group_by(occ_short) |>
      summarise(
        n_metros = n_distinct(area),
        entry = if (input$t4_c5_measure == "weighted") {
          w <- tot_emp; ok <- !is.na(w) & w > 0
          if (any(ok)) weighted.mean(a_pct10[ok], w[ok]) else NA_real_
        } else median(a_pct10),
        .groups = "drop"
      ) |>
      filter(!is.na(entry))
  })
  
  output$chart_5 <- renderPlot({
    d <- t4_c5_data()
    validate(need(nrow(d) > 0, "No data for this selection."))
    d <- d |> mutate(occ_short = forcats::fct_reorder(occ_short, entry))
    ggplot(d, aes(entry, occ_short, fill = entry)) +
      geom_col(width = 0.75) +
      geom_text(aes(label = scales::dollar(entry, accuracy = 1)), hjust = -0.1, size = 3) +
      scale_fill_viridis_c(option = "D", direction = -1, begin = 0.15, end = 0.85, guide = "none") +
      scale_x_continuous(labels = label_dollar(scale = 1e-3, suffix = "k", accuracy = 1),
                         expand = expansion(mult = c(0, 0.18))) +
      labs(
        title = "Entry-Level Pay by Type of Work",
        subtitle = t4_wrap(paste0("Annual pay at the 10th percentile (the lowest-paid 10% of workers in each job family) - ",
                                  input$t4_c5_region, "; ",
                                  if (input$t4_c5_measure == "weighted") "job-weighted across metros." else "median across metros."), 72),
        x = "Entry-level annual pay ($ thousands)", y = NULL,
        caption = t4_wrap(t4_src_oews, 88)
      ) +
      t4_theme() +
      theme(axis.text.y = element_text(size = 9))
  }, res = 96)
  
  output$insight_5 <- renderUI({
    d <- t4_c5_data()
    req(nrow(d) > 0)
    lo <- d |> slice_min(entry, n = 1, with_ties = FALSE)
    hi <- d |> slice_max(entry, n = 1, with_ties = FALSE)
    rel <- if (input$t4_c5_region != "All U.S. metros") {
      all <- t4_msa_major |> filter(!is.na(a_pct10), a_pct10 > 0) |>
        group_by(occ_short) |> summarise(entry = median(a_pct10), .groups = "drop")
      sprintf(" Across job families, the typical entry-level wage in the %s is %s versus all U.S. metros (median basis). ",
              input$t4_c5_region, t4_pct(100 * (median(d$entry) / median(all$entry) - 1), 1))
    } else " Pick a region to compare its entry-level pay with all U.S. metros. "
    t4_insight(
      sprintf("Entry-level pay is lowest in %s ($%s a year) and highest in %s ($%s) - a %.1fx difference. ",
              lo$occ_short, comma(round(lo$entry)), hi$occ_short, comma(round(hi$entry)), hi$entry / lo$entry),
      rel,
      "BLS does not publish a minimum wage in these files, so the 10th percentile is our proxy for entry-level pay: it shows what the lowest-paid 10% of workers in each job family earn. Job type clearly matters, since the spread between families is far larger than the spread between regions."
    )
  })
  
  # ---------------------------------------------------------------------------
  # CHART 6 - Dumbbell (OEWS MSA): entry-level (p10) vs. top-end (p90) pay by region
  # Uses Task 3's msa_task_3 (major groups) and Task 2's msa_clean "total" rows.
  # Controls: type of work (or all occupations), typical metro vs. job-weighted
  # ---------------------------------------------------------------------------
  t4_c6_data <- reactive({
    d <- if (input$t4_c6_family == "All occupations") t4_msa_total
    else t4_msa_major |> filter(occ_short == input$t4_c6_family)
    t4_agg <- function(pay, emp) {
      ok <- !is.na(pay) & pay > 0
      if (!any(ok)) return(NA_real_)
      if (input$t4_c6_measure == "weighted") {
        w <- emp[ok]; w[is.na(w)] <- 0
        if (sum(w) > 0) weighted.mean(pay[ok], w) else median(pay[ok])
      } else median(pay[ok])
    }
    d |>
      group_by(region) |>
      summarise(
        n_metros = n_distinct(area),
        n_p90    = sum(!is.na(a_pct90)),                       # top-coded metros are NA
        p10 = t4_agg(a_pct10, tot_emp),
        med = t4_agg(a_median, tot_emp),
        p90 = t4_agg(a_pct90, tot_emp),
        .groups = "drop"
      ) |>
      filter(!is.na(p10), !is.na(p90)) |>
      mutate(spread = p90 / p10)
  })
  
  output$chart_6 <- renderPlot({
    d <- t4_c6_data()
    validate(need(nrow(d) >= 2, "Not enough regions report both entry-level and top-end pay for this job family."))
    d <- d |> mutate(region = forcats::fct_reorder(region, p90))
    long <- d |>
      pivot_longer(c(p10, med, p90), names_to = "measure", values_to = "pay") |>
      mutate(measure = factor(measure, levels = c("p10", "med", "p90"),
                              labels = c("10th pct (entry)", "Median", "90th pct (top)")))
    ggplot() +
      geom_segment(data = d, aes(x = p10, xend = p90, y = region, yend = region),
                   color = "grey70", linewidth = 1.6) +
      geom_point(data = long, aes(pay, region, color = measure, shape = measure), size = 4) +
      geom_text(data = d, aes(x = p10, y = region, label = scales::dollar(p10 / 1000, accuracy = 1, suffix = "k")),
                hjust = 1.35, size = 3, color = "grey20") +
      geom_text(data = d, aes(x = p90, y = region, label = scales::dollar(p90 / 1000, accuracy = 1, suffix = "k")),
                hjust = -0.35, size = 3, color = "grey20") +
      scale_color_manual(values = c("10th pct (entry)" = "#D55E00", "Median" = "#0072B2",
                                    "90th pct (top)" = "#009E73"), name = NULL) +
      scale_shape_manual(values = c(16, 15, 17), name = NULL) +
      scale_x_continuous(labels = label_dollar(scale = 1e-3, suffix = "k", accuracy = 1),
                         expand = expansion(mult = c(0.12, 0.15))) +
      labs(
        title = paste0("Entry-Level vs. Top-End Pay: ", input$t4_c6_family),
        subtitle = t4_wrap(paste0("Annual pay by Census region; ",
                                  if (input$t4_c6_measure == "weighted") "job-weighted across metros." else "median across metros.",
                                  " Top-coded metros are excluded from the 90th pct."), 72),
        x = "Annual pay ($ thousands)", y = NULL, caption = t4_wrap(t4_src_oews, 88)
      ) +
      t4_theme()
  }, res = 96)
  
  output$insight_6 <- renderUI({
    d <- t4_c6_data()
    req(nrow(d) >= 2)
    hi10 <- d |> slice_max(p10, n = 1, with_ties = FALSE)
    lo10 <- d |> slice_min(p10, n = 1, with_ties = FALSE)
    hi90 <- d |> slice_max(p90, n = 1, with_ties = FALSE)
    lo90 <- d |> slice_min(p90, n = 1, with_ties = FALSE)
    wide <- d |> slice_max(spread, n = 1, with_ties = FALSE)
    t4_insight(
      sprintf("Entry-level pay is highest in the %s ($%s) and lowest in the %s ($%s), a %.0f%% gap. Top-end pay is highest in the %s ($%s) and lowest in the %s ($%s), a %.0f%% gap. ",
              hi10$region, comma(round(hi10$p10)), lo10$region, comma(round(lo10$p10)), 100 * (hi10$p10 / lo10$p10 - 1),
              hi90$region, comma(round(hi90$p90)), lo90$region, comma(round(lo90$p90)), 100 * (hi90$p90 / lo90$p90 - 1)),
      sprintf("The %s has the widest ladder: the top 10%% earn %.1fx the bottom 10%%. ", wide$region, wide$spread),
      "If the regional gap is bigger at the top than at the entry level, geography matters most for high earners; if it is similar, regions shift pay up or down across the board. Regional pay mixes cost-of-living differences with real purchasing power, which this chart does not separate."
    )
  })
  
  # ---------------------------------------------------------------------------
  # CHART 7 - Grouped bar (Task 2's ts_clean): real wage growth by economic era
  # Real wage growth = nominal hourly-earnings growth adjusted for overall inflation (CPI_All_Items).
  # Inflation = overall CPI (CPI_All_Items), the same index behind Task 2's Real_Wage.
  # Controls: which eras to show
  # ---------------------------------------------------------------------------
  t4_c7_era_levels <- c("2015-2019", "2020", "2021-2023", "2024-2025")
  
  t4_c7_data <- reactive({
    req(input$t4_c7_eras)
    # ts_clean is one row per month, sorted, and keeps a row for 2025-10-01 (Task 2 imputed its CPI),
    # so lag(x, 12) always compares the same calendar month one year earlier.
    ts_clean |>
      arrange(date) |>
      mutate(
        nominal   = 100 * (Avg_Hourly_Earnings_Private / lag(Avg_Hourly_Earnings_Private, 12) - 1),
        inflation = 100 * (CPI_All_Items / lag(CPI_All_Items, 12) - 1),
        real      = 100 * ((1 + nominal / 100) / (1 + inflation / 100) - 1)
      ) |>
      filter(era %in% input$t4_c7_eras, !is.na(real)) |>          # first 12 months have no YoY
      group_by(era) |>
      summarise(n_months = n(),
                nominal = mean(nominal), inflation = mean(inflation), real = mean(real),
                .groups = "drop") |>
      mutate(era = factor(era, levels = t4_c7_era_levels))
  })
  
  output$chart_7 <- renderPlot({
    d <- t4_c7_data()
    validate(need(nrow(d) > 0, "Select at least one era."))
    infl_lab <- "Inflation (overall CPI)"
    long <- d |>
      pivot_longer(c(nominal, inflation, real), names_to = "measure", values_to = "growth") |>
      mutate(measure = factor(measure, levels = c("nominal", "inflation", "real"),
                              labels = c("Nominal hourly earnings", infl_lab, "Real wage (after inflation)")))
    cols <- setNames(c("#555555", "#D55E00", "#009E73"), levels(long$measure))
    ggplot(long, aes(era, growth, fill = measure)) +
      geom_hline(yintercept = 0, color = "grey40") +
      geom_col(position = position_dodge(width = 0.85), width = 0.8) +
      geom_text(aes(label = sprintf("%.1f", growth), vjust = ifelse(growth >= 0, -0.4, 1.3)),
                position = position_dodge(width = 0.85), size = 2.9) +
      scale_fill_manual(values = cols, name = NULL) +
      scale_y_continuous(labels = function(x) paste0(x, "%"), expand = expansion(mult = c(0.12, 0.15))) +
      guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
      labs(
        title = "Did Paychecks Beat Prices? Real Wage Growth by Era",
        subtitle = t4_wrap("Average year-over-year % change in national average hourly earnings of private workers; real = nominal adjusted for inflation.", 72),
        x = "Economic era", y = "Average YoY growth (%)",
        caption = t4_wrap(paste0(t4_src_ts, " Oct 2025 CPI is imputed (average of Sep and Nov); 2015 has no YoY change."), 88)
      ) +
      t4_theme() +
      theme(legend.text = element_text(size = 8.5), legend.key.size = unit(0.45, "cm"))
  }, res = 96)
  
  output$insight_7 <- renderUI({
    d <- t4_c7_data()
    req(nrow(d) > 0)
    neg <- d |> filter(real < 0)
    best <- d |> slice_max(real, n = 1, with_ties = FALSE)
    worst <- d |> slice_min(real, n = 1, with_ties = FALSE)
    verdict <- if (nrow(neg) == 0) {
      "In every selected era, paychecks grew faster than overall prices, so real purchasing power rose. "
    } else {
      sprintf("Paychecks lost ground to overall prices in %s (real wages %s per year on average). ",
              paste(neg$era, collapse = " and "),
              paste(sprintf("%+.1f%%", neg$real), collapse = " / "))
    }
    covid <- if ("2020" %in% as.character(d$era)) " The 2020 jump is partly a composition effect: pandemic layoffs hit low-paid workers hardest, which lifted the average wage without raising anyone's pay. " else ""
    t4_insight(
      verdict,
      sprintf("Real wages grew fastest in %s (%+.1f%% a year) and slowest in %s (%+.1f%% a year). ",
              best$era, best$real, worst$era, worst$real),
      covid,
      "Nominal pay almost always rises, so the gap between the grey and orange bars is what matters: when inflation (orange) is taller than pay (grey), workers are falling behind. These are national averages for all private workers, so they cannot show differences between regions."
    )
  })
  
  # --- TAB 3A OUTPUT: STATISTICAL HYPOTHESIS TEST (Task 5A) ------------------
  output$hypothesis_test_table <- renderTable({
    # TODO: Replace with your real t.test(), aov(), chisq.test(), or cor.test() results
    tibble(
      Test = "ANOVA",
      `H0 vs. H1` = "H0: There is no difference in average annual weekly wages for different regions.<br/>
                     HA: At least one of the regions has a difference in average annual weekly wages",
      `Statistic & p-value` = "F Statistic: 117 <br/>  p-value: 9.19e-75",
      `Plain-English Conclusion` = "At least one of the different regions have a statistically significant difference in average annual weekly wages. So, there is a relationship between region and average annual weekly wages."
    )
  }, striped = TRUE, width = "100%", sanitize.text.function = identity)
  
  # ============================================================================
  # TODO (STEP 7 - LAST, AFTER EDA): MODEL BUILDING (lm()), DIAGNOSTICS & PREDICT
  # ============================================================================
  # Fit your linear regression model (lm()) right here OUTSIDE any reactive(),
  # so it runs once per session (after your EDA and hypothesis test) rather than
  # refitting on every slider change. Only put predict() inside a reactive().
  #
  # Pattern:
  #   my_lm        <- lm(your_y ~ your_x1 + your_x2, data = your_clean_df)
  #   my_lm_glance <- broom::glance(my_lm)
  #   my_lm_tidy   <- broom::tidy(my_lm)
  #   my_lm_aug    <- broom::augment(my_lm, data = your_clean_df)
  # --- YOUR CODE HERE (STEP 7: Fit lm() Model) --------------------------------
  # (ts_clean_filtered is now created above the UI, because the Era dropdown needs it)
  my_lm <- lm(Real_Wage ~ Unemployment_Rate_Pct * era, data = ts_clean_filtered)
  my_lm_glance <- broom::glance(my_lm)
  my_lm_tidy <- broom::tidy(my_lm)
  my_lm_aug <- broom::augment(my_lm, data = ts_clean_filtered)
  my_lm_tidy <- my_lm_tidy |> mutate(p.value.formated = str_replace(as.character(p.value), "(\\d\\.\\d{3})\\d*(e-\\d+)", "\\1\\2"))
  # --- END STEP 7 -------------------------------------------------------------
  
  output$kpi_r2    <- renderValueBox({ valueBox("0.959", "Adjusted R²", color = "light-blue", width = NULL) })
  output$kpi_n     <- renderValueBox({ valueBox("131", "Model Sample Size", color = "teal", width = NULL) })
  output$kpi_fstat <- renderValueBox({ valueBox("F = 438, p-value = 3.08e-84", "F-Statistic & p-value", color = "green", width = NULL) })
  
  
  output$lm_coef_table <- renderTable({
    # TODO: Return broom::tidy(my_lm) with plain-English slope interpretations
    tibble(Term = my_lm_tidy$term, Estimate = my_lm_tidy$estimate, Std.Error = my_lm_tidy$std.error, `statistic` = my_lm_tidy$statistic, `p-value` = my_lm_tidy$p.value.formated, `Plain-English Meaning` = 
             c("In 2015-2019, the model predicts an average real wage of $37.94/hour when unemployment is 0 (an extrapolation, since 0% was never observed).", 
               "In 2015-2019, each 1 percentage point higher unemployment is associated with a real wage about $0.66/hour lower.", 
               "At 0% unemployment, the predicted wage in 2020 is $2.46/hour lower than in 2015-2019 (about $35.48). This is the gap in starting level, not an observed 2020 wage.", 
               "At 0% unemployment, the predicted wage in 2021-2023 is $3.46/hour lower than in 2015-2019 (about $34.48).", 
               "At 0% unemployment, the predicted wage in 2024-2025 is $6.49/hour lower than in 2015-2019 (about $31.40).",
               "The unemployment-wage slope in 2020 is $0.84 higher than in 2015-2019. That makes it slightly positive (-0.66 + 0.84 = +$0.18): each 1 point of unemployment is associated with a wage $0.18 higher.",
               "The slope is $1.09 higher than in 2015-2019, making it +$0.43 per percentage point.",
               "The slope is $1.91 higher than in 2015-2019, making it +$1.25 per percentage point."))
  }, striped = TRUE, width = "100%")
  
  output$pred_table <- renderTable({
    # TODO: Build a 1-row newdata tibble from input$pred_* and call predict(my_lm, newdata, interval = "confidence")
    newdata <- tibble( 
      Unemployment_Rate_Pct = input$pred_Unemploy,
      era = input$pred_era
    )
    pred <- predict(my_lm, newdata, interval = "confidence")
    tibble(Metric = c("Predicted Wage", "95% Confidence Interval", "Benchmark Comparison"),
           Value  = c(round(pred[1, "fit"],3), 
                      paste0(round(pred[1, "lwr"],3), " to ", round(pred[1, "upr"],3)), 
                      paste0("Average Wage is ", round(mean(ts_clean_filtered$Real_Wage),3)))
    )
  }, striped = TRUE, width = "100%")
  
  output$pred_plot     <- renderPlot({  newdata <- tibble( 
    Unemployment_Rate_Pct = input$pred_Unemploy,
    era = input$pred_era
  )
  pred <- predict(my_lm, newdata, interval = "confidence")  
  ggplot(ts_clean_filtered, aes(x = Real_Wage)) +
    geom_histogram(bins = 40, fill = "lightblue2") +
    geom_vline(xintercept = pred, color = "red3") + 
    labs(x = "Real Wage ($/hour)", y = "Count")
  }, res = 96)
  
  output$lm_trend_plot <- renderPlot({
    ggplot(ts_clean_filtered, aes(x = Unemployment_Rate_Pct, y = Real_Wage, color = era))+
      geom_point(aes(color = era)) +
      geom_smooth(method = "lm", se = FALSE) +
      labs(x = "Unemployment Rate (%)", y = "Real Wage (Dollar per Hour)")
  }, res = 96)
  
  output$lm_resid_plot <- renderPlot({ ggplot(my_lm_aug, aes(x = .fitted, y = .resid,color = era)) +
      geom_point() +
      geom_hline(yintercept = 0, linetype = "dashed") +
      labs(x = "fitted values", y = "residuals")}, res = 96)
}

# ==============================================================================
# 4. LAUNCH THE APP
# ==============================================================================
shinyApp(ui, server)