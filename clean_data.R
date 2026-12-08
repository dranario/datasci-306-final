# ============================================================
# clean_data.R  (Part 1: QCEW county data cleaning)
# Teammates: put source("clean_data.R") at the top of your file
# to get qcew_clean, audit_qcew, county_counts, features_table
# ============================================================
library(tidyverse)

# ---- State lookup (copied from starter app.R) ----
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

# ---- Step 0: Read raw data (force FIPS + codes to text) ----
qcew_raw <- read_csv(
  "data/bls_qcew_county.csv",
  col_types = cols(area_fips = col_character(),
                   industry_code = col_character(),
                   qtr = col_character())
)

# ---- Step 1: Drop Total_All_Industries (would double-count workers) ----
step1 <- qcew_raw |>
  filter(industry_label != "Total_All_Industries")

# ---- Step 2: Drop non-county rows (statewide "000", unknown "999") ----
step2 <- step1 |>
  filter(!str_detect(area_fips, "(000|999)$"))

# ---- Step 3: Keep 50 states + DC only (drop PR "72", VI "78") ----
step3 <- step2 |>
  filter(str_sub(area_fips, 1, 2) <= "56")

# ---- Step 4: Drop missing / zero / negative values ----
# (filter() also drops NAs, since NA > 0 is not TRUE)
step4 <- step3 |>
  filter(annual_avg_emplvl > 0,
         annual_avg_estabs > 0,
         annual_avg_wkly_wage > 0)

# ---- Step 5: Clean labels, add state info, engineer features ----
qcew_clean <- step4 |>
  mutate(
    state_fips        = str_sub(area_fips, 1, 2),
    industry          = str_replace_all(industry_label, "_", " "),
    workers_per_estab = annual_avg_emplvl / annual_avg_estabs
  ) |>
  left_join(state_lookup, by = "state_fips") |>
  # Flag extreme upper-tail values within each industry (Q3 + 3*IQR rule)
  group_by(industry) |>
  mutate(
    wpe_outlier  = workers_per_estab >
      quantile(workers_per_estab, 0.75) + 3 * IQR(workers_per_estab),
    wage_outlier = annual_avg_wkly_wage >
      quantile(annual_avg_wkly_wage, 0.75) + 3 * IQR(annual_avg_wkly_wage)
  ) |>
  ungroup()

# ---- Counties reported per industry (shows disclosure suppression) ----
county_counts <- qcew_clean |>
  count(industry, name = "counties_reported") |>
  arrange(desc(counties_reported))

# ---- Audit table for Tab 1 (teammates add their rows later) ----
# ---- Audit table for Tab 1 (teammates add their rows later) ----
audit_qcew <- tibble(
  dataset = "bls_qcew_county.csv",
  issue = c(
    "Total_All_Industries rows mixed in with individual industries",
    "Statewide (000) and unknown-county (999) FIPS rows",
    "U.S. territories (Puerto Rico 72, Virgin Islands 78)",
    "Missing, zero, or negative employment / establishments / wages",
    "Leading zeros in area_fips (e.g. 01001)",
    "Fewer counties reported for some industries",
    "Extreme upper-tail outliers in small counties"
  ),
  action = c(
    "Removed to avoid double-counting workers",
    "Removed with end-anchored regex (000|999)$",
    "Kept state FIPS <= 56 (50 states + DC)",
    "Removed so ratios and log scales work",
    "Read area_fips as character, not number",
    "Kept as is; documented (BLS suppresses small counties for privacy)",
    paste0("Flagged, not removed (", sum(qcew_clean$wpe_outlier), " workplace-size and ",
           sum(qcew_clean$wage_outlier), " wage outliers); filter with wpe_outlier / wage_outlier")
  ),
  rows_removed = c(
    nrow(qcew_raw) - nrow(step1),
    nrow(step1)    - nrow(step2),
    nrow(step2)    - nrow(step3),
    nrow(step3)    - nrow(step4),
    0, 0, 0
  )
)

# ---- Engineered features table for Tab 1 ----
features_table <- tibble(
  feature = c("Real_Wage", "quits_to_layoffs", "workers_per_estab"),
  dataset = c("bls_timeseries.csv", "bls_timeseries.csv", "bls_qcew_county.csv"),
  formula = c("Avg_Hourly_Earnings_Private * (CPI_base / CPI_All_Items)",
              "JOLTS_Quits_k / JOLTS_Layoffs_Discharges_k",
              "annual_avg_emplvl / annual_avg_estabs"),
  meaning = c("Hourly pay adjusted for inflation (constant dollars)",
              "Above 1 = workers quitting faster than being laid off",
              "Average number of workers per business location")
)

# Clean up temporary step tables
rm(step1, step2, step3, step4)