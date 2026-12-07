# Specifications fixed before evaluating the series.
night_in_spec <- list(
  years = 2015:2025,
  covid_years = 2021:2022,
  pre_covid_years = 2015:2020,
  days_per_year = 365,
  days_per_week = 7L,
  all_items = "D7BT",
  spending_files = c(
    sprintf("a1_financialyearending%d.xls", 2015:2018),
    "spending_fye2001tofye2019.xlsx",
    sprintf("spending_fye%d.xlsx", 2020:2025)
  )
)

# The six going-out activities, their Family Spending lines and the CPI class used for each price.
outing_lines <- data.frame(
  code = c("11.1.1", "11.1.2", "9.4.2.1", "9.4.2.2", "9.4.1.1", "9.4.4.1"),
  label = c("Restaurant or café meals", "Alcoholic drinks out", "Cinema visits",
            "Theatre, concerts and shows", "Spectator sports", "Clubs, dances and bingo"),
  cpi = c("D7EW", "D7EW", "D7FI", "D7FI", "D7FH", "D7FH"),
  stringsAsFactors = FALSE
)

# Match household counts and adult population in the same April–June quarter of
# the named year. These are scaling estimates for financial years ending in March.
household_reference_quarter <- "Apr-Jun"
adult_population_codes <- c(
  active_16_plus = "MGSF", inactive_16_plus = "MGSI",
  active_16_17 = "YBZL", inactive_16_17 = "YCAS"
)

# Report price changes from the unrounded March-year observations. Rebase each
# series to its FYE 2015 value for comparison, including the relative basket.
price_report_columns <- c(
  "All consumer prices" = "cpi_all_t",
  "Restaurant and café prices" = "D7EW",
  "Going-out basket" = "cpi_out_t",
  "Going-out basket relative to all prices" = "price_rel_t"
)

# Report annual household access as shares and endpoint changes in percentage points.
takeup_report_columns <- c("Any subscription streaming service" = "takeup_any_t", "Netflix" = "takeup_netflix_t")

# Compare catering class 11.1 in Consumer Trends and Family Spending. Sum the
# unadjusted national accounts quarters from April to March and divide by the
# existing household counts. Convert the weekly survey amounts with 365 / 7.
# Use the national accounts current-to-volume ratio for both sources and
# express real pounds at FYE 2025 prices. Both real indices start at FYE 2015.
catering_report_spec <- list(
  file = "ons_consumer_trends_202609.csv",
  cash_series = "ADIG", volume_series = "ADML", survey_line = "11.1", survey_label = "Catering services",
  gbp_per_unit = 1e6
)

# Divide the rounded A1 counts by the published sample size for the two-week
# diary. Use a separate share for each line, since the households can overlap.
diary_report_spec <- list(
  sample_label = "Total number of households",
  meal_line = "11.1.1", drink_line = "11.1.2"
)

# Count outings per household per year as the sum of the six activities: one
# occasion per recording household per two-week diary. Museums, zoos and
# attractions are left out as mainly family day trips. Apply the price
# elasticity to the fixed-basket relative price. Assume four displaced outings a
# year per additional streaming household, added back at each year's observed
# conditions to show outings at 2015 streaming reach.
going_out_story_spec <- list(
  activity_period_years = c(2015L, 2020L, 2022L, 2025L),
  diary_days = 14L,
  weeks_per_year = 52,
  # Law, Smith and Cornelsen (2022), restaurant food and non-alcoholic drinks.
  price_elasticity = -0.75,
  displaced_outings_per_year = 4L,
  cost_per_household_outing = 40,
  entertainment_codes = outing_lines$code[startsWith(outing_lines$code, "9.")]
)

# Use Barb household access, including free trials where the survey counted them.
# Average the available Apr–Mar quarters equally. The Ofcom 2026 fieldwork gaps
# are the only omissions. The second Q2 2014 in the Barb guide is Q3 2014.
barb_takeup_spec <- list(
  guide = "barb_2018_guide.pdf",
  counts = "bfi_2023_film_on_digital_video.xlsx",
  network = "barb_network_2019_q2.pdf",
  no_fieldwork = c("2020 Q2", "2020 Q4", "2021 Q1"),
  chart_labels = data.frame(
    quarter = c("2018 Q4", "2019 Q1", "2019 Q4", "2020 Q1", "2020 Q3", "2021 Q2"),
    report = c(2022L, 2026L, 2022L, 2026L, 2022L, 2026L),
    x = c(276L, 211L, 321L, 244L, 356L, 284L)
  ),
  # Use the current-quarter observation first, then a comparison where needed.
  releases = list(
    barb_2021_q4 = c("2021 Q4", "2021 Q3"),
    barb_2022_q1 = "2022 Q1",
    barb_2022_q2 = "2022 Q2",
    barb_2022_q4 = c("2022 Q4", "2022 Q3"),
    barb_2023_q1 = "2023 Q1",
    barb_2023_q3 = c("2023 Q3", "2023 Q2"),
    barb_2023_q4 = "2023 Q4",
    barb_2024_q2 = c("2024 Q2", "2024 Q1"),
    barb_2024_q3 = "2024 Q3",
    barb_2024_q4 = "2024 Q4",
    barb_2025_q1 = "2025 Q1"
  )
)

# Netflix Standard monthly list prices in March. The 2015 price is the
# two-screen HD tariff before the May 2015 increase; 2021 to 2025 come from
# Ofcom's nominal price table. Ofcom's 2020 pricing report says Standard rose by
# £1 to £8.99 in October 2019, which sets March 2019 at £7.99 and March 2020 at
# £8.99. Ofcom does not report the March 2016 to 2018 prices.
netflix_price_spec <- list(
  early_source = "ofcom_netflix_case_study_2014.pdf", early_page = 6L,
  recent_source = "ofcom_pricing_2025_data.csv", recent_plan = "Netflix Standard",
  rise_source = "ofcom_pricing_trends_2020.pdf",
  rise_text = "standard \\(up £1 to £8.99\\)"
)
