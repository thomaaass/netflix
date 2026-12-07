# Specifications fixed before evaluating the series.
night_in_spec <- list(
  years = 2015:2025,
  covid_years = 2021:2022,
  pre_covid_years = 2015:2020, # Compare the first and last March-ending observations.
  days_per_year = 365,
  days_per_week = 7L, # Show adult outings per week as a second reporting unit.
  cost_out_0 = c(central = 25, lower = 15, higher = 40),
  price_elasticity = c(central = -0.75, low = -0.3, high = -1.4),
  streaming_shares = c(0.25, 0.5, 0.75),
  fallback_share = 0.5,
  share_tolerance = 0.25,
  takeup_regressors = c(any = "d_takeup_any_t", netflix = "d_takeup_netflix_t", survey = "d_streaming_t"),
  expected_outing_share = c(0.03, 0.40),
  expected_real_price_rise = c(0, 0.20),
  income_source = "chitnis_sorrell_2015.pdf",
  streaming_line = "9.4.3.6",
  all_items = "D7BT",
  spending_files = c(
    sprintf("a1_financialyearending%d.xls", 2015:2018),
    "spending_fye2001tofye2019.xlsx",
    sprintf("spending_fye%d.xlsx", 2020:2025)
  )
)

outing_lines <- data.frame(
  code = c("11.1.1", "11.1.2", "9.4.2.1", "9.4.2.2", "9.4.1.1", "9.4.4.1"),
  label = c(
    "Restaurant and café meals",
    "Alcoholic drinks away from home",
    "Cinema",
    "Theatre, concerts and shows",
    "Spectator sports",
    "Clubs, dances, discos and bingo"
  ),
  cpi = c("D7EW", "D7EW", "D7FI", "D7FI", "D7FH", "D7FH"),
  match_reason = c(
    "Restaurant and café prices, including pub meals",
    "The catering class also covers on-trade drinks",
    "Cinema admission falls within cultural services",
    "Theatre and concerts fall within cultural services",
    "Sporting attendance falls within recreational and sporting services",
    "Recreational admission proxy. This spending line has no exact CPI class"
  ),
  income_group = c(rep("restaurants", 2), rep("recreation", 4)),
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

# Prefer one publisher's monthly UK admissions with full April–March coverage.
# Sum the months before dividing by the existing household count. Use calendar
# years only if a full monthly run is unavailable. Calculate cash per visit
# only if the same table gives equivalent UK box office takings.
cinema_report_spec <- list(
  early_file = "ukca_annual_report_2015.pdf", early_page = 7L,
  monthly_file = "ukca_monthly_admissions_2016_2025.html",
  period = "Year to March"
)

report_years <- c(2015L, 2020L, 2025L)
# Count outings per household per year as the sum of six activities. For the
# Family Spending lines, count one occasion per recording household per
# two-week diary, including cinema. Museums, zoos and
# attractions are left out as mainly family day trips.
# Apply the earlier price elasticity to the fixed-basket relative price.
# Assume one displaced outing per quarter per additional streaming household.
# Add this displacement back at each year's observed conditions to show how
# outings would differ if streaming reach stayed at its 2015 level.
going_out_story_spec <- list(
  activity_lines = data.frame(
    label = c("Restaurant or café meals", "Alcoholic drinks out", "Cinema visits",
              "Theatre, concerts and shows", "Spectator sports", "Clubs, dances and bingo"),
    code = c("11.1.1", "11.1.2", "9.4.2.1", "9.4.2.2", "9.4.1.1", "9.4.4.1"),
    diary = c(TRUE, TRUE, TRUE, TRUE, TRUE, TRUE)
  ),
  activity_period_years = c(2015L, 2020L, 2022L, 2025L),
  diary_days = 14L,
  weeks_per_year = 52,
  price_elasticity = night_in_spec$price_elasticity[["central"]],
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

# Compare Netflix spending at the two March endpoints only. Annualise the
# March Standard monthly list price times the same Q1 Barb access count,
# divide by the main ONS household estimates, and deflate with all-items CPI.
# Use the published two-screen HD tariff before the May 2015 increase, and
# the nominal March 2025 column of Ofcom's price file. Change only the net
# deduction. The main stay-in cost, split and timing estimates use v2 inputs.
netflix_deduction_spec <- list(
  quarter = "Q1", months_per_year = 12L,
  early_source = "ofcom_netflix_case_study_2014.pdf", early_page = 6L,
  recent_source = "ofcom_pricing_2025_data.csv", recent_plan = "Netflix Standard",
  # Ofcom's 2020 pricing report says Standard rose by £1 to £8.99 in October 2019,
  # which sets March 2019 at £7.99 and March 2020 at £8.99. Ofcom does not report
  # the March 2016 to 2018 prices.
  rise_source = "ofcom_pricing_trends_2020.pdf",
  rise_text = "standard \\(up £1 to £8.99\\)"
)

# Sum the four seasonally unadjusted ONS household-sector B.6g quarters to
# March. Divide by the same all-household estimate used in the main model and
# deflate with its all-items CPI. Keep the same income elasticity, price path
# and adult counts. Only replace the income series in the comparison split.
disposable_income_spec <- list(file = "ons_habn_202609.csv", series = "HABN", gbp_per_unit = 1e6)

# Use printed household percentages (including Ofcom's whole-percent chart
# labels) where available. Convert counts using same-quarter Barb household
# totals or the implied total from Barb's counts and published overall access
# share. For Q3 2022 use the next quarter's implied total, as its Barb release
# reports counts for both quarters and only a Q4 percentage. Retain that flag.

# The Netflix proxy would use the sum of quarterly homes with access times the
# corresponding nominal list prices, divided by households. Barb has missing
# quarters, and the early Ofcom monthly list-price history appears in a chart.
# Use the survey line throughout, including its pre-2019 rental-only label.
#
# The outing-price basket is weighted by base-year expenditure shares after
# rebasing the class indices to the FYE 2015 averages. Income elasticities are
# weighted by the same spending mix, mapping meals and away-from-home drinks to
# restaurants and hotels and the five admissions lines to recreation and culture.
#
# Attribute changes in this order: the price gap, then the income multiplier,
# then the unexplained shift. Apply the same adult count to all three paths in
# each year. Account separately for different counts when comparing households.
#
# Use changes since FYE 2015 for each timing regressor. Only the any-service
# fit B can replace the fixed share. Netflix is a check. The survey line is a
# comparison with the 2019 classification break. For every scenario refit
# both models with and without COVID years. Show fit A's raw implied share,
# including values outside [0, 1], as the comparison without a time trend.
# Preserve signed outputs. An end-year shift at or below zero gives no evidence
# of an unexplained fall.
#
# Report the pre-COVID endpoint alongside the two decade endpoints. Show the
# signed net range at 25%, 50% and 75% with the central price elasticity. For
# the waterfall use the existing end-year effects, with the adult count last
# in the display. Align take-up and outings panels on the same year axis.
