# Specifications fixed before evaluating the series.
night_in_spec <- list(
  years = 2015:2025,
  covid_years = 2021:2022,
  days_per_week = 7L,
  spending_files = c(
    sprintf("a1_financialyearending%d.xls", 2015:2018),
    "spending_fye2001tofye2019.xlsx",
    sprintf("spending_fye%d.xlsx", 2020:2025)
  )
)

# The six going-out activities and their Family Spending lines.
outing_lines <- data.frame(
  code = c("11.1.1", "11.1.2", "9.4.2.1", "9.4.2.2", "9.4.1.1", "9.4.4.1"),
  label = c("Restaurant or café meals", "Alcoholic drinks out", "Cinema visits",
            "Theatre, concerts and shows", "Spectator sports", "Clubs, dances and bingo"),
  stringsAsFactors = FALSE
)

# Match household counts and adult population in the same April–June quarter of
# the named year. These are scaling estimates for financial years ending in March.
household_reference_quarter <- "Apr-Jun"
adult_population_codes <- c(
  active_16_plus = "MGSF", inactive_16_plus = "MGSI",
  active_16_17 = "YBZL", inactive_16_17 = "YCAS"
)

# Count outings per household per year as the sum of the six activities: one
# occasion per recording household per two-week diary. Museums, zoos and
# attractions are left out as mainly family day trips.
going_out_story_spec <- list(
  activity_period_years = c(2015L, 2020L, 2022L, 2025L),
  diary_days = 14L,
  weeks_per_year = 52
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

# In-home video viewing, minutes per person aged 4+ per day, all from Barb via
# Ofcom. 2010 is broadcast TV on TV sets (2016 UK TV charts, key metrics; other
# TV set use was not reported). 2015 is total TV screen time (2016 TV report,
# Figure 2.42): broadcast viewing up to 28 days after airing, plus "unmatched"
# TV set use, which includes Netflix and other SVoD, apps and gaming. 2025 is
# Media Nations 2026 Figure 11, all devices at home, excluding console gaming.
# 2015 streaming borrows Ofcom's 2017 figure, see svod_2017 below.
# Chart numbers not in the PDF text are typed here and checked against totals.
viewing_spec <- list(
  recent_source = "ofcom_media_nations_2026.pdf", recent_page = 18L,
  recent_checks = c("4 hours 23", "1 hour and 51 minutes", "28 minutes per person per day",
                    "42 minutes per person per", "51 minutes per day"),
  early_source = "ofcom_cmr_2016_uk_tv_charts.pdf", early_page = 2L,
  early_row = "Minutes spent watching TV per day (per person aged 4+)",
  screen_source = "ofcom_cmr_2016_uk_tv.pdf", screen_page = 46L,
  screen_checks = c("252 251 Total TV screen time", "27 30 Unmatched", "193 188"),
  screen_2015 = c(broadcast = 251 - 30, unmatched = 30),
  # Ofcom has no 2015 streaming figure. Media Nations 2018 (corrected 11 March
  # 2019) gives 18 minutes of SVoD a day in 2017, on and off the TV set. It is
  # taken out of the 2015 unmatched minutes as a stand-in, overstating 2015.
  svod_2017 = 18,
  categories = c("Live and recorded TV", "Broadcaster on-demand", "Subscription streaming",
                 "YouTube and video sharing", "Other TV set use"),
  minutes_2025 = c(111, 28, 42, 51, 31)
)
