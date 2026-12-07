make_price_basket <- function(spending, annual_cpi, lines, base_year) {
  basket <- lines
  base <- spending[spending$fye == base_year, ]
  basket$base_spend_week <- base$spend_week[match(basket$code, base$code)]
  basket$weight <- basket$base_spend_week / sum(basket$base_spend_week)
  basket$cpi_base <- vapply(basket$cpi, function(id) {
    annual_cpi[[id]][match(base_year, annual_cpi$fye)]
  }, numeric(1L))

  components <- as.matrix(annual_cpi[basket$cpi])
  relatives <- sweep(components, 2L, basket$cpi_base, FUN = "/")
  list(basket = basket, cpi_out_t = as.vector(100 * relatives %*% basket$weight))
}

combine_annual_inputs <- function(spending, cpi, population, basket, spec, takeup, catering) {
  stopifnot(identical(cpi$fye, spec$years), identical(population$fye, spec$years))
  going_out <- spending[spending$code %in% basket$basket$code, ]
  annual <- data.frame(
    fye = spec$years, years_t = spec$years - spec$years[1L],
    covid = spec$years %in% spec$covid_years,
    spend_t = as.numeric(tapply(going_out$spend_week, going_out$fye, sum)),
    cpi_all_t = cpi[[spec$all_items]],
    cpi_out_t = basket$cpi_out_t,
    cpi[unique(basket$basket$cpi)],
    population[c("households", "adults_18_plus", "adults_t")]
  )
  takeup <- takeup[takeup$fye %in% spec$years, ]
  quarters <- split(takeup, takeup$fye)
  stopifnot(identical(as.integer(names(quarters)), spec$years), all(vapply(quarters, nrow, integer(1L)) == 4L))
  annual$takeup_any_t <- vapply(quarters, function(rows) mean(rows$any_share, na.rm = TRUE), numeric(1L))
  annual$takeup_netflix_t <- vapply(quarters, function(rows) mean(rows$netflix_share, na.rm = TRUE), numeric(1L))
  annual$takeup_quarters_t <- vapply(quarters, function(rows) sum(!is.na(rows$any_share)), integer(1L))

  survey <- spending[spending$code == catering_report_spec$survey_line, ]
  stopifnot(identical(catering$fye, spec$years), identical(survey$fye, spec$years))
  implied_price <- catering$cash_gbp / catering$volume_gbp
  annual$catering_deflator_t <- implied_price / tail(implied_price, 1L)
  annual$catering_accounts_cash_t <- catering$cash_gbp / annual$households
  annual$catering_survey_cash_t <- survey$spend_week * spec$days_per_year / spec$days_per_week
  annual$catering_accounts_real_t <- annual$catering_accounts_cash_t / annual$catering_deflator_t
  annual$catering_survey_real_t <- annual$catering_survey_cash_t / annual$catering_deflator_t
  annual$catering_accounts_index_t <- 100 * annual$catering_accounts_real_t / annual$catering_accounts_real_t[1L]
  annual$catering_survey_index_t <- 100 * annual$catering_survey_real_t / annual$catering_survey_real_t[1L]

  diary <- spending[spending$code == "Total expenditure", ]
  meals <- spending[spending$code == diary_report_spec$meal_line, ]
  drinks <- spending[spending$code == diary_report_spec$drink_line, ]
  stopifnot(
    identical(diary$fye, spec$years), identical(meals$fye, spec$years), identical(drinks$fye, spec$years),
    all(meals$recording_households >= 0 & meals$recording_households <= diary$recording_households),
    all(drinks$recording_households >= 0 & drinks$recording_households <= diary$recording_households)
  )
  annual$meal_recording_share_t <- meals$recording_households / diary$recording_households
  annual$drink_recording_share_t <- drinks$recording_households / diary$recording_households
  # Express spending in prices for the final year, deflated by all-items CPI.
  annual$deflator_t <- tail(annual$cpi_all_t, 1L) / annual$cpi_all_t
  annual$real_spend_t <- annual$spend_t * annual$deflator_t
  annual$price_rel_t <- (annual$cpi_out_t / annual$cpi_all_t) / (annual$cpi_out_t[1L] / annual$cpi_all_t[1L])
  annual
}

write_annual_series <- function(series, spending, spec, path) {
  for (key in unique(spending$code)) {
    rows <- spending[spending$code == key, ]
    stopifnot(identical(rows$fye, spec$years))
    code <- if (key == "Total expenditure") "total" else gsub(".", "_", key, fixed = TRUE)
    columns <- paste0("a1_", code, c("_gbp_week", "_recording_hh", "_se_pct"))
    series[columns] <- rows[c("spend_week", "recording_households", "se_pct")]
  }
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  write.csv(series, path, row.names = FALSE, na = "")
}
