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

combine_annual_inputs <- function(spending, cpi, population, basket, spec, takeup = NULL,
                                  catering = NULL, cinema = NULL) {
  stopifnot(identical(cpi$fye, spec$years), identical(population$fye, spec$years))
  going_out <- spending[spending$code %in% basket$basket$code, ]
  annual <- data.frame(
    fye = spec$years, years_t = spec$years - spec$years[1L],
    covid = spec$years %in% spec$covid_years,
    spend_t = as.numeric(tapply(going_out$spend_week, going_out$fye, sum)),
    total_spend_t = spending$spend_week[spending$code == "Total expenditure"],
    survey_streaming_week = spending$spend_week[spending$code == spec$streaming_line],
    cpi_all_t = cpi[[spec$all_items]],
    cpi_out_t = basket$cpi_out_t,
    cpi[unique(basket$basket$cpi)],
    population[c("households", "adults_18_plus", "adults_t")]
  )
  if (!is.null(takeup)) {
    takeup <- takeup[takeup$fye %in% spec$years, ]
    quarters <- split(takeup, takeup$fye)
    stopifnot(identical(as.integer(names(quarters)), spec$years), all(vapply(quarters, nrow, integer(1L)) == 4L))
    annual$takeup_any_t <- vapply(quarters, function(rows) mean(rows$any_share, na.rm = TRUE), numeric(1L))
    annual$takeup_netflix_t <- vapply(quarters, function(rows) mean(rows$netflix_share, na.rm = TRUE), numeric(1L))
    annual$d_takeup_any_t <- annual$takeup_any_t - annual$takeup_any_t[1L]
    annual$d_takeup_netflix_t <- annual$takeup_netflix_t - annual$takeup_netflix_t[1L]
    annual$takeup_quarters_t <- vapply(quarters, function(rows) sum(!is.na(rows$any_share)), integer(1L))
    annual$takeup_fieldwork_gap_t <- annual$takeup_quarters_t < 4L
  }
  if (!is.null(catering)) {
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
  }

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
  if (!is.null(cinema)) {
    stopifnot(identical(cinema$fye, spec$years))
    annual$cinema_admissions_t <- cinema$cinema_admissions_t
    annual$cinema_visits_per_hh_t <- cinema$cinema_admissions_t / annual$households
  }
  annual
}

estimate_outings <- function(data, cost_out_0, spec) {
  cpi_all_0 <- data$cpi_all_t[1L]
  cpi_all_end <- tail(data$cpi_all_t, 1L)
  data$deflator_t <- cpi_all_end / data$cpi_all_t
  data$real_spend_t <- data$spend_t * data$deflator_t
  data$price_rel_t <- (data$cpi_out_t / data$cpi_all_t) / (data$cpi_out_t[1L] / cpi_all_0)
  data$cost_out_t <- cost_out_0 * data$price_rel_t

  data$outings_t <- data$real_spend_t * spec$days_per_year / 7 / data$cost_out_t
  data$share_out_t <- data$outings_t / (data$adults_t * spec$days_per_year)
  if (tail(data$outings_t, 1L) >= data$outings_t[1L]) {
    stop(
      sprintf("Going-out volume did not fall. Outings per household were %.2f in FYE %d and %.2f in FYE %d.",
              data$outings_t[1L], data$fye[1L], tail(data$outings_t, 1L), tail(data$fye, 1L)),
      call. = FALSE
    )
  }
  stopifnot(all(is.finite(data$share_out_t)), all(data$share_out_t > 0 & data$share_out_t < 1))
  data
}

audit_outing_units <- function(data, cost_out_0, spec) {
  # Recompute adult-day participation in nominal pounds, without the annual multiplier.
  nominal_cost_0 <- cost_out_0 * data$cpi_all_t[1L] / tail(data$cpi_all_t, 1L)
  nominal_cost <- nominal_cost_0 * data$cpi_out_t / data$cpi_out_t[1L]
  share_from_daily_spend <- data$spend_t / 7 / (nominal_cost * data$adults_t)
  real_price_rise <- (tail(data$cpi_out_t, 1L) / data$cpi_out_t[1L]) /
    (tail(data$cpi_all_t, 1L) / data$cpi_all_t[1L]) - 1
  stopifnot(
    isTRUE(all.equal(data$share_out_t, share_from_daily_spend, tolerance = 1e-12)),
    isTRUE(all.equal(tail(data$price_rel_t, 1L) - 1, real_price_rise, tolerance = 1e-12)),
    isTRUE(all.equal(data$adults_t, data$adults_18_plus / data$households, tolerance = 1e-12))
  )
  share_ok <- data$share_out_t >= spec$expected_outing_share[1L] &
    data$share_out_t <= spec$expected_outing_share[2L]
  list(
    share_failures = data[!share_ok, c("fye", "share_out_t")],
    real_price_rise = real_price_rise,
    real_price_ok = real_price_rise >= spec$expected_real_price_rise[1L] &&
      real_price_rise <= spec$expected_real_price_rise[2L]
  )
}

adjust_for_income <- function(data, income_elasticity, income = NULL) {
  data$real_total_t <- data$total_spend_t * data$deflator_t
  if (is.null(income)) income <- data$real_total_t
  stopifnot(length(income) == nrow(data), all(is.finite(income) & income > 0))
  data$income_rel_t <- income / income[1L]
  data$income_factor_t <- data$income_rel_t^income_elasticity
  data$share_adj_t <- data$share_out_t / data$income_factor_t
  stopifnot(all(is.finite(data$share_adj_t)), all(data$share_adj_t > 0 & data$share_adj_t < 1))
  data
}

add_streaming_cost <- function(data, spec) {
  data$streaming_t <- data$survey_streaming_week * spec$days_per_year / 7 * data$deflator_t
  data$d_streaming_t <- data$streaming_t - data$streaming_t[1L]
  data$cost_in_t <- data$streaming_t / (data$adults_t * spec$days_per_year * (1 - data$share_out_t))
  data$gap_t <- data$cost_out_t - data$cost_in_t
  data
}

calibrate_outing_model <- function(data, price_elasticity) {
  gap_0 <- data$gap_t[1L]
  spread <- -data$cost_out_t[1L] * (1 - data$share_out_t[1L]) / price_elasticity
  logodds_t <- qlogis(data$share_adj_t)
  premium0 <- gap_0 + spread * logodds_t[1L]
  data$shift_t <- spread * (logodds_t[1L] - logodds_t) - (data$gap_t - gap_0)

  recovered <- plogis((premium0 - data$gap_t - data$shift_t) / spread)
  stopifnot(data$shift_t[1L] == 0, isTRUE(all.equal(recovered, data$share_adj_t, tolerance = 1e-12)))
  list(series = data, spread = spread, premium0 = premium0)
}

split_outing_changes <- function(model, spec) {
  data <- model$series
  adult_days <- spec$days_per_year * data$adults_t
  same_adult_count_base <- data$share_out_t[1L] * adult_days
  data$price_only_share_t <- plogis((model$premium0 - data$gap_t) / model$spread)
  data$price_income_share_t <- data$price_only_share_t * data$income_factor_t
  stopifnot(all(data$price_income_share_t >= 0 & data$price_income_share_t <= 1))

  data$price_outings_t <- adult_days * data$price_only_share_t
  data$price_income_outings_t <- adult_days * data$price_income_share_t
  data$adult_count_fall_t <- data$outings_t[1L] - same_adult_count_base
  data$price_fall_t <- same_adult_count_base - data$price_outings_t
  data$income_fall_t <- data$price_outings_t - data$price_income_outings_t
  data$unexplained_fall_t <- data$price_income_outings_t - data$outings_t
  data$total_fall_t <- data$outings_t[1L] - data$outings_t

  accounted_fall <- with(data, adult_count_fall_t + price_fall_t + income_fall_t + unexplained_fall_t)
  stopifnot(isTRUE(all.equal(data$total_fall_t, accounted_fall, tolerance = 1e-12)))
  data
}

streaming_regressions <- function(data, spec, regressor = "d_streaming_t") {
  stopifnot(regressor %in% names(data), all(is.finite(data[[regressor]])))
  last <- tail(data, 1L)
  formula_a <- reformulate(regressor, response = "shift_t", intercept = FALSE)
  formula_b <- reformulate(c(regressor, "years_t"), response = "shift_t", intercept = FALSE)
  run <- function(sample, label) {
    fit_a <- lm(formula_a, data = sample)
    fit_b <- lm(formula_b, data = sample)
    beta <- unname(c(coef(fit_a)[regressor], coef(fit_b)[regressor]))
    end_share <- if (last$shift_t == 0) {
      rep(NA_real_, length(beta))
    } else {
      beta * last[[regressor]] / last$shift_t
    }
    data.frame(
      sample = label, years = nrow(sample), model = c("A", "B"),
      streaming_coef = beta, trend_coef = c(NA_real_, coef(fit_b)[["years_t"]]),
      end_share = end_share
    )
  }

  fits <- rbind(run(data, "All years"), run(data[!data$covid, ], "Without COVID years"))
  trend <- fits[fits$model == "B", ]
  checks <- c(
    "Positive streaming coefficient in both B fits" =
      all(is.finite(trend$streaming_coef) & trend$streaming_coef > 0),
    "Both B shares between 0 and 1" =
      all(is.finite(trend$end_share) & trend$end_share >= 0 & trend$end_share <= 1),
    "B shares within tolerance" =
      all(is.finite(trend$end_share)) && abs(diff(trend$end_share)) <= spec$share_tolerance
  )
  stable <- all(checks)
  list(
    fits = fits, checks = checks, stable = stable,
    share = if (stable) trend$end_share[1L] else spec$fallback_share
  )
}

freed_spending <- function(model, a, spec, deduction = tail(model$series$d_streaming_t, 1L)) {
  end <- tail(model$series, 1L)
  power_cf <- (end$gap_t - model$premium0 + (1 - a) * end$shift_t) / model$spread
  share_cf_adj <- plogis(-power_cf)
  share_cf <- share_cf_adj * end$income_factor_t
  freed_gross <- spec$days_per_year * end$adults_t * end$gap_t * (share_cf - end$share_out_t)
  freed_net <- freed_gross - deduction

  data.frame(
    streaming_share = a, share_cf = share_cf,
    freed_gross = freed_gross, freed_net = freed_net,
    gross_uk = freed_gross * end$households, net_uk = freed_net * end$households
  )
}

run_outing_scenario <- function(inputs, cost_out_0, price_elasticity, income_elasticity, spec) {
  outings <- estimate_outings(inputs, cost_out_0, spec)
  audit <- audit_outing_units(outings, cost_out_0, spec)
  adjusted <- adjust_for_income(outings, income_elasticity)
  model <- calibrate_outing_model(add_streaming_cost(adjusted, spec), price_elasticity)
  model$series <- split_outing_changes(model, spec)
  model$attribution_tests <- lapply(spec$takeup_regressors, function(column) {
    streaming_regressions(model$series, spec, column)
  })
  model$attribution <- model$attribution_tests$any
  model$audit <- audit
  model
}

run_sensitivities <- function(inputs, spec, income_elasticity) {
  central_cost <- spec$cost_out_0[["central"]]
  central_elasticity <- spec$price_elasticity[["central"]]
  central <- run_outing_scenario(inputs, central_cost, central_elasticity, income_elasticity, spec)
  price <- lapply(spec$price_elasticity, function(elasticity) {
    model <- if (elasticity == central_elasticity) central else {
      run_outing_scenario(inputs, central_cost, elasticity, income_elasticity, spec)
    }
    comparison <- freed_spending(model, c(model$attribution$share, spec$streaming_shares), spec)
    data.frame(
      price_elasticity = elasticity, share_case = c("Selected", paste0(100 * spec$streaming_shares, "%")),
      selection = if (model$attribution$stable) "Fit B" else "Fixed fallback",
      comparison
    )
  })
  cost <- lapply(spec$cost_out_0, function(amount) {
    model <- if (amount == central_cost) central else {
      run_outing_scenario(inputs, amount, central_elasticity, income_elasticity, spec)
    }
    data.frame(
      cost_out_0 = amount, selection = if (model$attribution$stable) "Fit B" else "Fixed fallback",
      low_share_years = paste(model$audit$share_failures$fye, collapse = ", "),
      freed_spending(model, model$attribution$share, spec)
    )
  })
  list(central = central, price = do.call(rbind, price), cost = do.call(rbind, cost))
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
