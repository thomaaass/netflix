combine_annual_inputs <- function(spending, population, spec, takeup) {
  stopifnot(identical(population$fye, spec$years))
  going_out <- spending[spending$code %in% outing_lines$code, ]
  annual <- data.frame(
    fye = spec$years,
    spend_t = as.numeric(tapply(going_out$spend_week, going_out$fye, sum)),
    population[c("households", "adults_t")]
  )
  takeup <- takeup[takeup$fye %in% spec$years, ]
  quarters <- split(takeup, takeup$fye)
  stopifnot(identical(as.integer(names(quarters)), spec$years), all(vapply(quarters, nrow, integer(1L)) == 4L))
  annual$takeup_any_t <- vapply(quarters, function(rows) mean(rows$any_share, na.rm = TRUE), numeric(1L))
  annual$takeup_netflix_t <- vapply(quarters, function(rows) mean(rows$netflix_share, na.rm = TRUE), numeric(1L))
  annual
}
