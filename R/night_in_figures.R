draw_night_in_figures <- function(series, spec, directory = "figures", story = NULL) {
  library(ggplot2)
  bg <- "#FAF5EC"
  ink <- "#1A1A1A"
  green <- "#1F4A3A"
  rose <- "#A3223F"
  blue <- "#2F5D8A"
  chart_theme <- theme_minimal(base_size = 12) +
    theme(
      plot.background = element_rect(fill = bg, colour = NA),
      panel.background = element_rect(fill = bg, colour = NA),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_line(colour = "#E2DED2", linewidth = 0.35),
      axis.text = element_text(colour = "#6E6E6E", size = 10.5),
      plot.title = element_text(colour = ink, face = "bold", size = 14),
      plot.caption = element_text(colour = "#6E6E6E", hjust = 0, size = 9, margin = margin(t = 8)),
      plot.margin = margin(12, 16, 12, 16),
      legend.title = element_blank(),
      legend.position = "bottom"
    )

  shade_covid <- annotate(
    "rect", xmin = min(spec$covid_years) - 0.5, xmax = max(spec$covid_years) + 0.5,
    ymin = -Inf, ymax = Inf, fill = "#E2DED2", alpha = 0.7
  )
  plot_lines <- function(values, colours, title, y, source, y_labels = scales::label_number(),
                         label_ends = TRUE, base_index = FALSE, from_zero = TRUE, steps = character()) {
    paths <- do.call(rbind, lapply(names(values), function(label) {
      data.frame(fye = series$fye, value = values[[label]], measure = label)
    }))
    direct <- label_ends && length(values) > 1L
    figure <- ggplot(paths, aes(fye, value, colour = measure)) + shade_covid
    if (base_index) {
      figure <- figure + annotate("segment", x = min(spec$years), xend = max(spec$years), y = 100, yend = 100,
                                 linetype = "dashed", colour = "#A6A09A", linewidth = 0.4)
    }
    figure <- figure + geom_line(data = paths[!paths$measure %in% steps, ], linewidth = 0.85) +
      geom_step(data = paths[paths$measure %in% steps, ], linewidth = 0.85) + geom_point(size = 2.1)
    if (direct) {
      figure <- figure + geom_text(data = paths[paths$fye == max(spec$years), ], aes(label = measure),
                                   hjust = 0, nudge_x = 0.17, size = 3.3)
    }
    figure +
      scale_colour_manual(values = setNames(colours, names(values)), breaks = names(values),
                          guide = if (direct || length(values) == 1L) "none" else "legend") +
      scale_x_continuous(breaks = spec$years, expand = expansion(add = c(0.3, if (direct) 3.4 else 0.3))) +
      scale_y_continuous(labels = y_labels, limits = c(if (from_zero) 0 else NA, NA),
                         expand = expansion(mult = c(if (from_zero) 0 else 0.05, 0.08))) +
      labs(title = title, x = "Year ending in March", y = y, caption = source) +
      chart_theme
  }

  rebase <- function(values) 100 * values / values[1L]
  p1 <- plot_lines(
    list("Going-out basket" = rebase(series$cpi_out_t), "All consumer prices" = rebase(series$cpi_all_t)),
    c(green, blue), "The same going-out basket cost more", "Year to March 2015 = 100",
    "Source data from ONS consumer prices and fixed 2015 Family Spending basket weights.",
    base_index = TRUE, from_zero = FALSE
  )
  p2 <- plot_lines(
    list("Any streaming service" = series$takeup_any_t, "Netflix" = series$takeup_netflix_t), c(blue, rose),
    "Most households had access to streaming by 2025", "Share of UK households",
    "Sources include the Barb Establishment Survey, Ofcom Media Nations and BFI tables of Barb data.",
    y_labels = scales::label_percent()
  )
  p3 <- plot_lines(
    list("National accounts" = series$catering_accounts_index_t, "Family Spending" = series$catering_survey_index_t),
    c(green, blue), "Real catering spending followed different paths", "Year to March 2015 = 100",
    "Source data from ONS Consumer Trends, Family Spending and Families and Households.", base_index = TRUE
  )
  p4 <- plot_lines(
    list("Meal in a restaurant or café" = series$meal_recording_share_t,
         "Alcoholic drink away from home" = series$drink_recording_share_t), c(green, blue),
    "Fewer households recorded meals or drinks out", "Share of survey households",
    "Source data from ONS Family Spending Table A1, recording during the two-week diary.",
    y_labels = scales::label_percent()
  )
  p5 <- plot_lines(
    list("Visits per household" = series$cinema_visits_per_hh_t), green,
    "Cinema visits per household stayed below 2015 levels after COVID", "UK cinema visits per household",
    "Source data from the UK Cinema Association and ONS Families and Households."
  )

  dir.create(directory, showWarnings = FALSE, recursive = TRUE)
  charts <- list(p1, p2, p3, p4, p5)
  if (!is.null(story)) {
    p6 <- plot_lines(
      story$weekly_paths, c(green, blue),
      "What if streaming reach stayed at its 2015 level?", "Weekly outings per household (proxy)",
      "The counterfactual adds back assumed streaming displacement at each year's observed conditions.",
      label_ends = FALSE
    )
    activity_source <- "Source data from ONS Family Spending Table A1 and ONS household counts."
    weekly_names <- colnames(story$weekly_counts)
    weekly <- data.frame(fye = rep(series$fye, length(weekly_names)), value = as.vector(story$weekly_counts),
                         measure = factor(rep(weekly_names, each = nrow(series)), levels = rev(weekly_names)))
    p7 <- ggplot(weekly, aes(fye, value, fill = measure)) +
      shade_covid +
      geom_area(colour = bg, linewidth = 0.3) +
      scale_fill_manual(values = setNames(c(green, blue, rose, "#746542", "#C08A3E", "#7A8FA6"), weekly_names),
                        breaks = weekly_names) +
      guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
      scale_x_continuous(breaks = spec$years, expand = expansion(add = 0.3)) +
      scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.08))) +
      labs(title = "Households went out less after March 2020", x = "Year ending in March",
           y = "Outings per household per week", caption = activity_source) +
      chart_theme
    p8 <- plot_lines(
      story$spending_indices, c(green, blue, rose),
      "Real survey spending on going out fell", "Year to March 2015 = 100",
      "Source data from ONS Family Spending, consumer prices and the going-out activity index.",
      label_ends = FALSE, base_index = TRUE
    )
    period_years <- story$activity_period_years
    period_labels <- paste(head(period_years, -1L), tail(period_years, -1L), sep = "–")
    period_names <- names(story$period_series)
    periods <- do.call(rbind, lapply(seq_along(period_labels), function(i) {
      window <- series$fye >= period_years[i] & series$fye <= period_years[i + 1L]
      do.call(rbind, lapply(period_names, function(label) {
        values <- story$period_series[[label]][window]
        data.frame(fye = series$fye[window], value = 100 * values / values[1L], measure = label,
                   period = period_labels[i])
      }))
    }))
    stopifnot(all(is.finite(periods$value) & periods$value > 0))
    periods$period <- factor(periods$period, levels = period_labels)
    periods$measure <- factor(periods$measure, levels = period_names)
    covid_panel <- data.frame(period = factor(period_labels[2L], levels = period_labels))
    p9 <- ggplot(periods, aes(fye, value, colour = measure)) +
      geom_rect(data = covid_panel,
                aes(ymin = stage(100, after_scale = -Inf), ymax = stage(100, after_scale = Inf)),
                inherit.aes = FALSE, xmin = min(spec$covid_years) - 0.5, xmax = Inf, fill = "#E2DED2", alpha = 0.7) +
      geom_hline(yintercept = 100, linetype = "dotted", colour = "#A6A09A", linewidth = 0.4) +
      geom_line(linewidth = 0.85) + geom_point(size = 2) +
      scale_colour_manual(values = setNames(c(ink, rose), period_names), breaks = period_names) +
      facet_wrap(vars(period), nrow = 1L, scales = "free") +
      scale_x_continuous(breaks = period_years, expand = expansion(add = 0.22)) +
      scale_y_continuous(breaks = scales::breaks_pretty(n = 5)) +
      labs(title = "Going out against streaming take-up", x = "Year ending in March",
           y = "Index, start of period = 100",
           caption = "Source data from ONS Family Spending Table A1, Barb and Ofcom.") +
      chart_theme
    p10 <- plot_lines(
      list("One outing" = story$cost_per_outing, "One month of Netflix" = story$subscription_monthly), c(ink, rose),
      "A night out against a month of Netflix", "Cash £",
      "Source data from ONS Family Spending Table A1 and Ofcom.",
      y_labels = scales::label_currency(prefix = "£"), steps = "One month of Netflix"
    )
    p11 <- plot_lines(
      story$net_savings_paths, c(rose, green), "Extra nights in, less a year of Netflix",
      "Net saving per household per year",
      "Cost per outing from ONS Family Spending; Netflix Standard March list prices from Ofcom.",
      y_labels = scales::label_currency(prefix = "£"), from_zero = FALSE
    ) + geom_hline(yintercept = 0, colour = "#A6A09A", linewidth = 0.4)
    charts <- c(charts, list(p6, p7, p8, p9, p10, p11))
  }
  paths <- file.path(directory, paste0("figure_", seq_along(charts)))
  for (i in seq_along(charts)) {
    ggsave(paste0(paths[i], ".png"), charts[[i]], width = 8.6, height = 4.2, dpi = 200, bg = bg)
    ggsave(paste0(paths[i], ".svg"), charts[[i]], width = 8.6, height = 4.2,
           device = svglite::svglite, bg = bg)
  }
  paths
}
