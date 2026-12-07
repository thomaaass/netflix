draw_night_in_figures <- function(series, spec, story, directory = "figures") {
  library(ggplot2)
  bg <- "#FAF5EC"
  ink <- "#1A1A1A"
  green <- "#1F4A3A"
  rose <- "#A3223F"
  blue <- "#2F5D8A"
  chart_theme <- theme_minimal(base_size = 11) +
    theme(
      plot.background = element_rect(fill = bg, colour = NA),
      panel.background = element_rect(fill = bg, colour = NA),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_line(colour = "#E2DED2", linewidth = 0.35),
      axis.text = element_text(colour = "#6E6E6E", size = 9.5),
      axis.title = element_text(colour = "#444444", size = 10),
      axis.title.x = element_text(margin = margin(t = 10)),
      axis.title.y = element_text(margin = margin(r = 10)),
      axis.text.x = element_text(margin = margin(t = 5)),
      axis.text.y = element_text(margin = margin(r = 5)),
      legend.key.spacing.y = unit(5, "pt"),
      legend.key.spacing.x = unit(14, "pt"),
      legend.text = element_text(size = 9.5),
      legend.key.size = unit(10, "pt"),
      legend.margin = margin(0, 0, 0, 0),
      legend.box.spacing = unit(14, "pt"),
      plot.title = element_blank(),
      plot.caption = element_text(colour = "#6E6E6E", hjust = 0, size = 8.5, margin = margin(t = 14)),
      plot.margin = margin(16, 18, 14, 14),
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
    figure <- figure + geom_line(data = paths[!paths$measure %in% steps, ], linewidth = 0.6) +
      geom_step(data = paths[paths$measure %in% steps, ], linewidth = 0.6) +
      geom_point(data = paths[!paths$measure %in% steps, ], size = 1.4)
    if (direct) {
      figure <- figure + geom_text(data = paths[paths$fye == max(spec$years), ], aes(label = measure),
                                   hjust = 0, nudge_x = 0.17, size = 3.25)
    }
    figure +
      scale_colour_manual(values = setNames(colours, names(values)), breaks = names(values),
                          guide = if (direct || length(values) == 1L) "none" else "legend") +
      scale_x_continuous(breaks = seq(min(spec$years), max(spec$years), by = 2L), expand = expansion(add = c(0.3, if (direct) 3.4 else 0.3))) +
      scale_y_continuous(labels = y_labels, limits = c(if (from_zero) 0 else NA, NA),
                         expand = expansion(mult = c(if (from_zero) 0 else 0.05, 0.08))) +
      labs(title = title, x = "Year ending in March", y = y, caption = source) +
      chart_theme
  }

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
    geom_line(linewidth = 0.6) + geom_point(size = 1.4) +
    scale_colour_manual(values = setNames(c(ink, rose), period_names), breaks = period_names) +
    facet_wrap(vars(period), nrow = 1L, scales = "free") +
    scale_x_continuous(breaks = period_years, expand = expansion(add = 0.22)) +
    scale_y_continuous(breaks = scales::breaks_pretty(n = 5)) +
    labs(title = "Going out against streaming take-up", x = "Year ending in March",
         y = "Index, start of period = 100",
         caption = "Source data from ONS Family Spending Table A1, Barb and Ofcom.") +
    chart_theme
  p10 <- plot_lines(
    list("One night out" = story$cost_per_outing, "One month of Netflix" = story$subscription_monthly), c(ink, rose),
    "A night out against a month of Netflix", "Cost (£)",
    "Source data from ONS Family Spending Table A1 and Ofcom.",
    y_labels = scales::label_currency(prefix = "£"), steps = "One month of Netflix"
  )
  p11 <- plot_lines(
    story$net_savings_paths, c(rose, green), "Extra nights in, less a year of Netflix",
    "Net saving per household per year",
    "Cost per outing from ONS Family Spending; Netflix Standard March list prices from Ofcom.",
    y_labels = scales::label_currency(prefix = "£"), from_zero = FALSE
  ) + geom_hline(yintercept = 0, colour = "#A6A09A", linewidth = 0.4)
  viewing <- story$viewing[!is.na(story$viewing$minutes), ]
  viewing$category <- factor(viewing$category, levels = rev(unique(story$viewing$category)))
  viewing_totals <- aggregate(minutes ~ year, viewing, sum)
  p12 <- ggplot(viewing, aes(year, minutes, fill = category)) +
    geom_col(width = 0.6, colour = bg, linewidth = 0.3) +
    geom_text(data = viewing_totals, aes(year, minutes, label = round(minutes)), inherit.aes = FALSE,
              vjust = -0.6, size = 3.25, colour = ink) +
    scale_fill_manual(values = setNames(c(blue, "#7A8FA6", rose, "#C08A3E", "#C9BFA8"),
                                        unique(story$viewing$category)),
                      breaks = unique(story$viewing$category)) +
    guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
    scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.1))) +
    labs(x = NULL, y = "Minutes per person per day",
         caption = "Source data from Ofcom (CMR 2016, Media Nations 2018 and 2026), using Barb.") +
    chart_theme
  charts <- list(cost = p10, savings = p11, periods = p9, viewing = p12)
  dir.create(directory, showWarnings = FALSE, recursive = TRUE)
  paths <- setNames(file.path(directory, names(charts)), names(charts))
  for (name in names(charts)) {
    ggsave(paste0(paths[[name]], ".png"), charts[[name]], width = 6.4, height = 4.4, dpi = 220, bg = bg)
  }
  paths
}
