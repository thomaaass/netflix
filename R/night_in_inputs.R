read_sheet <- function(path, sheet) {
  as.matrix(readxl::read_excel(
    path, sheet = sheet, col_names = FALSE, col_types = "text", .name_repair = "minimal"
  ))
}

find_cell <- function(sheet, label, source) {
  cell <- which(sheet == label, arr.ind = TRUE)
  if (nrow(cell) != 1L) {
    stop(source, " requires one cell labelled ", label, ". Found ", nrow(cell), ".", call. = FALSE)
  }
  unname(cell[1, ])
}

published_number <- function(value) {
  value <- gsub(",", "", trimws(value), fixed = TRUE)
  value <- sub("^\\[", "", value)
  value <- sub("\\]$", "", value)
  value <- sub("~$", "", value)
  suppressWarnings(as.numeric(value))
}

read_family_spending <- function(spec, lines, raw = "data/raw") {
  keys <- c(lines$code, spec$streaming_line, "Total expenditure", catering_report_spec$survey_line)
  do.call(rbind, lapply(seq_along(spec$years), function(i) {
    year <- spec$years[i]
    path <- file.path(raw, spec$spending_files[i])
    sheet_name <- intersect(readxl::excel_sheets(path), c("A1", "Table A1"))
    source <- paste("Family Spending Table A1, FYE", year)
    if (length(sheet_name) != 1L) {
      stop(source, " could not be located.", call. = FALSE)
    }
    sheet <- read_sheet(path, sheet_name)
    if (!any(sheet == paste("UK, financial year ending", year), na.rm = TRUE)) {
      stop(source, " has an unexpected period header.", call. = FALSE)
    }

    spending_column <- which(sheet == "Average weekly", arr.ind = TRUE)[1, 2]
    count_column <- which(sheet == "Recording", arr.ind = TRUE)[1, 2]
    error_column <- which(sheet == "Percentage", arr.ind = TRUE)[1, 2]
    stopifnot(identical(unname(c(count_column, error_column)), spending_column + c(2L, 3L)))
    sample_cell <- find_cell(sheet, diary_report_spec$sample_label, source)
    sample_size <- published_number(sheet[sample_cell[1L], count_column])
    stopifnot(is.finite(sample_size), sample_size > 0)

    do.call(rbind, lapply(keys, function(key) {
      cell <- if (key == catering_report_spec$survey_line) {
        # The class code also occurs as a number in the expenditure columns.
        label_cell <- find_cell(sheet, catering_report_spec$survey_label, source)
        c(label_cell[1L], label_cell[2L] - 1L)
      } else {
        find_cell(sheet, key, source)
      }
      stopifnot(sheet[cell[1L], cell[2L]] == key)
      row <- cell[1]
      label <- if (key == "Total expenditure") key else sheet[row, cell[2] + 1L]
      value <- sheet[row, spending_column]
      spending <- published_number(value)
      if (!is.finite(spending)) {
        stop(source, " has no published weekly spending for ", key, " (", value, ").", call. = FALSE)
      }
      recording <- published_number(sheet[row, count_column])
      if (key == "Total expenditure" && !isTRUE(recording == sample_size)) {
        stop(source, " total recording count differs from the printed sample size.", call. = FALSE)
      }
      data.frame(
        fye = year, code = key, label = label, spend_week = spending,
        recording_households = recording,
        se_pct = published_number(sheet[row, error_column]),
        published_spend = value
      )
    }))
  }))
}

read_ons_catering <- function(spec, catering = catering_report_spec, raw = "data/raw") {
  text <- readLines(file.path(raw, catering$file), encoding = "UTF-8", warn = FALSE)
  titles <- scan(text = text[1L], what = character(), sep = ",", quiet = TRUE)
  ids <- scan(text = text[2L], what = character(), sep = ",", quiet = TRUE)
  columns <- match(c(catering$cash_series, catering$volume_series), ids)
  stopifnot(
    ids[1L] == "CDID", !anyNA(columns),
    identical(titles[columns], c("11.1 Catering services CP NSA £m", "11.1 Catering services CVM NAYear NSA £m"))
  )
  classes <- rep("NULL", length(ids))
  classes[c(1L, columns)] <- "character"
  data <- read.csv(
    text = text[grepl('^"[0-9]{4} Q[1-4]",', text)], header = FALSE,
    col.names = c("period", ids[-1L]), colClasses = classes, check.names = FALSE
  )
  stopifnot(!anyDuplicated(data$period))
  values <- cbind(
    cash = published_number(data[[catering$cash_series]]),
    volume = published_number(data[[catering$volume_series]])
  )
  totals <- vapply(spec$years, function(year) {
    quarters <- c(paste(year - 1L, paste0("Q", 2:4)), paste(year, "Q1"))
    amounts <- values[match(quarters, data$period), , drop = FALSE]
    stopifnot(all(is.finite(amounts) & amounts > 0))
    colSums(amounts) * catering$gbp_per_unit
  }, c(cash = 0, volume = 0))
  data.frame(fye = spec$years, cash_gbp = totals["cash", ], volume_gbp = totals["volume", ])
}

read_cinema_admissions <- function(spec, cinema = cinema_report_spec, raw = "data/raw") {
  early_page <- pdftools::pdf_text(file.path(raw, cinema$early_file))[[cinema$early_page]]
  early_lines <- strsplit(early_page, "\n", fixed = TRUE)[[1L]]
  early_header <- strsplit(grep("^Month +[0-9]{4}", early_lines, value = TRUE), " +")
  stopifnot(length(early_header) == 1L)
  month_pattern <- paste0("^(", paste(month.name, collapse = "|"), ") +[0-9]")
  early_rows <- grep(month_pattern, early_lines, value = TRUE)
  early <- do.call(rbind, strsplit(trimws(early_rows), " +"))

  html <- paste(readLines(file.path(raw, cinema$monthly_file), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  tables <- regmatches(html, gregexpr("(?s)<table\\b[^>]*>.*?</table>", html, perl = TRUE))[[1L]]
  table <- grep(">January</td>", tables, fixed = TRUE, value = TRUE)
  stopifnot(length(table) == 1L)
  rows <- regmatches(table, gregexpr("(?s)<tr\\b[^>]*>.*?</tr>", table, perl = TRUE))[[1L]]
  cells <- regmatches(rows, gregexpr("(?s)<t[dh]\\b[^>]*>.*?</t[dh]>", rows, perl = TRUE))
  recent <- do.call(rbind, lapply(cells, function(row) trimws(gsub("<[^>]*>", "", row))))
  stopifnot(recent[1L, 1L] == "Month", identical(early[, 1L], month.name))
  recent_months <- recent[recent[, 1L] %in% month.name, , drop = FALSE]
  stopifnot(identical(recent_months[, 1L], month.name))

  headers <- c(early_header[[1L]][2:3], recent[1L, -1L])
  stopifnot(all(grepl("^[0-9]{4}$", headers)), !anyDuplicated(headers))
  counts <- cbind(early[, 2:3], recent_months[, -1L, drop = FALSE])
  counts <- matrix(published_number(counts), nrow = length(month.name), dimnames = list(month.name, headers))
  stopifnot(all(is.finite(counts) & counts >= 0))
  admissions <- vapply(spec$years, function(year) {
    sum(counts[4:12, as.character(year - 1L)], counts[1:3, as.character(year)])
  }, numeric(1L))
  data.frame(fye = spec$years, cinema_admissions_t = admissions)
}

read_annual_cpi <- function(spec, lines, raw = "data/raw") {
  text <- readLines(file.path(raw, "mm23.csv"), encoding = "UTF-8", warn = FALSE)
  ids <- scan(text = text[2L], what = character(), sep = ",", quiet = TRUE)
  requested <- unique(c(spec$all_items, lines$cpi))
  stopifnot(ids[1L] == "CDID", all(requested %in% ids))

  monthly_csv <- text[grepl('^"[0-9]{4} [A-Z]{3}",', text)]
  classes <- rep("NULL", length(ids))
  classes[c(1L, match(requested, ids))] <- "character"
  monthly <- read.csv(
    text = monthly_csv, header = FALSE, col.names = c("month", ids[-1L]),
    colClasses = classes, check.names = FALSE, na.strings = c("", "..")
  )
  monthly[requested] <- lapply(monthly[requested], published_number)
  dates <- data.frame(
    year = as.integer(substr(monthly$month, 1L, 4L)),
    month = match(substr(monthly$month, 6L, 8L), toupper(month.abb))
  )
  stopifnot(!anyNA(dates))
  fye <- dates$year + (dates$month >= 4L)

  annual <- lapply(spec$years, function(year) {
    rows <- fye == year
    stopifnot(identical(sort(dates$month[rows]), 1:12), !anyNA(monthly[rows, requested]))
    colMeans(monthly[rows, requested])
  })
  data.frame(fye = spec$years, do.call(rbind, annual), check.names = FALSE)
}

read_uk_households <- function(spec, raw = "data/raw") {
  household_sheet <- read_sheet(file.path(raw, "families_and_households_2025.xlsx"), "5")
  population_sheet <- read_sheet(file.path(raw, "a05_sa_nov2026.xls"), "People")
  household_row <- find_cell(household_sheet, "All households", "Families and households Table 5")[1]
  lfs_columns <- vapply(adult_population_codes, function(id) {
    find_cell(population_sheet, id, "LFS Table A05 SA")[2]
  }, integer(1L))

  do.call(rbind, lapply(spec$years, function(year) {
    household_col <- find_cell(
      household_sheet, paste(year, "Estimate"), "Families and households Table 5"
    )[2]
    population_row <- find_cell(
      population_sheet, paste(household_reference_quarter, year), "LFS Table A05 SA"
    )[1]
    households <- published_number(household_sheet[household_row, household_col]) * 1000
    # A05 formats the cells in thousands in Excel. The underlying values are persons.
    population <- published_number(population_sheet[population_row, lfs_columns])
    adults <- sum(population[1:2]) - sum(population[3:4])
    stopifnot(is.finite(households), households > 0, is.finite(adults), adults > households)
    data.frame(fye = year, households = households, adults_18_plus = adults, adults_t = adults / households)
  }))
}

read_household_size <- function(year, raw = "data/raw") {
  sheet <- read_sheet(file.path(raw, "families_and_households_2025.xlsx"), "5")
  row <- find_cell(sheet, "Average household size (number of people)", "Families and households Table 5")[1]
  column <- find_cell(sheet, paste(year, "Estimate"), "Families and households Table 5")[2]
  size <- published_number(sheet[row, column])
  stopifnot(is.finite(size), size > 1)
  size
}

read_income_elasticities <- function(spec, raw = "data/raw") {
  pages <- pdftools::pdf_text(file.path(raw, spec$income_source))
  page <- pages[grepl("Table 8 Total expenditure elasticities", pages, fixed = TRUE)]
  stopifnot(length(page) == 1L, grepl("Recreation +Restaurants", page))
  rows <- strsplit(page, "\n", fixed = TRUE)[[1L]]
  table_row <- which(trimws(rows) == "Expenditure")
  stopifnot(length(table_row) == 1L, trimws(rows[table_row + 2L]) == "elasticity")
  estimates <- published_number(strsplit(trimws(rows[table_row + 1L]), "[[:space:]]+")[[1]])
  stopifnot(length(estimates) == 12L, all(is.finite(estimates)))
  c(restaurants = estimates[9L], recreation = estimates[8L])
}

read_disposable_income <- function(spec, income = disposable_income_spec, raw = "data/raw") {
  data <- read.csv(file.path(raw, income$file), header = FALSE, colClasses = "character",
                   col.names = c("period", "value"))
  stopifnot(
    identical(data$value[data$period == "CDID"], income$series),
    grepl("Households (S.14)", data$value[data$period == "Title"], fixed = TRUE),
    grepl("Current price: £m: NSA", data$value[data$period == "Title"], fixed = TRUE),
    !anyDuplicated(data$period)
  )
  annual_gbp <- vapply(spec$years, function(year) {
    quarters <- c(paste(year - 1L, paste0("Q", 2:4)), paste(year, "Q1"))
    amounts <- published_number(data$value[match(quarters, data$period)])
    stopifnot(all(is.finite(amounts) & amounts > 0))
    sum(amounts) * income$gbp_per_unit
  }, numeric(1L))
  data.frame(fye = spec$years, disposable_income_nominal_uk_t = annual_gbp)
}

read_barb_release <- function(release, quarters, raw) {
  file <- paste0(release, ".html")
  html <- paste(readLines(file.path(raw, file), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  paragraphs <- regmatches(html, gregexpr("(?s)<(?:p|li)\\b[^>]*>.*?</(?:p|li)>", html, perl = TRUE))[[1L]]
  paragraphs <- trimws(gsub("[[:space:]]+|&nbsp;", " ", gsub("<[^>]*>", "", paragraphs)))
  overall <- grep("\\([0-9.]+%( of households)?\\).*access to (a subscription|an SVOD)|million (UK )?homes \\([0-9.]+% of households\\)",
                  paragraphs, value = TRUE)
  netflix <- grep("^Netflix:|^[0-9.]+(m| million) homes (\\([0-9.]+%\\) )?had access to Netflix",
                  paragraphs, value = TRUE)
  stopifnot(length(overall) >= 1L, length(netflix) == 1L)

  published_homes <- function(paragraph) {
    pattern <- "([0-9.]+)(?: million|m)\\b(?: (?:UK )?homes)?(?: \\(([0-9.]+)%)?"
    matches <- regmatches(paragraph, gregexec(pattern, paragraph, perl = TRUE))[[1L]]
    stopifnot(ncol(matches) >= length(quarters))
    data.frame(
      homes = published_number(matches[2L, seq_along(quarters)]) * 1e6,
      share = published_number(matches[3L, seq_along(quarters)]) / 100
    )
  }

  # The Q4 2021 paragraph also mentions a round-number milestone before the figures.
  overall <- sub("^.*first time to reach ", "", overall[1L])
  any_service <- published_homes(overall)
  netflix <- published_homes(netflix)
  same_quarter_base <- any_service$homes / any_service$share
  # Q3 2022 appears as a count in the Q4 release, without its own percentage.
  nearby_base <- is.na(same_quarter_base)
  stopifnot(all(quarters[nearby_base] == "2022 Q3"))
  household_base <- replace(same_quarter_base, nearby_base, same_quarter_base[1L])
  any_share <- ifelse(is.na(any_service$share), any_service$homes / household_base, any_service$share)
  netflix_share <- ifelse(is.na(netflix$share), netflix$homes / household_base, netflix$share)

  data.frame(
    quarter = quarters, any_share = any_share, netflix_share = netflix_share,
    netflix_homes = netflix$homes, source = file,
    method = ifelse(nearby_base, "Counts divided by implied Q4 2022 Barb household total",
                    ifelse(is.na(netflix$share), "Netflix count divided by implied Barb household total",
                           "Published percentages"))
  )
}

read_barb_takeup <- function(spec, takeup = barb_takeup_spec, raw = "data/raw") {
  guide_text <- pdftools::pdf_text(file.path(raw, takeup$guide))[[8L]]
  guide_lines <- grep("^Q[1-4] [0-9]{4} ", strsplit(guide_text, "\n", fixed = TRUE)[[1L]], value = TRUE)
  guide_table <- do.call(rbind, strsplit(trimws(guide_lines), "[[:space:]]+"))
  dates <- paste(guide_table[, 2L], guide_table[, 1L])
  count_rows <- seq_len(nrow(guide_table) / 2L)
  share_rows <- length(count_rows) + count_rows
  stopifnot(identical(dates[count_rows], dates[share_rows]), anyDuplicated(dates[count_rows]) == 3L)
  dates[count_rows[duplicated(dates[count_rows])]] <- "2014 Q3"
  early <- data.frame(
    quarter = dates[count_rows],
    any_share = published_number(guide_table[share_rows, 3L]) / 100,
    netflix_share = published_number(guide_table[share_rows, 4L]) / 100,
    netflix_homes = published_number(guide_table[count_rows, 4L]) * 1000,
    source = paste(takeup$guide, "p. 8"), method = "Published percentages"
  )

  counts <- read_sheet(file.path(raw, takeup$counts), "F3")
  stopifnot(identical(unname(counts[2L, 2:3]), c("Any SVoD", "Netflix")))
  chart <- takeup$chart_labels
  chart_data <- lapply(unique(chart$report), function(year) {
    file <- sprintf("ofcom_media_nations_%d.pdf", year)
    page <- c(`2022` = 17L, `2026` = 34L)[[as.character(year)]]
    figure <- c(`2022` = 10L, `2026` = 28L)[[as.character(year)]]
    labels <- pdftools::pdf_data(file.path(raw, file))[[page]]
    labels <- labels[grepl("^[0-9]{2}%$", labels$text), ]
    rows <- chart[chart$report == year, ]
    shares <- vapply(rows$x, function(x) {
      at_x <- labels[abs(labels$x - x) <= 3L, ]
      top <- head(at_x$text[order(at_x$y)], 2L)
      stopifnot(length(top) == 2L)
      published_number(sub("%$", "", top)) / 100
    }, numeric(2L))
    data.frame(
      quarter = rows$quarter, any_share = shares[1L, ], netflix_share = shares[2L, ],
      netflix_homes = published_number(counts[match(rows$quarter, counts[, 1L]), 3L]) * 1e6,
      source = paste(file, "Figure", figure), method = "Printed chart labels (whole percentages)"
    )
  })

  # Counts for the two mid-2019 quarters come from the BFI table of Barb data.
  # Use the matching network report's All HH base in Q2 and Ofcom's Q3 share.
  network <- pdftools::pdf_text(file.path(raw, takeup$network))[[4L]]
  total_line <- grep("^Total HH +[0-9]", strsplit(network, "\n", fixed = TRUE)[[1L]], value = TRUE)
  stopifnot(length(total_line) == 1L)
  total_q2 <- published_number(sub("^Total HH +([0-9]+).*$", "\\1", total_line)) * 1000
  ofcom <- pdftools::pdf_text(file.path(raw, "ofcom_media_nations_2021.pdf"))[[15L]]
  match_q3 <- regmatches(ofcom, regexec("by Q3 2020, up from ([0-9.]+)% a year", ofcom))[[1L]]
  stopifnot(length(match_q3) == 2L)
  mid_2019 <- counts[match(c("2019 Q2", "2019 Q3"), counts[, 1L]), 1:3]
  any_homes <- published_number(mid_2019[, 2L]) * 1e6
  netflix_homes <- published_number(mid_2019[, 3L]) * 1e6
  total_homes <- c(total_q2, any_homes[2L] / (published_number(match_q3[2L]) / 100))
  mid_2019 <- data.frame(
    quarter = mid_2019[, 1L], any_share = any_homes / total_homes,
    netflix_share = netflix_homes / total_homes, netflix_homes = netflix_homes,
    source = paste(takeup$counts, "F3 +", c(takeup$network, "ofcom_media_nations_2021.pdf p. 15")),
    method = c("Counts divided by published Barb household total", "Netflix count divided by implied Barb household total")
  )

  releases <- lapply(names(takeup$releases), function(file) read_barb_release(file, takeup$releases[[file]], raw))
  data <- do.call(rbind, c(list(early, mid_2019), chart_data, releases))
  expected <- paste(rep((spec$years[1L] - 1L):tail(spec$years, 1L), each = 4L), rep(paste0("Q", 1:4)))
  expected <- head(expected, -3L)
  stopifnot(
    !anyDuplicated(data$quarter), setequal(data$quarter, setdiff(expected, takeup$no_fieldwork)),
    all(is.finite(data$netflix_homes) & data$netflix_homes > 0),
    all(data$netflix_share > 0 & data$netflix_share <= data$any_share & data$any_share < 1)
  )
  data <- data[match(expected, data$quarter), ]
  data$quarter <- expected
  data$fye <- as.integer(substr(expected, 1L, 4L)) + (substr(expected, 7L, 7L) != "1")
  data$source[is.na(data$method)] <- "ofcom_media_nations_2026.pdf Figure 28"
  data$method[is.na(data$method)] <- "No published quarter due to suspended fieldwork"
  rownames(data) <- NULL
  data
}
