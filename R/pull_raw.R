args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 1L) {
  stop("Usage: Rscript R/pull_raw.R [destination]", call. = FALSE)
}

destination <- if (length(args) == 1L) args[[1L]] else "data/raw"
sources <- read.csv("data/sources.csv", colClasses = "character")
dir.create(destination, recursive = TRUE, showWarnings = FALSE)

curl <- Sys.which("curl")
if (!nzchar(curl)) {
  stop("curl is required to download the source files.", call. = FALSE)
}

pull_file <- function(file, url, snapshot_md5) {
  target <- file.path(destination, file)
  if (file.exists(target)) {
    return(TRUE)
  }

  temporary <- tempfile(tmpdir = destination)
  on.exit(unlink(temporary))
  message("Downloading ", file)
  status <- system2(curl, c(
    "--fail", "--silent", "--show-error", "--location",
    "--retry", "4", "--retry-delay", "6", "--retry-max-time", "55", "--max-time", "60",
    "--user-agent", shQuote("Mozilla/5.0"),
    "--output", shQuote(temporary), shQuote(url)
  ))
  if (grepl("^https://(www|cy)\\.ons\\.gov\\.uk/", url)) {
    Sys.sleep(2)
  }
  if (status != 0L || !file.exists(temporary) || file.size(temporary) == 0L) {
    return(FALSE)
  }

  if (unname(tools::md5sum(temporary)) != snapshot_md5) {
    message("Source bytes differ from the snapshot for ", file)
  }
  file.rename(temporary, target)
}

ok <- mapply(pull_file, sources$file, sources$url, sources$md5, USE.NAMES = FALSE)
if (any(!ok)) {
  stop("Failed to download ", paste(sources$file[!ok], collapse = ", "), call. = FALSE)
}
