# Render the report from the saved public files.
if (!rmarkdown::pandoc_available()) {
  arch <- if (grepl("arm64|aarch64", R.version$arch)) "aarch64" else "x86_64"
  Sys.setenv(RSTUDIO_PANDOC = file.path(
    "/Applications/RStudio.app/Contents/Resources/app/quarto/bin/tools", arch
  ))
}

script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
project <- dirname(dirname(normalizePath(script, mustWork = TRUE)))
rmarkdown::render(
  file.path(project, "night_in.Rmd"),
  output_dir = project, knit_root_dir = project, envir = new.env()
)
