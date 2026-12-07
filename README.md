# Netflix and household spending

An essay on whether streaming stops UK households going out, using ONS Family Spending diaries (years to March 2015–2025), Barb streaming take-up, Netflix prices and Ofcom viewing data. [Read it](https://thomaaass.github.io/netflix/).

From the repository root, run `Rscript R/build_night_in.R` to rebuild `night_in.html` from `night_in.Rmd` and the archived data. The build uses R, Pandoc, and the R packages `rmarkdown`, `knitr`, `readxl`, `pdftools`, `ggplot2`, and `scales`. It uses RStudio’s bundled Pandoc when Pandoc is unavailable on the path. It writes the figures as PNG in `figures/`.

The [source register](data/sources.csv) lists the saved files in `data/raw/`. To retrieve missing originals, run `Rscript R/pull_raw.R`, or give it an output folder as its only argument.
