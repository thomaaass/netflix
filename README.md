# Night-in

The report uses UK meals out, drinks out and cinema visits to index going out from March 2015 to March 2025. It estimates the role of prices, uses an assumed streaming displacement rate to model outings at 2015 streaming reach, and compares changes in real spending with changes in activity. [Report](night_in.html) · [Data inventory](docs/data_inventory.html)

From the repository root, run `Rscript R/build_night_in.R` to rebuild the report from `night_in.Rmd` and the archived data. The build uses R, Pandoc, and the R packages `rmarkdown`, `knitr`, `readxl`, `pdftools`, `ggplot2`, `scales` and `svglite`. It uses RStudio’s bundled Pandoc when Pandoc is unavailable on the path. It writes nine numbered figures as PNG and SVG in `figures/` and the annual CSV. [Annual series](data/derived/series.csv)

The [source register](data/sources.csv) lists the saved files in `data/raw/`. To retrieve missing originals separately, run `Rscript R/pull_raw.R`, or give it an output folder as its only argument.
