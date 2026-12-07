# Night-in

The report counts UK household outings (meals, drinks, cinema, theatre, spectator sport and clubs) from ONS Family Spending diaries for the years to March 2015–2025. It estimates the cost of a night out, the role of prices, outings at 2015 streaming reach, and what extra nights in would save after a Netflix subscription. [Report](night_in.html)

From the repository root, run `Rscript R/build_night_in.R` to rebuild the report from `night_in.Rmd` and the archived data. The build uses R, Pandoc, and the R packages `rmarkdown`, `knitr`, `readxl`, `pdftools`, `ggplot2`, `scales` and `svglite`. It uses RStudio’s bundled Pandoc when Pandoc is unavailable on the path. It writes the figures as PNG and SVG in `figures/` and the [annual series](data/derived/series.csv).

The [source register](data/sources.csv) lists the saved files in `data/raw/`. To retrieve missing originals, run `Rscript R/pull_raw.R`, or give it an output folder as its only argument.
