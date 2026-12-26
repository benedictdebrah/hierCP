# Regenerate README.md from README.Rmd, with hierCP installed. From the repository root:
#   Rscript data-raw/build_readme.R
knitr::knit("README.Rmd", "README.md", quiet = TRUE)
x <- readLines("README.md")
x <- x[-seq_len(which(x == "---")[2])]          # YAML header
x <- sub("^``` r$", "```r", x)
x <- x[!(x == "" & c("", head(x, -1)) == "")]   # repeated blank lines
writeLines(x, "README.md")
