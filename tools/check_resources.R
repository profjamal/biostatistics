# Run from the repository root: Rscript tools/check_resources.R

catalog <- read.csv("docs/dataset_catalog.csv", check.names = FALSE)

for (i in seq_len(nrow(catalog))) {
  path <- file.path("data", catalog$file[i])
  stopifnot(file.exists(path), file.exists(catalog$file[i]))
  stopifnot(unname(tools::md5sum(path)) == catalog$md5[i])
  stopifnot(unname(tools::md5sum(path)) ==
              unname(tools::md5sum(catalog$file[i])))
  dat <- read.csv(path, check.names = FALSE)
  stopifnot(nrow(dat) == catalog$rows[i], ncol(dat) == catalog$columns[i])
}

scripts <- list.files("practicals", pattern = "\\.R$", recursive = TRUE,
                      full.names = TRUE)
expected <- c(
  "practicals/stat7311/s01_introduction/s01_introduction.R",
  "practicals/stat7311/s07_descriptive/s07_descriptive.R",
  "practicals/stat7311/s08_11_bivariable/s08_11_bivariable.R",
  "practicals/stat7311/s13_ai_analysis/s13_ai_analysis.R",
  "practicals/stat7242/s04_linear/s04_linear.R",
  "practicals/stat7242/s06_logistic/s06_logistic.R",
  "practicals/stat7242/s08_repeated_measures/s08_repeated_measures.R",
  "practicals/stat7242/s10_survival/s10_survival.R",
  "practicals/stat7242/s12_time_series/s12_time_series.R"
)
stopifnot(setequal(scripts, expected))

for (path in scripts) {
  parse(path)
  text <- sub("\\.R$", ".txt", path)
  stopifnot(file.exists(text), file.exists(sub("\\.R$", ".Rproj", path)))
  stopifnot(identical(readBin(path, "raw", n = file.info(path)$size),
                      readBin(text, "raw", n = file.info(text)$size)))
  stopifnot(!any(grepl("%>%", readLines(path, warn = FALSE), fixed = TRUE)))
}

cat("Checked", nrow(catalog), "datasets and", length(scripts),
    "matching R/TXT practical pairs.\n")
