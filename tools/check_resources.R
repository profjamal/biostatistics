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
stopifnot(length(scripts) == 4L)

for (path in scripts) {
  parse(path)
  text <- sub("\\.R$", ".txt", path)
  stopifnot(file.exists(text))
  stopifnot(identical(readBin(path, "raw", n = file.info(path)$size),
                      readBin(text, "raw", n = file.info(text)$size)))
  stopifnot(!any(grepl("%>%", readLines(path, warn = FALSE), fixed = TRUE)))
}

cat("Checked", nrow(catalog), "datasets and", length(scripts),
    "matching R/TXT practical pairs.\n")
