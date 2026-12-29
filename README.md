# Biostatistics companion resources

Datasets, reference documentation and supporting R practicals for biostatistics
teaching and book examples.

## Start here

- [Datasets and download instructions](data/README.md)
- [Dataset catalogue](docs/dataset_catalog.csv)
- [Data references for the book](docs/book_data_reference.md)
- [STAT7311 practical scripts](practicals/stat7311/README.md)
- [STAT7242 advanced biostatistics practicals](practicals/stat7242/README.md)
- [Earlier workshop resources](archives/README.md)

The book manuscript, chapter sources and rendered book files are kept outside
this repository. This is a companion resource repository, not a book-publishing
site. Files already supplied as workshop notes are retained in `archives/`.

## Read a dataset in R

```r
url <- "https://raw.githubusercontent.com/profjamal/biostatistics/main/data/healthstatus.csv"
dat <- read.csv(url)
```

The repository contains 14 CSV datasets. Use the catalogue and relevant variable
dictionary to check sample size, columns, units and coding. Original provenance
that was not recorded in the earlier repository is identified as such.

For *Biostatistics with R*, `intervention.csv` is the main dataset. Six CSVs and
two R-package datasets are listed in the [book data guide](docs/book_data_reference.md).
`healthstatus.csv` is used in STAT7311 practicals. STAT7242 uses the shared
book companion datasets; see the [STAT7242 data and practical guide](practicals/stat7242/README.md).

## Layout and file names

| Location | Purpose |
|---|---|
| `data/` | Dataset copies for new links and examples |
| `docs/` | Dataset catalogue, dictionaries and reference guidance |
| `practicals/stat7311/` | Core biostatistics session scripts, matching TXT files and projects |
| `practicals/stat7242/` | Advanced biostatistics session scripts, matching TXT files and projects |
| `archives/` | Earlier workshop notes and versioned scripts |
| `tools/` | Resource consistency checks |

Use lower-case names with underscores, with `.R` and `.Rproj` extensions for R
files. Main teaching files use session prefixes, such as `s07_descriptive.R`.
Each R/TXT/project group uses the same base name. Output names use
`table_01_...` and `figure_01_...`.

Root-level CSVs are compatibility copies for existing raw download URLs in
books and scripts. They are identical to `data/` copies. Keep both versions
in sync when updating a dataset, then run:

```sh
Rscript tools/check_resources.R
```

Use a GitHub permalink to record the exact dataset version used in a publication.
See [CITATION.cff](CITATION.cff) for the companion repository citation; original
dataset producers should also be credited when their provenance is established.
