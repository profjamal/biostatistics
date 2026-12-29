# Datasets

CSV datasets supporting biostatistics examples, the book and practical teaching.

| File | Rows | Variables |
|---|---:|---:|
| [co2.csv](co2.csv) | 468 | 4 |
| [covid_deaths_malaysia.csv](covid_deaths_malaysia.csv) | 37,351 | 11 |
| [covid_ts.csv](covid_ts.csv) | 1,684 | 14 |
| [hba1c.csv](hba1c.csv) | 205 | 11 |
| [health.csv](health.csv) | 200 | 7 |
| [healthstatus.csv](healthstatus.csv) | 153 | 15 |
| [intervention.csv](intervention.csv) | 120 | 16 |
| [multivariate.csv](multivariate.csv) | 127 | 6 |
| [mydata.csv](mydata.csv) | 120 | 22 |
| [mydata2.csv](mydata2.csv) | 270 | 6 |
| [mydata3.csv](mydata3.csv) | 120 | 23 |
| [pbc.csv](pbc.csv) | 418 | 20 |
| [sequential_trial.csv](sequential_trial.csv) | 1,000 | 4 |
| [training.csv](training.csv) | 120 | 15 |

The [dataset catalogue](../docs/dataset_catalog.csv) records the raw column names,
blank/NA cell counts and checksums for this snapshot. Counts treat an empty field
or the literal `NA` as missing. These counts describe the files, not an analysis sample.

## Import into R

```r
url <- "https://raw.githubusercontent.com/profjamal/biostatistics/main/data/healthstatus.csv"
dat <- read.csv(url)
```

For the independent and paired comparison practical, use `intervention.csv`.
`healthstatus.csv` has 153 rows; `intervention.csv` has 120. They are separate datasets.

## STAT7242 practical datasets

See the [STAT7242 practical guide](../practicals/stat7242/README.md) for session-specific files. Linear regression, binary logistic regression and repeated measures ANOVA use `intervention.csv`; multinomial and ordinal logistic regression use `mydata3.csv`. Time series uses `co2.csv` and `covid_ts.csv`, plus the Ebola dataset from `outbreaks`. Survival analysis uses `survival::lung`.

## Definitions and provenance

- [Healthstatus dictionary](../docs/healthstatus_dictionary.csv)
- [Intervention dictionary](../docs/intervention_dictionary.csv)
- [Using data with the book](../docs/book_data_reference.md)

The original repository did not document the primary provenance or reuse terms
for every dataset. The catalogue records this explicitly. A repository download
URL identifies the stored file; it does not establish the original data source.
Variable units and group meanings that have not been established are labelled
as unrecorded in the dictionaries. In particular, follow-up timings and treatment
group descriptions should come from the original study or teaching documentation.

The CSVs at the repository root are identical compatibility copies, retained for
existing book and practical URLs. New links should use `data/`. Verify both copies
with `Rscript tools/check_resources.R` after any dataset update.
