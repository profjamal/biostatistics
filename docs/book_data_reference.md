# Data references for the book

This repository supplies datasets, data definitions and supporting practical code.
The book manuscript, chapter source files and rendered book belong outside it.

## Refer readers to a dataset

Use the dataset's name, repository URL and the version used in the analysis.
For a stable reference, open the dataset on GitHub and use **Copy permalink**.
This pins the link to a commit rather than a changing `main` branch. Record the
access date and cite the original data producer when that provenance is known.
The repository citation identifies these companion resources; it does not replace
a primary-source citation for an externally produced dataset.

## Reuse a CSV in an R example

```r
url <- "https://raw.githubusercontent.com/profjamal/biostatistics/main/data/intervention.csv"
dat <- read.csv(url)
```

## Verified book datasets

Checked against the private book's List of Data, shared setup and specialised
chapters in Book v8 (Quarto). No manuscript or chapter text is published here.

| Dataset | Use in the book | Source available to readers |
|---|---|---|
| `intervention.csv` | Main cardiometabolic dataset: preparation, descriptive and bivariable analysis, linear and logistic regression, paired analysis, repeated measures, moderation, mediation and mixed models | [CSV](../data/intervention.csv) |
| `mydata3.csv` | Multinomial and ordinal logistic regression | [CSV](../data/mydata3.csv) |
| `health.csv` | Missing-data analysis and imputation | [CSV](../data/health.csv) |
| `sequential_trial.csv` | Group sequential trial and interim monitoring | [CSV](../data/sequential_trial.csv) |
| `co2.csv` | Time series, decomposition, ARIMA and forecasting | [CSV](../data/co2.csv) |
| `covid_ts.csv` | COVID-19 time trend regression | [CSV](../data/covid_ts.csv) |
| `lung` | Kaplan-Meier, log-rank and Cox regression | `survival::lung` |
| `ebola_sierraleone_2014` | Interrupted time series | `outbreaks::ebola_sierraleone_2014` |

`healthstatus.csv` supports STAT7311 practicals and is not listed as a book
dataset. The six book CSVs retain their original root-level raw URLs. The two
package datasets should be loaded from their packages, not copied here.
Other repository datasets are retained as additional teaching resources.

The book setup codes Intervention as 0 = Diet Only and 1 = Diet + Exercise.
The catalogue lists every CSV and its original columns. Primary study provenance
and reuse terms remain unrecorded where the sources do not establish them.

## Teaching definitions used in current practicals

- BMI = weight in kg / height in metres squared.
- BMI status: Normal <25, Overweight 25 to <30, Obesity >=30 kg/m².
  The simplified Normal category includes BMI <18.5.
- High BP: SBP >=140 OR DBP >=90 mmHg. Normal: both below these cut-offs.
  This is a screening classification, not a clinical diagnosis.
- Keep original measurements for checking; use the chosen representation
  consistently in the final analysis tables.

The two main dictionaries preserve raw variable names. Case and numerical category
codes can differ between files; check the relevant dataset before reusing code.

## Updating resources

Edit the intended CSV in `data/`, update its root compatibility copy, and refresh
the corresponding catalogue entry. Run `Rscript tools/check_resources.R`.
Commit the data, metadata and any affected code together. Retain historical
workshop material in `archives/`; use current course scripts for practical revision.
