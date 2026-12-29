# STAT7242 Advanced Biostatistics practicals

MPH, Semester 2. Practical resources aligned with the five four-hour practical sessions in the course outline.

| Session | Practical | Data |
|---|---|---|
| 04 | [Linear regression and correlation](s04_linear/) | [intervention.csv](../../data/intervention.csv) |
| 06 | [Logistic regression](s06_logistic/) | [intervention.csv](../../data/intervention.csv), [mydata3.csv](../../data/mydata3.csv) |
| 08 | [Repeated measures ANOVA](s08_repeated_measures/) | [intervention.csv](../../data/intervention.csv) |
| 10 | [Survival analysis](s10_survival/) | `survival::lung` |
| 12 | [Time series analysis](s12_time_series/) | [co2.csv](../../data/co2.csv), [covid_ts.csv](../../data/covid_ts.csv), `outbreaks::ebola_sierraleone_2014` |

Each session has an R script, an identical TXT copy, and an RStudio project. Download the repository ZIP or clone it, open the desired session project and install the packages listed in the script. CSV files are read from the session's own `data/` folder, then from the repository's shared `data/` directory, then from GitHub. A complete repository ZIP or clone works offline once packages are installed. Package datasets are supplied by their R packages and are not duplicated in the repository.

These scripts guide data preparation, method selection, model fitting, diagnostics, interpretation and reporting. Outputs remain local. STAT7242 uses the same existing book companion datasets; no manuscript, chapter sources, rendered book or slide decks are included.

These are JAR teaching versions. S04 and S08 are independent backup materials, not MAZA's course materials. S04 and S06 are current reviewed working scripts; S08, S10 and S12 are preliminary versions tested in R and subject to further course review. The repository does not automatically synchronise edits made in Dropbox.

All five scripts completed end-to-end in fresh R 4.6.2 sessions on 29 December 2026, using the exact repository datasets and installed package datasets. Optional analyses also executed; successful execution does not establish model validity. The time-series script preserves the monthly holdout calendar and omits incomplete Ebola weeks. Optional analyses, such as multinomial regression, require appropriate diagnostic scrutiny. The repository check verifies the dataset copies, script syntax and R/TXT consistency; it is not a full execution test.
