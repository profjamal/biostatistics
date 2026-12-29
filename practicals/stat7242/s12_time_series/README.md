# Session 12: Time series analysis

Preliminary teaching practical, tested in R; course review pending. COVID-19 time trend regression is optional.

- R script: [s12_time_series.R](s12_time_series.R)
- Matching text copy: [s12_time_series.txt](s12_time_series.txt)
- RStudio project: [s12_time_series.Rproj](s12_time_series.Rproj)
- Data: [co2.csv](../../../data/co2.csv), [covid_ts.csv](../../../data/covid_ts.csv), `outbreaks::ebola_sierraleone_2014`
- Packages: tidyverse, forecast, tseries, zoo, outbreaks, lubridate, lmtest, sandwich, broom

Open the RStudio project. The script uses local CSVs in its `data/` folder, if present, or downloads the repository copies over the internet. To work offline, copy the relevant CSVs from the repository's top-level `data/` folder into a `data/` folder in this session. R-package datasets are loaded directly from the installed packages. Outputs are generated locally.
