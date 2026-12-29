# STAT7242 Session 12: Time series analysis (CLO2 and CLO3)
# Biostatistics with R: Time Series Analysis
# Install once: tidyverse, forecast, tseries, zoo, outbreaks, lubridate, lmtest, sandwich, broom.

# 1. Set up ----

library(tidyverse)
library(forecast)
library(tseries)
library(zoo)
library(outbreaks)
library(lubridate)
library(lmtest)
library(sandwich)
library(broom)

theme_set(theme_classic(base_size = 12))
dir.create("output", showWarnings = FALSE)
dir.create("output/tables", showWarnings = FALSE)
dir.create("output/figures", showWarnings = FALSE)

# PART A. Time series forecasting: monthly CO2 concentration ----

# 2. Import and inspect data ----

url <- "https://raw.githubusercontent.com/profjamal/biostatistics/main/data/co2.csv"
co2_raw <- read.csv(if (file.exists("data/co2.csv")) "data/co2.csv"
  else if (file.exists("../../../data/co2.csv")) "../../../data/co2.csv"
  else url)
co2_data <- co2_raw |>
  mutate(date = as.Date(date)) |>
  arrange(date)
glimpse(co2_data)
summary(co2_data)

# Check that the monthly sequence is complete.
stopifnot(all(co2_data$date == seq(min(co2_data$date), max(co2_data$date), by = "month")))

# 3. Visualise trend and seasonality ----

co2_data <- co2_data |>
  mutate(co2_ma12 = rollmean(co2_level, k = 12, fill = NA, align = "right"))

p1 <- ggplot(co2_data, aes(date)) +
  geom_line(aes(y = co2_level)) +
  geom_line(aes(y = co2_ma12), colour = "steelblue", na.rm = TRUE) +
  labs(x = "Year", y = "CO2 (ppm)", title = "Monthly CO2 and 12-month moving average")
p1
ggsave("output/figures/figure_01_co2.png", p1, width = 8, height = 4, dpi = 300)

# 4. Create the time series and decompose ----

co2_ts <- ts(co2_data$co2_level,
             start = c(co2_data$year[1], co2_data$month[1]), frequency = 12)
co2_stl <- stl(co2_ts, s.window = "periodic")
plot(co2_stl)

# 5. Autocorrelation and stationarity ----

acf(co2_ts)
pacf(co2_ts)
adf.test(co2_ts)
kpss.test(co2_ts)

co2_diff <- diff(co2_ts)
adf.test(co2_diff)
kpss.test(co2_diff)
acf(co2_diff)
pacf(co2_diff)
# ADF null: unit root. KPSS null: stationarity.

# 6. Fit and check an ARIMA model ----

co2_arima <- auto.arima(co2_ts)
co2_arima
checkresiduals(co2_arima)

# Assess forecast accuracy using a 24-month chronological holdout.
co2_train <- window(co2_ts, end = time(co2_ts)[length(co2_ts) - 24])
co2_test <- window(co2_ts, start = time(co2_ts)[length(co2_ts) - 23])
train_arima <- auto.arima(co2_train)
accuracy(forecast(train_arima, h = 24), co2_test)

# 7. Forecast the next 24 months ----

co2_forecast <- forecast(co2_arima, h = 24)
plot(co2_forecast)

png("output/figures/figure_02_co2_forecast.png", width = 2000, height = 1200, res = 250)
plot(co2_forecast, xlab = "Year", ylab = "CO2 (ppm)")
dev.off()

forecast_tbl <- tibble(
  date = seq(max(co2_data$date), by = "month", length.out = 25)[-1],
  forecast = round(as.numeric(co2_forecast$mean), 2),
  lower_95 = round(as.numeric(co2_forecast$lower[, "95%"]), 2),
  upper_95 = round(as.numeric(co2_forecast$upper[, "95%"]), 2)
)
forecast_tbl
write.csv(forecast_tbl, "output/tables/table_01_forecast.csv", row.names = FALSE)

# Explain the chosen ARIMA orders and residual diagnostics.
# Interpret the prediction interval, not a confidence interval for the mean.

# PART B. Interrupted time series: confirmed Ebola cases ----

# 8. Prepare weekly counts ----

ebola_ll <- outbreaks::ebola_sierraleone_2014
glimpse(ebola_ll)
table(ebola_ll$status)
sum(is.na(ebola_ll$date_of_onset))

ebola_daily <- ebola_ll |>
  filter(status == "confirmed", !is.na(date_of_onset)) |>
  count(date_of_onset, name = "cases") |>
  complete(date_of_onset = seq(min(date_of_onset), max(date_of_onset), by = "day"),
           fill = list(cases = 0))

ebola_weekly <- ebola_daily |>
  mutate(week = floor_date(date_of_onset, "week", week_start = 1)) |>
  group_by(week) |>
  summarise(weekly_cases = sum(cases), days = n(), .groups = "drop") |>
  filter(days == 7) |>
  arrange(week)

# 9. Define the intervention and segmented model ----

# Same example as the book: WHO PHEIC declaration, 8 August 2014.
# Use an illustrative two-week lag, not a known causal response time.
intervention_date <- as.Date("2014-08-08")
intervention_week <- floor_date(intervention_date, "week", week_start = 1)
effective_week <- intervention_week + weeks(2)

ebola_its <- ebola_weekly |>
  mutate(
    time = row_number(),
    intervention_lag = ifelse(week >= effective_week, 1, 0),
    time_after_lag = ifelse(intervention_lag == 1,
                           as.numeric(week - effective_week) / 7, 0)
  )

p2 <- ggplot(ebola_its, aes(week, weekly_cases)) +
  geom_line() +
  geom_vline(xintercept = effective_week, linetype = "dashed") +
  labs(x = "Week", y = "Confirmed cases", title = "Weekly confirmed Ebola cases")
p2

model_its <- lm(weekly_cases ~ time + intervention_lag + time_after_lag, data = ebola_its)
summary(model_its)

# 10. Check diagnostics and account for residual autocorrelation ----

par(mfrow = c(2, 2))
plot(model_its)
par(mfrow = c(1, 1))
acf(residuals(model_its))

its_nw <- coeftest(model_its, vcov. = NeweyWest(model_its, prewhite = FALSE, adjust = TRUE))
its_nw

its_tbl <- tidy(its_nw, conf.int = TRUE)
its_tbl
write.csv(its_tbl, "output/tables/table_02_its.csv", row.names = FALSE)

# 11. Plot observed, fitted and projected pre-intervention trend ----

ebola_its <- ebola_its |>
  mutate(fitted = predict(model_its),
         counterfactual = predict(model_its,
           newdata = mutate(ebola_its, intervention_lag = 0, time_after_lag = 0)))

p3 <- ggplot(ebola_its, aes(week)) +
  geom_line(aes(y = weekly_cases, colour = "Observed")) +
  geom_line(aes(y = fitted, colour = "Fitted"), linetype = "dashed") +
  geom_line(aes(y = counterfactual, colour = "Projected pre-intervention trend"),
            linetype = "dotted") +
  geom_vline(xintercept = effective_week, linetype = "dashed") +
  labs(x = "Week", y = "Confirmed cases", colour = NULL,
       title = "Interrupted time series: Ebola cases") +
  theme(legend.position = "bottom")
p3
ggsave("output/figures/figure_03_ebola_its.png", p3, width = 9, height = 5, dpi = 300)

# Interpret baseline trend, immediate level change, and change in slope.
# The first post-intervention week is coded time_after_lag = 0.
# Partial first/last weeks are excluded. Consider surveillance and concurrent interventions.
# Newey-West corrects standard errors; it does not remove bias or prove causality.

# PART C. Extension: Time trend regression of COVID-19 deaths ----
# Run independently after class if time is limited.

url_covid <- "https://raw.githubusercontent.com/profjamal/biostatistics/main/data/covid_ts.csv"
covid_raw <- read.csv(if (file.exists("data/covid_ts.csv")) "data/covid_ts.csv"
  else if (file.exists("../../../data/covid_ts.csv")) "../../../data/covid_ts.csv"
  else url_covid)
covid_daily <- covid_raw |>
  transmute(date = as.Date(date), new_cases, new_deaths,
            vaccination = people_fully_vaccinated_per_hundred) |>
  arrange(date)

# Missing daily counts are not assumed to be zero without justification.
# Pre-vaccination coverage is set to zero only before the first reported value.
stopifnot(!anyDuplicated(covid_daily$date))
first_vac <- min(covid_daily$date[!is.na(covid_daily$vaccination)])
covid_daily <- covid_daily |>
  mutate(vaccination = ifelse(date < first_vac & is.na(vaccination), 0, vaccination))

covid_weekly <- covid_daily |>
  mutate(week = floor_date(date, "week", week_start = 1)) |>
  group_by(week) |>
  summarise(
    days = n(),
    weekly_cases = if (anyNA(new_cases)) NA_real_ else sum(new_cases),
    weekly_deaths = if (anyNA(new_deaths)) NA_real_ else sum(new_deaths),
    vaccination = mean(vaccination, na.rm = TRUE),
    .groups = "drop"
  ) |>
  arrange(week) |>
  mutate(time = as.numeric(week - min(week)) / 7 + 1)

covid_ttr <- covid_weekly |>
  filter(days == 7) |>
  drop_na(weekly_cases, weekly_deaths, vaccination)
nrow(covid_ttr)

# Newey-West requires ordered, equally spaced time points.
# Restrict to the longest consecutive complete series if gaps exist.
covid_ttr <- covid_ttr |>
  mutate(block = cumsum(c(TRUE, diff(time) != 1))) |>
  group_by(block) |>
  mutate(block_n = n()) |>
  ungroup() |>
  filter(block == block[which.max(block_n)])
nrow(covid_ttr)

model_ttr <- lm(weekly_deaths ~ time + weekly_cases + vaccination, data = covid_ttr)
summary(model_ttr)
acf(residuals(model_ttr))

ttr_nw <- coeftest(model_ttr, vcov. = NeweyWest(model_ttr, prewhite = FALSE, adjust = TRUE))
ttr_tbl <- tidy(ttr_nw, conf.int = TRUE)
ttr_tbl
write.csv(ttr_tbl, "output/tables/table_03_covid_ttr.csv", row.names = FALSE)

# This is an ecological association, not an individual-level vaccine effect.
