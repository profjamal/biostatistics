# STAT7242 Session 10: Survival analysis (CLO2 and CLO3)
# Biostatistics with R: Survival Analysis
# Install once: survival, survminer, tidyverse, gtsummary, flextable.

# 1. Set up ----

library(survival)
library(survminer)
library(tidyverse)
library(gtsummary)
library(flextable)

dir.create("output", showWarnings = FALSE)
dir.create("output/tables", showWarnings = FALSE)
dir.create("output/figures", showWarnings = FALSE)

# 2. Prepare the lung cancer survival dataset ----

lung <- survival::lung
lung2 <- lung |>
  mutate(
    status = ifelse(status == 2, 1, 0),
    sex = factor(sex, levels = c(1, 2), labels = c("Male", "Female"))
  )

glimpse(lung2)
summary(lung2)
table(lung2$status)
colSums(is.na(lung2))
# Event: death = 1; censored = 0. Follow-up time is in days.
surv_object <- Surv(time = lung2$time, event = lung2$status)
head(surv_object)

# 3. Overall survival: Kaplan-Meier ----

km_fit <- survfit(surv_object ~ 1, data = lung2)
summary(km_fit)$table
summary(km_fit, times = c(90, 180, 365))

km_plot <- ggsurvplot(km_fit, conf.int = TRUE, risk.table = TRUE,
  xlab = "Time (days)", ylab = "Survival probability",
  title = "Overall survival curve")
print(km_plot)

png("output/figures/figure_01_km_overall.png", width = 1800, height = 1800, res = 250)
print(km_plot)
dev.off()

# 4. Compare survival by sex ----

km_sex <- survfit(surv_object ~ sex, data = lung2)
summary(km_sex)$table
summary(km_sex, times = c(90, 180, 365))

km_sex_plot <- ggsurvplot(km_sex, conf.int = TRUE, pval = TRUE,
  risk.table = TRUE, legend.title = "Sex",
  xlab = "Time (days)", ylab = "Survival probability",
  title = "Survival by sex")
print(km_sex_plot)

png("output/figures/figure_02_km_sex.png", width = 1800, height = 1800, res = 250)
print(km_sex_plot)
dev.off()

survdiff(surv_object ~ sex, data = lung2)
# The default is the log-rank test; rho = 1 is a weighted alternative.
survdiff(surv_object ~ sex, data = lung2, rho = 1)

# 5. Cox regression ----

# Use a common sample for unadjusted and adjusted hazard ratios.
cox_data <- lung2 |> drop_na(time, status, age, sex, ph.ecog)
nrow(cox_data)
table(cox_data$status)

cox_simple <- coxph(Surv(time, status) ~ sex, data = cox_data)
summary(cox_simple)

cox_multiple <- coxph(Surv(time, status) ~ age + sex + ph.ecog, data = cox_data)
summary(cox_multiple)

# 6. Model diagnostics ----

# Proportional hazards: test and inspect scaled Schoenfeld residuals.
ph_test <- cox.zph(cox_multiple)
ph_test
par(mfrow = c(2, 2))
plot(ph_test)
par(mfrow = c(1, 1))

png("output/figures/figure_03_schoenfeld.png", width = 2000, height = 1700, res = 250)
par(mfrow = c(2, 2))
plot(ph_test)
dev.off()

# Assess the functional form for age using martingale residuals.
cox_no_age <- coxph(Surv(time, status) ~ sex + ph.ecog, data = cox_data)
plot(cox_data$age, residuals(cox_no_age, type = "martingale"),
     xlab = "Age (years)", ylab = "Martingale residual")
lines(lowess(cox_data$age, residuals(cox_no_age, type = "martingale")), col = "blue")

# Independence and non-informative censoring require study-design judgment.

# 7. Present and interpret findings ----

tab1 <- tbl_regression(cox_multiple, exponentiate = TRUE,
  label = list(age ~ "Age (years)", sex ~ "Sex", ph.ecog ~ "ECOG performance status"),
  estimate_fun = ~style_number(.x, digits = 2),
  pvalue_fun = ~style_pvalue(.x, digits = 3)) |>
  bold_labels() |>
  modify_caption("Table 1. Adjusted Cox proportional hazards regression.")
tab1

tab1 |> as_flex_table() |> save_as_docx(path = "output/tables/table_01_cox.docx")

# Interpret the median survival, log-rank p-value and adjusted hazard ratio.
# What is the difference between a hazard ratio and a survival probability?
# If proportional hazards is questionable, what should be done before reporting?
