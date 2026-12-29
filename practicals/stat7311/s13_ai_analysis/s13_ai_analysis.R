# STAT7311 Practical 13: AI-assisted public health assessment ----

# QUESTION: What is the prevalence of High BP and which factors are associated?
# Follow five stages: prepare, describe, analyse, report, conclude.
# Use one Context -> Task -> Output prompt at a time. Run and verify locally.
# CONDITION: Never upload data, records, screenshots or numerical results to AI.
# Share only questions, variable definitions and sanitised code/error messages.

# Select id, age, sex, smoking, exercise, wt, ht, sbp and dbp.
# Units: age years, wt kg, ht cm, sbp/dbp mmHg. id is an identifier only.
# Create bmi = wt / (ht / 100)^2, then bmi_status:
# Normal <25; Overweight >=25 to <30; Obesity >=30 kg/m², in that order.
# The Normal teaching group includes BMI <18.5; explain this simplification.
# Create bp_status: High if sbp >=140 OR dbp >=90 mmHg;
# Normal if sbp <140 AND dbp <90. Order Normal, High.
# Category order: sex Male/Female; smoking No/Yes; exercise Low/Moderate/High.
# First categories are references. Keep source measurements for checking only.

# Table 1: age, sex, smoking, exercise, bmi_status and bp_status.
# Figure 1: Normal/High percentages with 95% CIs.
# Table 2: compare age, sex, bmi_status, smoking and exercise by bp_status.
# Optional Table 3: crude and adjusted ORs for these same five factors.
# Use bmi_status consistently; do not report continuous BMI or source measurements.
# Age remains continuous. Do not include SBP/DBP as predictors of bp_status.
# Caption tables/figures; use proper labels/units and 3-decimal p-values (<0.001).

# Retain prompts, local checks, corrections and decisions in the supplied logs.
# Correct one runtime error and one silent coding error. Running is not verification.
# A good conclusion summarises findings; an excellent conclusion weighs evidence,
# uncertainty and limitations, then justifies proportionate public health actions.
# Submit the script, outputs, logs and your own interpretation through the course
# channel. Acknowledge AI assistance. Never upload the submission to AI.
# Read the separately supplied prompts_and_checks.txt before using the reference code.


# 1. Prepare the data ----

# Setup 1. Project and folders

getwd()

dir.create("data")
dir.create("outputs")
dir.create("outputs/tables")
dir.create("outputs/plots")
dir.create("outputs/reports")

# Setup 2. Packages

library(tidyverse)
library(labelled)
library(gtsummary)
library(flextable)
library(REdaS)

# Setup 3. Import local data or download from GitHub

url <- "https://raw.githubusercontent.com/profjamal/biostatistics/main/data/healthstatus.csv"
dat_ori <- read.csv(if (file.exists("data/healthstatus.csv")) "data/healthstatus.csv"
  else if (file.exists("../../../data/healthstatus.csv")) "../../../data/healthstatus.csv"
  else url)

# Setup 4. Select variables

dat <- dat_ori |>
  select(id, age, sex, smoking, exercise, wt, ht, sbp, dbp)
str(dat)

# Setup 5. Create variables, factors and labels

dat <- dat |>
  mutate(
    sex = factor(sex, levels = c("Male", "Female")),
    smoking = factor(smoking, levels = c("No", "Yes")),
    exercise = factor(exercise, levels = c("Low", "Moderate", "High")),

    bmi = wt / (ht / 100)^2,
    bmi_status = ifelse(bmi < 25, "Normal",
                       ifelse(bmi < 30, "Overweight", "Obesity")),
    bmi_status = factor(bmi_status, levels = c("Normal", "Overweight", "Obesity")),

    bp_status = ifelse(sbp >= 140 | dbp >= 90, "High", "Normal"),
    bp_status = factor(bp_status, levels = c("Normal", "High"))
  )

var_label(dat) <- list(
  age = "Age (years)",
  sex = "Sex",
  smoking = "Current smoking",
  exercise = "Exercise level",
  bmi_status = "BMI status",
  bp_status = "Blood pressure status"
)

colSums(is.na(dat))

summary(dat)
glimpse(dat)

# 2. Describe the data ----

# Check numerical distributions ----

hist(dat$age, main = "Age", xlab = "Years")
qqnorm(dat$age)
qqline(dat$age)

# Table 1. Baseline characteristics ----

tab1 <- dat |>
  select(age, sex, smoking, exercise, bmi_status, bp_status) |>
  tbl_summary(
    type = all_categorical() ~ "categorical",
    statistic = all_continuous() ~ "{mean} ({sd})",
    digits = all_continuous() ~ 1
  ) |>
  modify_caption("Table 1. Baseline characteristics of participants.")

tab1

# Check summaries

mean(dat$age)
sd(dat$age)
table(dat$sex)

# 3. Analyse the main question ----

# Figure 1. BP percentages with approximate 95% CIs ----

prev <- freqCI(dat$bp_status)
prev
100 * prop.table(table(dat$bp_status))
barplot(prev, ylim = c(0, 100),
        main = "Figure 1. BP status with approximate 95% CIs")

# Verify the same approximate (Wald) 95% CI

fig1 <- dat |> 
  select(bp_status) |> 
  tbl_summary(type = all_categorical() ~ "categorical") |>
  add_ci(method = all_categorical() ~ "wald")

fig1


# Table 2. Bivariable comparisons by BP status ----

# Check numerical distributions within each BP group, not just overall.

par(mfrow = c(1, 2))
qqnorm(dat$age[dat$bp_status == "Normal"], main = "Age: Normal BP")
qqnorm(dat$age[dat$bp_status == "High"], main = "Age: High BP")
par(mfrow = c(1, 1))
# Expected counts

with(dat, chisq.test(table(sex, bp_status), correct = FALSE)$expected)
with(dat, chisq.test(table(smoking, bp_status), correct = FALSE)$expected)
with(dat, chisq.test(table(exercise, bp_status), correct = FALSE)$expected)
with(dat, chisq.test(table(bmi_status, bp_status), correct = FALSE)$expected)

tab2 <- dat |>
  select(bp_status, age, sex, bmi_status, smoking, exercise) |>
  tbl_summary(
    by = bp_status,
    type = all_categorical() ~ "categorical",
    statistic = all_continuous() ~ "{mean} ({sd})",
    digits = all_continuous() ~ 1
  ) |>
  add_p(test = list(all_continuous() ~ "t.test",
                    all_categorical() ~ "chisq.test.no.correct"),
        pvalue_fun = label_style_pvalue(digits = 3)) |>
  modify_caption("Table 2. Factors associated with BP status: bivariable analysis.")
tab2
# Check tests

t.test(age ~ bp_status, data = dat)
with(dat, chisq.test(table(smoking, bp_status), correct = FALSE))

res <- list(prevalence = prev, table1 = tab1, table2 = tab2,
            n_baseline = nrow(dat))

# Optional Table 3. Crude and adjusted logistic regression ----

dat_analytic <- dat |> select(bp_status, age, sex, bmi_status, smoking, exercise)
dat_analytic <- dat_analytic[complete.cases(dat_analytic), ]
nrow(dat_analytic)
levels(dat_analytic$bp_status)
tab_crude <- dat_analytic |>
  tbl_uvregression(
    y = bp_status,
    method = glm,
    method.args = list(family = binomial),
    exponentiate = TRUE,
    hide_n = TRUE,
    pvalue_fun = label_style_pvalue(digits = 3)
  )

fit <- glm(bp_status ~ age + sex + bmi_status + smoking + exercise,
           data = dat_analytic, family = binomial)

summary(fit)

tab_adj <- tbl_regression(fit, exponentiate = TRUE,
                          pvalue_fun = label_style_pvalue(digits = 3))

tab3 <- tbl_merge(
  list(tab_crude, tab_adj), tab_spanner = c("**Crude**", "**Adjusted**")
) |>
  modify_caption("Table 3. Crude and adjusted odds ratios for High BP.")
tab3
# Check one crude OR

fit_age <- glm(bp_status ~ age, data = dat_analytic, family = binomial)
exp(coef(fit_age))
res$table3 <- tab3
res$adjusted <- fit
res$n_model <- nrow(dat_analytic)

# 4. Save outputs ----

# Objective 1. Baseline characteristics

tab1 |> as_flex_table() |>
  save_as_docx(path = "outputs/tables/table_01_baseline_characteristics.docx")

# Objective 2. High BP prevalence

png("outputs/plots/figure_01_bp_status_prevalence.png", width = 1800, height = 1200, res = 300)

barplot(prev, ylim = c(0, 100),
        main = "Figure 1. BP status with approximate 95% CIs")

dev.off()

# Objective 3. Factors associated with BP status

tab2 |> as_flex_table() |>
  save_as_docx(path = "outputs/tables/table_02_bivariable_associations.docx")

# Objective 4. Crude and adjusted associations

if (!is.null(res$table3)) {
  res$table3 |> as_flex_table() |>
    add_footer_lines("Adjusted for age, sex, BMI status, smoking and exercise.") |>
    save_as_docx(path = "outputs/tables/table_03_crude_adjusted_associations.docx")
}

saveRDS(dat, "data/s13_analysis_data.rds")
saveRDS(res, "outputs/reports/s13_high_bp_results.rds")





