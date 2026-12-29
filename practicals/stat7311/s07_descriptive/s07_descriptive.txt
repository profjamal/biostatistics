# STAT7311 Session 07: Descriptive analysis
# Open this folder's RStudio project. Run one section at a time.


# 1. Set up ----

# Install once: tidyverse, gtsummary, labelled, flextable, psych.

library(tidyverse)
library(gtsummary)
library(labelled)
library(flextable)

theme_set(theme_classic(base_size = 12))

# Create once; existing-folder warnings on later runs are harmless.
dir.create("data")
dir.create("output")
dir.create("output/tables")
dir.create("output/figures")


# 2. Import and prepare data ----

url <- "https://raw.githubusercontent.com/profjamal/biostatistics/main/data/healthstatus.csv"

dat <- read.csv(if (file.exists("data/healthstatus.csv")) "data/healthstatus.csv"
  else if (file.exists("../../../data/healthstatus.csv")) "../../../data/healthstatus.csv"
  else url)

dat |> write.csv("data/healthstatus.csv", row.names = FALSE)

# Offline: dat <- read.csv("data/healthstatus.csv")

head(dat)
str(dat)
nrow(dat)
colSums(is.na(dat))

# BMI: <25, 25 to <30, >=30. The first group includes underweight.
# High BP: SBP >=140 OR DBP >=90 mmHg; a screening classification.

dat <- dat |>
  mutate(
    sex = factor(sex, levels = c("Male", "Female")),
    smoking = factor(smoking, levels = c("No", "Yes")),
    exercise = factor(exercise, levels = c("Low", "Moderate", "High")),
    bmi = wt / (ht / 100)^2,
    bmi_status = ifelse(bmi < 25, "Normal",
                        ifelse(bmi < 30, "Overweight", "Obesity")),
    bmi_status = factor(
      bmi_status,
      levels = c("Normal", "Overweight", "Obesity")
    ),
    bp_status = ifelse(sbp >= 140 | dbp >= 90, "High", "Normal"),
    bp_status = factor(bp_status, levels = c("Normal", "High"))
  ) |>
  set_variable_labels(
    age = "Age (years)",
    sex = "Sex",
    smoking = "Current smoking",
    exercise = "Exercise level",
    bmi_status = "BMI status",
    sbp = "Systolic blood pressure (mmHg)",
    dbp = "Diastolic blood pressure (mmHg)",
    hba1c = "HbA1c (%)",
    hcy = "Homocysteine",
    bp_status = "Blood pressure status"
  )


# 3. Describe numerical variables ----

dat |> pull(age) |> mean()
dat |> pull(age) |> sd()
dat |> pull(age) |> median()
dat |> pull(age) |> range()
dat |> pull(age) |> quantile(probs = c(0.25, 0.5, 0.75))
dat |> pull(age) |> IQR()
dat |> pull(age) |> summary()

# SD describes participant variability; it is not a confidence interval.

p1 <- dat |>
  ggplot(aes(age)) +
  geom_histogram(binwidth = 5, fill = "grey60", colour = "white") +
  labs(
    x = "Age (years)", y = "Number of participants",
    caption = "Figure 1. Distribution of participant age."
  )

p1

ggsave("output/figures/figure_01_age.png", p1,
       width = 6, height = 4, dpi = 300)

p2 <- dat |>
  ggplot(aes(sample = age)) +
  stat_qq() +
  stat_qq_line() +
  labs(
    x = "Theoretical normal quantiles", y = "Age (years)",
    caption = "Figure 2. Normal Q-Q plot of participant age."
  )

p2

ggsave("output/figures/figure_02_age_qq.png", p2,
       width = 6, height = 4, dpi = 300)

dat |> pull(age) |> psych::describe()
dat |> pull(age) |> shapiro.test()

# Read the plots too; a non-significant Shapiro test does not prove normality.

p3 <- dat |>
  ggplot(aes(hcy)) +
  geom_histogram(binwidth = 2, fill = "grey60", colour = "white") +
  labs(
    x = "Homocysteine", y = "Number of participants",
    caption = "Figure 3. Distribution of homocysteine values."
  )

p3

ggsave("output/figures/figure_03_hcy.png", p3,
       width = 6, height = 4, dpi = 300)

p4 <- dat |>
  ggplot(aes(sample = hcy)) +
  stat_qq() +
  stat_qq_line() +
  labs(
    x = "Theoretical normal quantiles", y = "Homocysteine",
    caption = "Figure 4. Normal Q-Q plot of homocysteine."
  )

p4

ggsave("output/figures/figure_04_hcy_qq.png", p4,
       width = 6, height = 4, dpi = 300)

dat |> pull(hcy) |> psych::describe()
dat |> pull(hcy) |> shapiro.test()
dat |> pull(hcy) |> mean()
dat |> pull(hcy) |> median()
dat |> pull(hcy) |> quantile(probs = c(0.25, 0.75))
dat |> pull(hcy) |> IQR()

# Approximately normal: mean (SD). Skewed: median (Q1, Q3).
# Check SBP, DBP and HbA1c in the same way before choosing summaries.

tab1 <- dat |>
  select(age, sbp, dbp, hba1c, hcy) |>
  tbl_summary(
    statistic = list(
      c(age, sbp, dbp, hba1c) ~ "{mean} ({sd})",
      hcy ~ "{median} ({p25}, {p75})"
    ),
    digits = all_continuous() ~ 1
  ) |>
  modify_caption("Table 1. Numerical characteristics of participants.")

tab1

tab1 |>
  as_flex_table() |>
  save_as_docx(path = "output/tables/table_01_numerical.docx")


# 4. Describe categorical variables ----

dat |> pull(sex) |> table()

dat |> pull(sex) |> table() |> prop.table() |> round(3)

dat |> count(bp_status) |> mutate(Percent = 100 * n / sum(n))

p5 <- dat |>
  ggplot(aes(sex)) +
  geom_bar(fill = "grey60") +
  labs(
    x = "Sex", y = "Number of participants",
    caption = "Figure 5. Distribution of participants by sex."
  )

p5

ggsave("output/figures/figure_05_sex.png", p5,
       width = 6, height = 4, dpi = 300)

p6 <- dat |>
  ggplot(aes(exercise)) +
  geom_bar(fill = "grey60") +
  labs(
    x = "Exercise level", y = "Number of participants",
    caption = "Figure 6. Distribution of participant exercise levels."
  )

p6

ggsave("output/figures/figure_06_exercise.png", p6,
       width = 6, height = 4, dpi = 300)

tab2 <- dat |>
  select(sex, smoking, exercise, bmi_status, bp_status) |>
  tbl_summary(
    type = all_categorical() ~ "categorical",
    digits = all_categorical() ~ c(0, 1)
  ) |>
  modify_caption("Table 2. Categorical characteristics of participants.")

tab2

tab2 |>
  as_flex_table() |>
  save_as_docx(path = "output/tables/table_02_categorical.docx")


# 5. Present baseline characteristics ----

# Final table uses BMI/BP categories; omit their source measurements and ID.

tab3 <- dat |>
  select(age, sex, smoking, exercise, bmi_status, bp_status, hba1c, hcy) |>
  tbl_summary(
    type = all_categorical() ~ "categorical",
    statistic = list(
      c(age, hba1c) ~ "{mean} ({sd})",
      hcy ~ "{median} ({p25}, {p75})"
    ),
    digits = list(
      all_continuous() ~ 1,
      all_categorical() ~ c(0, 1)
    )
  ) |>
  modify_caption("Table 3. Baseline characteristics of participants.")

tab3

tab3 |>
  as_flex_table() |>
  save_as_docx(path = "output/tables/table_03_baseline.docx")

# Report: sample size, selected characteristics and appropriate summaries.
# Verify captions, labels, units and denominators against the data.
# Practice: check HbA1c's distribution and justify its summary.




