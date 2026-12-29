# STAT7311 Sessions 08-11: Bivariable analysis
# Open this folder's RStudio project. Run one section at a time.


# 1. Set up ----

# Install once: tidyverse, gtsummary, labelled, flextable, car.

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

url <- "https://raw.githubusercontent.com/profjamal/biostatistics/main/data/intervention.csv"

dat <- read.csv(if (file.exists("data/intervention.csv")) "data/intervention.csv"
  else if (file.exists("../../../data/intervention.csv")) "../../../data/intervention.csv"
  else url)

dat |> write.csv("data/intervention.csv", row.names = FALSE)

# Offline: dat <- read.csv("data/intervention.csv")

head(dat)
str(dat)
nrow(dat)
colSums(is.na(dat))

# Sex: 1 Male, 0 Female. Smoking: 0 No, 1 Yes; intervention: 0 Diet Only, 1 Diet + Exercise.
# BMI: <25, 25 to <30, >=30; the first group includes underweight.
# High BP: SBP >=140 OR DBP >=90 mmHg; a screening classification.

dat <- dat |>
  rename_with(tolower) |>
  mutate(
    sex = factor(sex, levels = c(1, 0), labels = c("Male", "Female")),
    smoking = factor(smoking, levels = c(0, 1), labels = c("No", "Yes")),
    intervention = factor(
      intervention, levels = c(0, 1), labels = c("Diet Only", "Diet + Exercise")
    ),
    centre = factor(centre),
    bmi = weight / (height / 100)^2,
    bmi_status = ifelse(bmi < 25, "Normal",
                        ifelse(bmi < 30, "Overweight", "Obesity")),
    bmi_status = factor(
      bmi_status, levels = c("Normal", "Overweight", "Obesity")
    ),
    bp_status = ifelse(sbp >= 140 | dbp >= 90, "High", "Normal"),
    bp_status = factor(bp_status, levels = c("Normal", "High")),
    bmi2 = weight2 / (height / 100)^2,
    bmi_status2 = ifelse(bmi2 < 25, "Normal",
                         ifelse(bmi2 < 30, "Overweight", "Obesity")),
    bmi_status2 = factor(
      bmi_status2, levels = c("Normal", "Overweight", "Obesity")
    ),
    bp_status2 = ifelse(sbp2 >= 140 | dbp2 >= 90, "High", "Normal"),
    bp_status2 = factor(bp_status2, levels = c("Normal", "High"))
  ) |>
  set_variable_labels(
    age = "Age (years)",
    sex = "Sex",
    smoking = "Current smoking",
    bmi_status = "BMI status",
    bp_status = "Blood pressure status",
    fbs = "Fasting blood glucose (mmol/L)",
    fbs2 = "Follow-up fasting blood glucose (mmol/L)",
    bmi_status2 = "Follow-up BMI status",
    bp_status2 = "Follow-up blood pressure status"
  )


# 3. Describe baseline characteristics ----

tab1 <- dat |>
  select(age, sex, smoking, bmi_status, bp_status, fbs) |>
  tbl_summary(
    type = all_categorical() ~ "categorical",
    statistic = all_continuous() ~ "{mean} ({sd})",
    digits = list(
      all_continuous() ~ 1,
      all_categorical() ~ c(0, 1)
    )
  ) |>
  modify_caption("Table 1. Baseline characteristics of participants.")

tab1

tab1 |>
  as_flex_table() |>
  save_as_docx(path = "output/tables/table_01_baseline.docx")


# 4. Compare two independent means ----

# Check distributions within groups; Welch's test allows unequal variances.

p1 <- dat |>
  select(bp_status, age, fbs) |>
  pivot_longer(c(age, fbs), names_to = "variable", values_to = "value") |>
  ggplot(aes(sample = value)) +
  stat_qq() +
  stat_qq_line() +
  facet_grid(variable ~ bp_status, scales = "free_y") +
  labs(
    x = "Theoretical normal quantiles", y = "Observed value",
    caption = "Figure 1. Age and glucose distributions within BP groups."
  )

p1

ggsave("output/figures/figure_01_group_qq.png", p1,
       width = 7, height = 5, dpi = 300)

t.test(age ~ bp_status, data = dat)
t.test(fbs ~ bp_status, data = dat)

# Student's t-test assumes equal variances; compare its output with Welch's.
t.test(age ~ bp_status, data = dat, var.equal = TRUE)

tab2 <- dat |>
  select(bp_status, age, fbs) |>
  tbl_summary(
    by = bp_status,
    statistic = all_continuous() ~ "{mean} ({sd})",
    digits = all_continuous() ~ 1
  ) |>
  add_p(
    test = all_continuous() ~ "t.test",
    pvalue_fun = label_style_pvalue(digits = 3)
  ) |>
  modify_caption("Table 2. Mean age and glucose by BP status (Welch t-tests).")

tab2

tab2 |>
  as_flex_table() |>
  save_as_docx(path = "output/tables/table_02_independent_means.docx")

# Alternative for unsuitable distributions: Wilcoxon rank-sum test.
# wilcox.test(fbs ~ bp_status, data = dat)


# 5. Compare more than two independent means ----

car::leveneTest(fbs ~ bmi_status, data = dat)

fit <- aov(fbs ~ bmi_status, data = dat)

summary(fit)

fit |> residuals() |> shapiro.test()

# Inspect residuals and variance patterns; a test p-value alone is insufficient.
plot(fit, which = 1)
plot(fit, which = 2)

TukeyHSD(fit)

tab3 <- dat |>
  select(bmi_status, fbs) |>
  tbl_summary(
    by = bmi_status,
    statistic = all_continuous() ~ "{mean} ({sd})",
    digits = all_continuous() ~ 1
  ) |>
  add_p(
    test = all_continuous() ~ "oneway.test",
    test.args = all_continuous() ~ list(var.equal = TRUE),
    pvalue_fun = label_style_pvalue(digits = 3)
  ) |>
  modify_caption("Table 3. Mean glucose by BMI status (one-way ANOVA).")

tab3

tab3 |>
  as_flex_table() |>
  save_as_docx(path = "output/tables/table_03_anova.docx")

# Alternatives: Welch ANOVA for unequal variances; Kruskal-Wallis for ranks.
# oneway.test(fbs ~ bmi_status, data = dat)
# kruskal.test(fbs ~ bmi_status, data = dat)
# Tukey comparisons belong to the equal-variance ANOVA above.


# 6. Assess correlation ----

p2 <- dat |>
  ggplot(aes(age, fbs)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE) +
  labs(
    x = "Age (years)", y = "Fasting blood glucose (mmol/L)",
    caption = "Figure 2. Association between age and fasting blood glucose."
  )

p2

ggsave("output/figures/figure_02_correlation.png", p2,
       width = 6, height = 4, dpi = 300)

cor.test(dat$age, dat$fbs, method = "pearson")

# Pearson assesses linear association; Spearman assesses monotonic association.
# cor.test(dat$age, dat$fbs, method = "spearman", exact = FALSE)


# 7. Compare independent proportions ----

counts <- table(dat$bp_status, dat$bmi_status)

counts

chi <- counts |> chisq.test(correct = FALSE)

chi$expected
chi

# Fisher's exact test is an alternative when expected counts are small.
counts |> fisher.test()

tab4 <- dat |>
  select(bp_status, bmi_status) |>
  tbl_summary(
    by = bp_status,
    type = all_categorical() ~ "categorical",
    digits = all_categorical() ~ c(0, 1)
  ) |>
  add_p(
    test = all_categorical() ~ "chisq.test.no.correct",
    pvalue_fun = label_style_pvalue(digits = 3)
  ) |>
  modify_caption("Table 4. BMI status by BP status (Pearson chi-square test).")

tab4

tab4 |>
  as_flex_table() |>
  save_as_docx(path = "output/tables/table_04_proportions.docx")


# 8. Combine bivariable comparisons ----

# Column percentages; Welch t-tests and Pearson chi-square without correction.

tab5 <- dat |>
  select(bp_status, age, sex, smoking, bmi_status, fbs) |>
  tbl_summary(
    by = bp_status,
    type = all_categorical() ~ "categorical",
    statistic = all_continuous() ~ "{mean} ({sd})",
    digits = list(
      all_continuous() ~ 1,
      all_categorical() ~ c(0, 1)
    )
  ) |>
  add_p(
    test = list(
      all_continuous() ~ "t.test",
      all_categorical() ~ "chisq.test.no.correct"
    ),
    pvalue_fun = label_style_pvalue(digits = 3)
  ) |>
  modify_caption("Table 5. Bivariable associations with BP status.")

tab5

tab5 |>
  as_flex_table() |>
  save_as_docx(path = "output/tables/table_05_bivariable.docx")


# 9. Compare paired means ----

# Check within-person differences, rather than separate time distributions.
change <- dat$fbs - dat$fbs2

qqnorm(change)
qqline(change)
shapiro.test(change)

t.test(dat$fbs, dat$fbs2, paired = TRUE)

# Positive difference means baseline glucose is higher than follow-up.
# wilcox.test(dat$fbs, dat$fbs2, paired = TRUE, exact = FALSE)

paired_glucose <- dat |>
  select(id, fbs, fbs2) |>
  pivot_longer(c(fbs, fbs2), names_to = "time", values_to = "glucose") |>
  mutate(
    time = factor(time, levels = c("fbs", "fbs2"),
                  labels = c("Baseline", "Follow-up"))
  ) |>
  set_variable_labels(glucose = "Fasting blood glucose (mmol/L)")

tab6 <- paired_glucose |>
  tbl_summary(
    by = time,
    include = glucose,
    statistic = all_continuous() ~ "{mean} ({sd})",
    digits = all_continuous() ~ 1
  ) |>
  add_p(
    test = glucose ~ "paired.t.test",
    group = id,
    pvalue_fun = label_style_pvalue(digits = 3)
  ) |>
  modify_caption("Table 6. Baseline and follow-up glucose (paired t-test).")

tab6

tab6 |>
  as_flex_table() |>
  save_as_docx(path = "output/tables/table_06_paired_means.docx")


# 10. Compare paired binary proportions ----

counts <- table(dat$bp_status, dat$bp_status2)

counts
counts |> mcnemar.test()

# Exact McNemar test uses discordant pairs only.
binom.test(counts[1, 2], counts[1, 2] + counts[2, 1])

tab7 <- dat |>
  select(bp_status, bp_status2) |>
  tbl_summary(
    type = all_categorical() ~ "categorical",
    digits = all_categorical() ~ c(0, 1)
  ) |>
  modify_caption("Table 7. Baseline and follow-up BP status.")

tab7

tab7 |>
  as_flex_table() |>
  save_as_docx(path = "output/tables/table_07_paired_proportions.docx")

# Table 7 is descriptive; report the exact McNemar p-value alongside it.


# 11. Review paired BMI categories (optional) ----

table(dat$bmi_status, dat$bmi_status2)

tab8 <- dat |>
  select(bmi_status, bmi_status2) |>
  tbl_summary(
    type = all_categorical() ~ "categorical",
    digits = all_categorical() ~ c(0, 1)
  ) |>
  modify_caption("Table 8. Baseline and follow-up BMI status (descriptive).")

tab8

tab8 |>
  as_flex_table() |>
  save_as_docx(path = "output/tables/table_08_paired_bmi.docx")

# Sparse paired categories need a suitable paired-category method.
# An independent chi-square test is inappropriate for these paired data.


# 12. Report and verify ----

# State the comparison, test, estimate, 95% CI where available, and p-value.
# Check the source output, units, reference groups and denominators.
# Use p to 3 decimals, or p<0.001; do not interpret association as causation.
# Within-person change alone does not establish an intervention effect.




