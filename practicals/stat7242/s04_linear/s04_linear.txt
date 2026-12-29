# STAT7242 Session 04: Linear regression and correlation (CLO2 and CLO3)
# Biostatistics with R: Linear Regression
# Install once: tidyverse, gtsummary, flextable, car, lmtest, gvlma.

# 1. Set up ----

library(tidyverse)
library(gtsummary)
library(flextable)
library(car)
library(lmtest)
library(gvlma)

theme_set(theme_classic(base_size = 12))
style_p <- function(x) style_pvalue(x, digits = 3)
dir.create("output", showWarnings = FALSE)
dir.create("output/tables", showWarnings = FALSE)
dir.create("output/figures", showWarnings = FALSE)

# 2. Import and prepare data ----

url <- "https://raw.githubusercontent.com/profjamal/biostatistics/main/data/intervention.csv"
mydata <- read.csv(if (file.exists("data/intervention.csv")) "data/intervention.csv"
  else if (file.exists("../../../data/intervention.csv")) "../../../data/intervention.csv"
  else url)
head(mydata)
str(mydata)
colSums(is.na(mydata))

# Sex reference: Female; smoking: No; BMI: Normal; BP: Normal.
# BMI <25 includes underweight; high BP is a screening classification.
mydata <- mydata |>
  mutate(
    Sex = factor(Sex, levels = c(0, 1), labels = c("Female", "Male")),
    Smoking = factor(Smoking, levels = c(0, 1), labels = c("No", "Yes")),
    BMI = Weight / (Height / 100)^2,
    BMI_status = cut(BMI, c(-Inf, 25, 30, Inf),
                     labels = c("Normal", "Overweight", "Obese"), right = FALSE),
    BP = factor(ifelse(SBP >= 140 | DBP >= 90, "High", "Normal"),
                levels = c("Normal", "High"))
  )

# Objective: identify factors associated with fasting blood sugar (FBS).
# Common complete-case sample for unadjusted and adjusted models.
dat <- mydata |> drop_na(FBS, Age, Sex, Smoking, BMI_status, BP)
nrow(dat)
summary(dat$FBS)

# 3. Correlation and simple linear regression ----

p1 <- ggplot(dat, aes(Age, FBS)) +
  geom_point() +
  geom_smooth(method = "lm", formula = y ~ x) +
  labs(x = "Age (years)", y = "Fasting blood glucose (mmol/L)")
p1
ggsave("output/figures/figure_01_age_fbs.png", p1, width = 7, height = 5, dpi = 300)

cor.test(dat$Age, dat$FBS, method = "pearson")

model1 <- lm(FBS ~ Age, data = dat)
summary(model1)
anova(model1)
confint(model1)

# Normality concerns the residuals, not the raw outcome; independence is
# judged primarily from study design. Use plots with formal tests.
par(mfrow = c(2, 2))
plot(model1)
par(mfrow = c(1, 1))
shapiro.test(residuals(model1))
bptest(model1)

# 4. Unadjusted linear regression ----

model2 <- lm(FBS ~ Sex, data = dat)
model3 <- lm(FBS ~ Smoking, data = dat)
model4 <- lm(FBS ~ BMI_status, data = dat)
model5 <- lm(FBS ~ BP, data = dat)

summary(model4)
anova(model4)

slr_tbl <- tbl_uvregression(
  dat, y = FBS, method = lm,
  include = c(Age, Sex, Smoking, BMI_status, BP),
  label = list(Age ~ "Age (years)", Sex ~ "Sex", Smoking ~ "Smoking",
               BMI_status ~ "BMI status", BP ~ "Blood pressure status"),
  pvalue_fun = style_p
) |> add_global_p(include = BMI_status, keep = TRUE, type = "II") |> bold_labels()
slr_tbl

# 5. Multivariable linear regression ----

# Select predictors based on scientific reasoning, not only crude p-values.
model6 <- lm(FBS ~ Age + Sex + Smoking + BMI_status + BP, data = dat)
summary(model6)
confint(model6)
car::Anova(model6, type = 2)

# 6. Check the adjusted model ----

par(mfrow = c(2, 2))
plot(model6)
par(mfrow = c(1, 1))

png("output/figures/figure_02_linear_diagnostics.png", width = 2000, height = 1700, res = 250)
par(mfrow = c(2, 2))
plot(model6)
dev.off()

shapiro.test(residuals(model6))
bptest(model6)
vif(model6)
summary(influence.measures(model6))
gvlma(model6)
# A non-significant test does not establish that assumptions hold.
# Read the residual, Q-Q, scale-location and leverage plots together.

# Consider robust standard errors if residual variance is nonconstant.
# lmtest::coeftest(model6, vcov. = sandwich::vcovHC(model6, type = "HC3"))

# 7. Present results ----

mlr_tbl <- tbl_regression(model6, pvalue_fun = style_p,
  label = list(Age ~ "Age (years)", Sex ~ "Sex", Smoking ~ "Smoking",
               BMI_status ~ "BMI status", BP ~ "Blood pressure status")) |>
  add_global_p(include = BMI_status, keep = TRUE, type = "II") |>
  bold_labels()
mlr_tbl

tab1 <- tbl_merge(list(slr_tbl, mlr_tbl),
  tab_spanner = c("**Unadjusted**", "**Adjusted**")) |>
  modify_caption("Table 1. Factors associated with fasting blood glucose.")
tab1

tab1 |> as_flex_table() |> save_as_docx(path = "output/tables/table_01_linear.docx")

# Reporting exercise:
# 1. Interpret the correlation and simple regression coefficient for age.
# 2. Compare the unadjusted and adjusted coefficients for age and BMI status.
# 3. Report the model F-test, adjusted R-squared and sample size.
# 4. Interpret the adjusted coefficients and their 95% CIs in mmol/L.
# 5. Decide whether the diagnostics support reporting the fitted model.
# Associations do not establish causation.
