# STAT7242 Session 06: Logistic regression (CLO2 and CLO3)
# Biostatistics with R: Logistic Regression
# Install once: tidyverse, gtsummary, flextable, car, ResourceSelection, pROC, nnet, MASS.

# 1. Set up ----

library(tidyverse)
library(gtsummary)
library(flextable)
library(car)
library(ResourceSelection)
library(pROC)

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

# Sex: Female reference; smoking: No reference. Model event: High BP.
# High BP: SBP >=140 OR DBP >=90 mmHg (screening classification).
# The BMI group below 25 includes underweight.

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

table(mydata$BP)
contrasts(mydata$BP)

# Use a common analysis sample to compare unadjusted and adjusted results.
dat <- mydata |> drop_na(BP, Age, Sex, Smoking, BMI_status, FBS)
nrow(dat)
table(dat$BP)

# 3. Simple logistic regression ----

slr1 <- glm(BP ~ Age, data = dat, family = binomial)
summary(slr1)
exp(coef(slr1))
exp(confint(slr1))

slr2 <- glm(BP ~ Sex, data = dat, family = binomial)
slr3 <- glm(BP ~ Smoking, data = dat, family = binomial)
slr4 <- glm(BP ~ BMI_status, data = dat, family = binomial)
slr5 <- glm(BP ~ FBS, data = dat, family = binomial)

summary(slr4)
exp(coef(slr4))

slr_tbl <- tbl_uvregression(
  dat, y = BP, method = glm,
  method.args = list(family = binomial), exponentiate = TRUE,
  include = c(Age, Sex, Smoking, BMI_status, FBS),
  pvalue_fun = style_p,
  label = list(Age ~ "Age (years)", Sex ~ "Sex", Smoking ~ "Smoking",
               BMI_status ~ "BMI status", FBS ~ "Fasting blood glucose (mmol/L)")
) |>
  add_global_p(include = BMI_status, keep = TRUE, type = "II") |>
  bold_labels()

slr_tbl

# 4. Multivariable logistic regression ----

mlr <- glm(BP ~ Age + Sex + Smoking + BMI_status + FBS,
           data = dat, family = binomial)
summary(mlr)
mlr$converged
head(predict(mlr, type = "response"))
# Predicted probabilities are not the regression coefficients or odds ratios.

mlr_tbl <- tbl_regression(mlr, exponentiate = TRUE, pvalue_fun = style_p,
  label = list(Age ~ "Age (years)", Sex ~ "Sex", Smoking ~ "Smoking",
               BMI_status ~ "BMI status", FBS ~ "Fasting blood glucose (mmol/L)")) |>
  add_global_p(include = BMI_status, keep = TRUE, type = "II") |>
  bold_labels()
mlr_tbl

# 5. Assumptions, diagnostics and model performance ----

# Binary logistic regression does not assume normality, homoscedasticity
# or linearity of the outcome.
# Independence is assessed from the study design, not a model test.
# Check the distribution of events in categorical predictors.
with(dat, table(BP, BMI_status))
with(dat, table(BP, Smoking))
# Linearity of continuous predictors in the logit (Age and FBS > 0).
mlr_linearity <- glm(
  BP ~ Age + I(Age * log(Age)) + Sex + Smoking + BMI_status +
    FBS + I(FBS * log(FBS)),
  data = dat, family = binomial
)
summary(mlr_linearity)
anova(mlr, mlr_linearity, test = "Chisq")

# Multicollinearity and influential observations.
vif(mlr)
summary(influence.measures(mlr))

# Model fit: a large p-value does not prove good calibration.
BP_numeric <- ifelse(dat$BP == "High", 1, 0)
hoslem.test(BP_numeric, fitted(mlr))

# Apparent discrimination, assessed on the development data.
roc_obj <- roc(BP_numeric, fitted(mlr), levels = c(0, 1), direction = "<")
plot(roc_obj)
auc(roc_obj)
ci.auc(roc_obj)

png("output/figures/figure_01_roc.png", width = 1800, height = 1400, res = 250)
plot(roc_obj, main = "ROC curve: adjusted logistic regression")
dev.off()

# 6. Present and interpret findings ----

tab1 <- tbl_merge(list(slr_tbl, mlr_tbl),
                  tab_spanner = c("**Unadjusted**", "**Adjusted**")) |>
  modify_caption("Table 1. Factors associated with high blood pressure.")
tab1

tab1 |> as_flex_table() |> save_as_docx(path = "output/tables/table_01_logistic.docx")

# Reporting exercise:
# 1. Interpret the unadjusted OR for age and its 95% CI.
# 2. Compare the crude and adjusted ORs for BMI status and smoking.
# 3. Interpret the model diagnostics and apparent AUC.
# 4. Explain why the adjusted OR is not a risk ratio.
# 5. Discuss what further evidence is needed before applying the model elsewhere.

# 7. Extension: multinomial and ordinal logistic regression ----
# Run after the core practical, if time permits.

url3 <- "https://raw.githubusercontent.com/profjamal/biostatistics/main/data/mydata3.csv"
mydata3 <- read.csv(if (file.exists("data/mydata3.csv")) "data/mydata3.csv"
  else if (file.exists("../../../data/mydata3.csv")) "../../../data/mydata3.csv"
  else url3)
mydata3 <- mydata3 |>
  mutate(
    BPstatus = factor(BPstatus, levels = c("Normal", "Pre-hypertension", "Hypertension")),
    Sex = factor(Sex, levels = c("Female", "Male")),
    Smoking = factor(Smoking, levels = c("No", "Yes")),
    BMI_status = factor(BMI_status, levels = c("Normal", "Overweight", "Obese"))
  )
table(mydata3$BPstatus)
with(mydata3, table(BPstatus, BMI_status))
mlr_multi <- nnet::multinom(BPstatus ~ Age + Sex + Smoking + BMI_status + FBS,
                            data = mydata3, trace = FALSE)
summary(mlr_multi)
exp(coef(mlr_multi))
# Sparse cells and extreme estimates may indicate separation or instability.
# Do not interpret extreme ORs as reliable estimates.

mydata3$BPstatus <- ordered(mydata3$BPstatus)
ordinal_model <- MASS::polr(BPstatus ~ Age + Sex + Smoking + BMI_status + FBS,
                            data = mydata3, Hess = TRUE)
summary(ordinal_model)
exp(coef(ordinal_model))
# Ordinal logistic regression requires the proportional odds assumption.
# Further diagnostics are necessary before reporting this extension.
