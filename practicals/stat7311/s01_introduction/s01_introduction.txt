# MPH Practical - Introduction to R

# 1. RStudio: create a project and save this script inside it.
# Run: Ctrl+Enter (Windows), Cmd+Return (Mac). Save: Ctrl+S or Cmd+S.
getwd()
# setwd("the link to your working directory")
dir.create("data", showWarnings = FALSE)
dir.create("output", showWarnings = FALSE)

# 2. Calculations and objects
2 + 3
10 / 4
2^3
(2 + 3) * 4

wt <- 72
ht <- 1.68
bmi <- wt / ht^2
bmi
round(bmi, 1)

name <- "Aminah"
class(wt)
class(name)

# 3. Vectors and functions
age <- c(25, 30, 35, 40, 45, 50)
age
age[1]
age[2:4]
length(age)
mean(age)
sd(age)
age >= 40
age[age >= 40]
# Help: type ?mean in the Console.

# 4. Create a data frame: fictional data; wt in kg, ht in metres.
dat <- data.frame(
  id = c(1, 2, 3, 4, 5, 6),
  age = c(25, 30, 35, 40, 45, 50),
  sex = c("Female", "Male", "Female", "Male", "Female", "Male"),
  wt = c(54, 78, 65, 96, 70, 75),
  ht = c(1.58, 1.72, 1.60, 1.75, 1.62, 1.70),
  sbp = c(112, 125, 118, 140, 132, 145),
  dbp = c(72, 80, 92, 88, 85, 94)
)
dat
str(dat)
nrow(dat)
names(dat)
dat$age
dat[1, ]

# 5. Factors: change alphabetical order to Male first.
dat$sex <- factor(dat$sex)
levels(dat$sex)
dat$sex <- factor(dat$sex, levels = c("Male", "Female"))
table(dat$sex)

# 6. BMI and BP status
# Teaching groups: BMI below 25, 25 to <30, and 30 or above.
dat$bmi <- dat$wt / dat$ht^2
dat$bmi_status <- ifelse(dat$bmi < 25, "Normal",
                  ifelse(dat$bmi < 30, "Overweight", "Obesity"))
dat$bmi_status <- factor(dat$bmi_status,
                         levels = c("Normal", "Overweight", "Obesity"))
table(dat$bmi_status)

# | means OR. BP labels are for this screening exercise.
dat$bp_cat <- ifelse(dat$sbp >= 140 | dat$dbp >= 90, "High", "Normal")
dat$bp_cat <- factor(dat$bp_cat, levels = c("Normal", "High"))
dat[, c("sbp", "dbp", "bp_cat")]

# 7. Describe and save data
mean(dat$age)
sd(dat$age)
median(dat$age)
range(dat$age)
table(dat$bp_cat)
summary(dat)
write.csv(dat, "data/practice.csv", row.names = FALSE)

# 8. Introduce pipes: calculate BMI, then categorise it.
# Install once: install.packages(c("tidyverse", "gtsummary", "writexl"))
library(tidyverse)
library(gtsummary)
library(writexl)

# |> passes data to the next step; mutate() creates columns.
dat <- dat |>
  mutate(
    bmi = wt / ht^2,
    bmi_status = ifelse(bmi < 25, "Normal",
                  ifelse(bmi < 30, "Overweight", "Obesity")),
    bmi_status = factor(bmi_status,
                        levels = c("Normal", "Overweight", "Obesity"))
  )

# 9. Read local data or download from GitHub.
url <- "https://raw.githubusercontent.com/profjamal/biostatistics/main/data/healthstatus.csv"
dat2 <- read.csv(if (file.exists("data/healthstatus.csv")) "data/healthstatus.csv"
  else if (file.exists("../../../data/healthstatus.csv")) "../../../data/healthstatus.csv"
  else url)
head(dat2)
str(dat2)
write.csv(dat2, "data/healthstatus.csv", row.names = FALSE)
# Next time, read the local copy: dat2 <- read.csv("data/healthstatus.csv")

# GitHub height is in cm; convert to metres for BMI.
dat2 <- dat2 |>
  mutate(
    sex = factor(sex, levels = c("Male", "Female")),
    bmi = wt / (ht / 100)^2,
    bmi_status = ifelse(bmi < 25, "Normal",
                  ifelse(bmi < 30, "Overweight", "Obesity")),
    bmi_status = factor(bmi_status,
                        levels = c("Normal", "Overweight", "Obesity")),
    bp_cat = ifelse(sbp >= 140 | dbp >= 90, "High", "Normal"),
    bp_cat = factor(bp_cat, levels = c("Normal", "High"))
  )

# 10. Create a table, then save it to Excel.
tab <- dat2 |>
  select(age, sex, bmi, bmi_status, sbp, dbp, bp_cat) |>
  tbl_summary(statistic = all_continuous() ~ "{mean} ({sd})")
tab

tab |>
  as_tibble() |>
  write_xlsx("output/table_01_baseline.xlsx")

# Second table: describe by sex.
tab2 <- dat2 |>
  select(age, sex, bmi, bmi_status, sbp, dbp, bp_cat) |>
  tbl_summary(by = sex, statistic = all_continuous() ~ "{mean} ({sd})")
tab2

tab2 |>
  as_tibble() |>
  write_xlsx("output/table_02_by_sex.xlsx")

# 11. Simple plots
hist(dat2$age, main = "Age distribution", xlab = "Age (years)")
barplot(table(dat2$sex), main = "Participants by sex", ylab = "Number")
plot(dat2$age, dat2$sbp, xlab = "Age (years)", ylab = "SBP (mmHg)")

# 12. Save each plot as PNG.
png("output/figure_01_age.png", width = 1800, height = 1200, res = 300)
hist(dat2$age, main = "Age distribution", xlab = "Age (years)")
dev.off()

png("output/figure_02_sex.png", width = 1800, height = 1200, res = 300)
barplot(table(dat2$sex), main = "Participants by sex", ylab = "Number")
dev.off()

png("output/figure_03_age_sbp.png", width = 1800, height = 1200, res = 300)
plot(dat2$age, dat2$sbp, xlab = "Age (years)", ylab = "SBP (mmHg)")
dev.off()

# Save the script. Restart R and rerun it from the same project.




