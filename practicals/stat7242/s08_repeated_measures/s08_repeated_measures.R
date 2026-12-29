# STAT7242 Session 08: Repeated measures ANOVA (CLO2 and CLO3)
# Biostatistics with R: Repeated Measures ANOVA
# Install once: tidyverse, ez.

# 1. Set up ----

library(tidyverse)
library(ez)

theme_set(theme_classic(base_size = 12))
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

mydata <- mydata |>
  mutate(
    ID = factor(ID),
    Intervention = factor(Intervention, levels = c(0, 1),
                          labels = c("Diet Only", "Diet + Exercise"))
  )

# Objective: compare fasting blood glucose trajectories in two intervention
# groups, measured at baseline, six months and twelve months.
# Classical repeated measures ANOVA requires complete observations for each ID.
dat <- mydata |> drop_na(ID, Intervention, FBS, FBS2, FBS3)
nrow(mydata)
nrow(dat)
stopifnot(!anyDuplicated(dat$ID))
table(dat$Intervention)

# 3. Explore the repeated measurements ----

boxplot(dat$FBS, dat$FBS2, dat$FBS3,
        names = c("Baseline", "Six months", "Twelve months"),
        ylab = "Fasting blood glucose (mmol/L)")

# Paired tests illustrate comparisons of two occasions.
# Repeatedly testing pairs is not a substitute for the omnibus model.
t.test(dat$FBS2, dat$FBS, paired = TRUE)
t.test(dat$FBS3, dat$FBS2, paired = TRUE)

# 4. Reshape wide data to long format ----

fbs_long <- dat |>
  select(ID, Intervention, FBS, FBS2, FBS3) |>
  pivot_longer(c(FBS, FBS2, FBS3), names_to = "Time", values_to = "FBS_value") |>
  mutate(
    Time = factor(Time, levels = c("FBS", "FBS2", "FBS3"),
                  labels = c("Baseline", "Six months", "Twelve months"))
  )

glimpse(fbs_long)
table(fbs_long$Time, fbs_long$Intervention)

# 5. Describe trajectories and assess assumptions ----

descriptive <- fbs_long |>
  group_by(Time, Intervention) |>
  summarise(n = n(), mean = mean(FBS_value), sd = sd(FBS_value),
            .groups = "drop")
descriptive
write.csv(descriptive, "output/tables/table_01_fbs_descriptive.csv", row.names = FALSE)

p1 <- ggplot(fbs_long, aes(Time, FBS_value, colour = Intervention)) +
  geom_boxplot() +
  labs(x = "Time", y = "Fasting blood glucose (mmol/L)", colour = "Intervention")
p1

# Examine within-person difference distributions within each group.
diff_long <- dat |>
  transmute(Intervention, change_06 = FBS2 - FBS,
            change_12 = FBS3 - FBS, change_06_12 = FBS3 - FBS2) |>
  pivot_longer(starts_with("change"), names_to = "Comparison", values_to = "Change")

p2 <- ggplot(diff_long, aes(sample = Change)) +
  stat_qq() + stat_qq_line() +
  facet_grid(Intervention ~ Comparison, scales = "free") +
  labs(x = "Theoretical quantile", y = "Observed quantile")
p2
ggsave("output/figures/figure_01_change_qq.png", p2, width = 9, height = 5, dpi = 300)

# Independence of different participants depends on the design.
# Sphericity concerns variances of pairwise within-person differences.

# 6. Mixed repeated measures ANOVA ----

# Within-subject factor: Time. Between-subject factor: Intervention.
model <- ezANOVA(
  data = fbs_long, dv = FBS_value, wid = ID,
  within = Time, between = Intervention,
  detailed = TRUE, type = 3
)
model$ANOVA
model[["Mauchly's Test for Sphericity"]]
model[["Sphericity Corrections"]]

# Interpret Time, Intervention and their interaction.
# If sphericity is questionable, use Greenhouse-Geisser corrections for
# effects involving Time, rather than their uncorrected p-values.
write.csv(model$ANOVA, "output/tables/table_02_anova.csv", row.names = FALSE)
write.csv(model[["Mauchly's Test for Sphericity"]],
          "output/tables/table_03_mauchly.csv", row.names = FALSE)
write.csv(model[["Sphericity Corrections"]],
          "output/tables/table_04_sphericity_corrections.csv", row.names = FALSE)

# 7. Visualise and interpret the interaction ----

p3 <- ggplot(descriptive, aes(Time, mean, colour = Intervention, group = Intervention)) +
  geom_point(size = 3) +
  geom_line(linewidth = 1) +
  labs(x = "Time", y = "Mean fasting blood glucose (mmol/L)", colour = "Intervention")
p3
ggsave("output/figures/figure_02_fbs_trajectory.png", p3, width = 7, height = 5, dpi = 300)

# Nonparallel profiles suggest different trajectories; use the interaction
# test, not the plot alone, to assess the evidence.
# A nonsignificant interaction does not establish equivalent effects.

# 8. Extension: planned change-score comparisons ----
# Compare mean change from baseline between groups at six and twelve months.
# These are specific contrasts, not replacements for the omnibus model.

dat <- dat |> mutate(change_06 = FBS2 - FBS, change_12 = FBS3 - FBS)
test06 <- t.test(change_06 ~ Intervention, data = dat)
test12 <- t.test(change_12 ~ Intervention, data = dat)
test06
test12
p.adjust(c(test06$p.value, test12$p.value), method = "holm")
# Individual t-test CIs are not multiplicity adjusted.

# For missing repeated measurements, consider a linear mixed model rather
# than assuming that dropping incomplete participants is harmless.
