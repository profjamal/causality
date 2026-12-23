# STAT 8311 | S00: Revision of R for Statistical Analysis
# Main analysis: describe the sample, compare characteristics by BP status, and answer the question.
# Descriptive tables are required; other presentation tables are optional.


# THE PROBLEM ----

# The Health Status survey records blood pressure and participant characteristics.


# QUESTION AND CAUSAL STRUCTURE ----

# 1. State the question using PECO-T ----
# Question: Which characteristics are associated with high BP in this sample?
# Compare age, sex, exercise, smoking and BMI status by BP status.
# PECO-T describes this cross-sectional association question.
# P: Health Status survey participants.
# E: Age, sex, exercise, smoking and BMI status.
# C: The reference category for each characteristic, or a one-year age difference.
# O: High BP (SBP >= 140 or DBP >= 90 mmHg).
# T: The survey visit; no follow-up.
#
# Describe the Health Status sample, then compare characteristics by BP status.
# Use mean (SD) for roughly symmetric continuous data and n (%) for categories.



# ANALYSIS PLAN ----

# Describe the sample, then compare characteristics by blood-pressure status.
# Variables: age, sex, exercise, smoking, BMI and blood pressure.


# SETUP ----


# Setup 1. Set the working directory and create folders ----

# Edit and run this line for your own practical folder:
# setwd("~/STAT8311/S00 Revision")

getwd()
dir.create("data")
dir.create("output")
dir.create("output/tables")
dir.create("output/figures")


# Setup 2. Install and load packages ----

# Install once if needed:
# install.packages(c("dplyr", "labelled", "ggplot2", "gtsummary", "flextable"))

library(dplyr)
library(labelled)
library(ggplot2)
library(gtsummary)
library(flextable)


# Setup 3. Import the raw data: dat_ori ----

url <- "https://raw.githubusercontent.com/profjamal/biostatistics/main/healthstatus.csv"

dat_ori <- read.csv(url)

# Offline: replace the line above with dat_ori <- read.csv("data/healthstatus.csv")

# Setup 4. Select and rename variables: dat ----

dat <- dat_ori %>%
  select(id, age, sex, ex = exercise, smk = smoking,
         weight_kg = wt, height_cm = ht, sbp, dbp)


# Setup 5. Set variable labels, values and factor levels: dat ----

dat <- dat %>%
  mutate(
    sex = factor(sex, levels = c("Male", "Female")),
    ex = factor(ex, levels = c("Low", "Moderate", "High")),
    smk = factor(smk, levels = c("No", "Yes"),
                 labels = c("Non-smoker", "Smoker")),
    bmi = weight_kg / (height_cm / 100)^2,
    bmi_status = ifelse(bmi < 25, "<25",
                        ifelse(bmi < 30, "25 to <30", "30 or above")),
    bmi_status = factor(bmi_status, levels = c("<25", "25 to <30", "30 or above")),
    bp = factor(if_else(sbp >= 140 | dbp >= 90, "High", "Not high"),
                levels = c("Not high", "High"))
  )

var_label(dat) <- list(
  id = "Participant ID",
  weight_kg = "Weight (kg)",
  height_cm = "Height (cm)",
  age = "Age (years)",
  sex = "Sex",
  ex = "Exercise level",
  smk = "Smoking status",
  bmi = "BMI (kg/m²)",
  bmi_status = "BMI status (kg/m²)",
  bp = "BP status",
  sbp = "Systolic BP (mmHg)",
  dbp = "Diastolic BP (mmHg)"
)

# BP status is a screening category.

head(dat, 10)


# ANALYSIS ----


# 1. Describe the data ----

# Check the age distribution and describe the sample before comparing BP groups.
# Use a t-test for age and Fisher's exact test for categorical variables.


# 1a. Check the shape of age before choosing a summary ----

# The line is a normal curve with the same mean and SD as the observed ages.

p_age <- ggplot(dat, aes(age)) +
  geom_histogram(aes(y = after_stat(density)), binwidth = 5,
                 fill = "steelblue", colour = "white") +
  stat_function(fun = dnorm,
                args = list(mean = mean(dat$age, na.rm = TRUE),
                            sd = sd(dat$age, na.rm = TRUE))) +
  labs(x = "Age (years)", y = "Density") +
  theme_minimal()

p_age

# Look for symmetry and long tails. Use mean (SD) if roughly symmetric;
# for clearly skewed data, use median (Q1, Q3).


# 1b. Describe the sample using gtsummary ----

# For the supplied data, use mean (SD) for age, BMI and BP readings.
# Categorical variables use counts and percentages: n (%).

tab <- dat %>%
  tbl_summary(
    include = c(age, sex, ex, smk, bmi, bmi_status, sbp, dbp, bp),
    statistic = list(all_continuous() ~ "{mean} ({sd})",
                     all_categorical() ~ "{n} ({p}%)")
  )

tab


# 2. Compare and interpret the BP groups ----


# 2a. Compare systolic BP across exercise groups ----

p_sbp <- ggplot(dat, aes(ex, sbp)) +
  geom_boxplot(fill = "lightblue") +
  labs(x = "Exercise level", y = "Systolic BP (mmHg)") +
  theme_minimal()

p_sbp

# 2b. Compare characteristics by BP status ----

# Objective: examine how age, sex, exercise, smoking and BMI status
# are each associated with high BP status.
# SBP and DBP define BP status, so leave them out of this comparison.

tab_bp <- dat %>%
  tbl_summary(
    by = bp,
    include = c(age, sex, ex, smk, bmi_status),
    statistic = all_continuous() ~ "{mean} ({sd})"
  ) %>%
  add_p(test = list(age ~ "t.test", all_categorical() ~ "fisher.test"))

tab_bp

# Compare the two BP columns. These are unadjusted associations.

# Read group differences and p-values together, not p-values alone.
# A non-significant result does not establish equal groups.


# REPORTING ----


# 1. Report the methods and results ----

# Methods: Describe participants, BP/BMI definitions, summaries and tests.
# Results: N = __; high BP = __ (__%). Describe the main group differences.


# 2. Answer the opening question ----

# Conclusion (answer the question): High BP was associated with __ in this sample.
# For __, the comparison was uncertain. These unadjusted, cross-sectional
# comparisons do not establish which characteristics cause high BP.


# 3. Save tables and figures ----

# Convert the tables for Word. The path gives the folder and filename.

ft1 <- as_flex_table(tab)

save_as_docx("Participant characteristics" = ft1,
             path = "output/tables/revision_tables.docx")

# Save the bivariable table after viewing it in RStudio.

ft_bp <- as_flex_table(tab_bp)

save_as_docx("Characteristics by blood pressure status" = ft_bp,
             path = "output/tables/revision_bp_bivariable.docx")

ggsave("output/figures/age.png", p_age, width = 6, height = 4, dpi = 300)

ggsave("output/figures/sbp_exercise.png", p_sbp, width = 6, height = 4, dpi = 300)

write.csv(dat, "data/health_clean.csv", row.names = FALSE)

# In RStudio's Files pane, open output > tables or output > figures.


# END OF MAIN PRACTICAL

# OPTIONAL EXTRAS
# Skip all sections below without affecting the analysis or descriptive tables.


# OPTIONAL: additional simple plots

p_ex <- ggplot(dat, aes(ex)) +
  geom_bar(fill = "steelblue") +
  labs(x = "Exercise level", y = "Count") +
  theme_minimal()

p_ex

p_age_sbp <- ggplot(dat, aes(age, sbp)) +
  geom_point() +
  labs(x = "Age (years)", y = "Systolic BP (mmHg)") +
  theme_minimal()

p_age_sbp

ggsave("output/figures/exercise.png", p_ex, width = 6, height = 4, dpi = 300)

ggsave("output/figures/age_sbp.png", p_age_sbp, width = 6, height = 4, dpi = 300)


# OPTIONAL: a DAG for a future causal study

# Install once if needed: install.packages(c("dagitty", "ggdag"))

library(dagitty)
library(ggdag)

# Illustrate a causal question with a DAG

# Illustrative structure for an exercise-BP causal question in a future study.
# C represents age and sex, possible common causes of exercise and BP.
# This cross-sectional revision reports unadjusted associations, not causal effects.

dag <- dagitty('dag {
  ex [exposure, pos="0,0"]
  bp [outcome, pos="4,0"]
  C [pos="2,2"]
  C -> ex
  C -> bp
  ex -> bp
}')

plot(dag)

adjustmentSets(dag)

# The suggested set is C under this simplified structure.
# We do not fit an adjusted causal model in this revision.


p_dag <- ggdag(dag, node = FALSE, text = FALSE) +
  geom_dag_label(aes(label = name), fill = "white", size = 4) +
  theme_dag() +
  scale_x_continuous(expand = expansion(mult = 0.25)) +
  scale_y_continuous(expand = expansion(mult = 0.15))

ggsave("output/figures/revision_dag.png", p_dag, width = 7, height = 5, dpi = 300)
