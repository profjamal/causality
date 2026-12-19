# Confounding and adjustment
# Main analysis: fit crude and adjusted models, read their ORs and CIs, and answer the question.
# Descriptive tables are required; other presentation tables are optional.


# SETUP ----


# Setup 1. Set the working directory and create folders ----

# Create an analysis folder and save this R file there.
# Edit and run the working-directory command:
# setwd("~/confounding-analysis")

getwd()
dir.create("data")
dir.create("output")
dir.create("output/tables")
dir.create("output/figures")


# Setup 2. Install and load packages ----

# Install once if needed:
# install.packages(c("dplyr", "labelled", "dagitty", "ggdag", "ggplot2",
#                    "gtsummary", "flextable"))

library(dplyr)
library(labelled)
library(dagitty)
library(ggdag)
library(ggplot2)
library(gtsummary)
library(flextable)


# Setup 3. Import the raw data: dat_ori ----

url <- paste0("https://raw.githubusercontent.com/profjamal/causality/main/",
              "data/smoking_cohort_demo.csv")

dat_ori <- read.csv(url)

# Offline alternative: dat_ori <- read.csv("data/smoking_cohort.csv")



# Setup 4. Select and rename variables: dat ----

# Use the complete cancer outcome for this adjustment example.

dat <- dat_ori %>%
  select(stop_smoke = cessation, lung_ca = lung_cancer_complete,
         age, sex, pack_yr, income_pc)


# Setup 5. Set variable labels, values and factor levels: dat ----

dat <- dat %>%
  mutate(
    stop_smoke = factor(stop_smoke, levels = c(0, 1),
                        labels = c("Continued smoking", "Stopped smoking")),
    lung_ca = factor(lung_ca, levels = c(0, 1), labels = c("No", "Yes")),
    sex = factor(sex, levels = c("female", "male"), labels = c("Female", "Male"))
  )

var_label(dat) <- list(
  stop_smoke = "Baseline smoking status",
  lung_ca = "Later lung cancer",
  age = "Age (years)",
  sex = "Sex",
  pack_yr = "Baseline pack-years",
  income_pc = "Annual income (RM per person)"
)

head(dat, 10)

nrow(dat)


# CAUSAL THINKING ----


# 1. State the causal question using PICO-T ----

# Among people aged 30-65 with a smoking history, would baseline cessation,
# compared with continued smoking, reduce lung cancer after year 1 through year 20?
# P: People aged 30-65 with a smoking history in the cohort.
# I/E: Baseline cessation (seven-day abstinence at the baseline visit).
# C: Continued smoking at baseline.
# O: Lung cancer.
# T: After year 1 through year 20.
# Cessation is an observed exposure, not a randomly assigned programme.


# 2. DAG, adjustment and analysis plan ----

# X = stop_smoke; Y = lung_ca; C = age, sex, pack_yr and income_pc.

# Path of interest: stop_smoke -> lung_ca
# Backdoor paths: stop_smoke <- age -> lung_ca
#                 stop_smoke <- sex -> lung_ca
#                 stop_smoke <- pack_yr -> lung_ca
#                 stop_smoke <- income_pc -> lung_ca
# Adjust for the four baseline factors to block these proposed paths.
# This is a working causal structure, not proof that all causes are measured.

# Plan: describe the cohort, fit a crude model, then fit an adjusted model
# using the same participants. Present ORs and CIs, and answer the question.


# Draw the DAG and confirm adjustment ----

dag <- dagitty('dag {
  stop_smoke [exposure, pos="-3,0"]
  lung_ca [outcome, pos="3,0"]
  age [pos="-1,2"]
  sex [pos="1,2"]
  pack_yr [pos="-1,-2"]
  income_pc [pos="1,-2"]
  age -> stop_smoke
  age -> lung_ca
  sex -> stop_smoke
  sex -> lung_ca
  pack_yr -> stop_smoke
  pack_yr -> lung_ca
  income_pc -> stop_smoke
  income_pc -> lung_ca
  stop_smoke -> lung_ca
}')

plot(dag)

adjustmentSets(dag)

# Under this DAG, the set is age, sex, pack_yr and income_pc.
# Omitting one leaves its backdoor path open in this specified structure.


# ANALYSIS ----


# 1. Describe the data ----


# 1a. Compare cancer outcomes within each smoking group ----

table(dat$stop_smoke, dat$lung_ca)

round(100 * prop.table(table(dat$stop_smoke, dat$lung_ca), 1), 1)

# Read the Yes column: the percentage with cancer in each smoking group.
# These are unadjusted comparisons.


# 1b. Present baseline characteristics ----

# Use mean (SD) for age and pack-years, and median (Q1, Q3) for skewed income.

desc <- dat %>%
  tbl_summary(
    by = stop_smoke, include = c(age, sex, pack_yr, income_pc),
    statistic = list(all_continuous() ~ "{mean} ({sd})",
                     income_pc ~ "{median} ({p25}, {p75})")
  ) %>%
  modify_caption("Baseline characteristics by smoking status")

desc

# Baseline differences describe the groups. Use the DAG to choose adjustment,
# rather than selecting variables using table p-values.


# 2. Fit and interpret the two models ----

# Read the cessation row in each console output: OR and 95% CI.

# 2a. Fit the crude model ----

fit0 <- glm(lung_ca ~ stop_smoke,
            family = binomial(), data = dat)

exp(cbind(OR = coef(fit0), confint(fit0)))

# exp() converts log-odds coefficients and their CI limits to odds ratios.
# OR < 1 means lower cancer odds in the stopped-smoking group.


# 2b. Fit the adjusted model ----

fit1 <- glm(lung_ca ~ stop_smoke + age + sex + pack_yr + income_pc,
            family = binomial(), data = dat)

exp(cbind(OR = coef(fit1), confint(fit1)))

# Income is per RM1; the optional regression table retains extra decimals.
# Covariate ORs are model associations, not separate causal effects.

# Read the cessation row among people with the same modelled baseline factors.
# CI excludes 1: evidence of an association under the fitted model.
# CI includes 1: uncertainty remains; it is not proof of no effect.


# REPORTING ----


# 1. Report the methods and results ----

# Methods: A working DAG guided adjustment for baseline age, sex, pack-years
# and annual income per person. Crude and adjusted logistic regression
# compared the same participants. Report ORs with 95% CIs.
# Results: Crude OR = __ (95% CI __ to __); adjusted OR = __ (95% CI __ to __).


# 2. Answer the opening question ----

# Conclusion: After baseline adjustment, cessation was associated with __
# lung-cancer odds compared with continued smoking over the stated period.


# 3. Save the displayed tables and DAG ----

# Save Table 1 here. Model-results tables and their exports are optional below.

save_as_docx(as_flex_table(desc),
             path = "output/tables/confounding_descriptive.docx")

p_dag <- ggdag(dag, node = FALSE, text = FALSE) +
  geom_dag_label(aes(label = name), fill = "white", size = 4) +
  theme_dag() +
  scale_x_continuous(expand = expansion(mult = 0.2)) +
  scale_y_continuous(expand = expansion(mult = 0.15))

ggsave("output/figures/confounding_dag.png", p_dag,
       width = 7, height = 5, dpi = 300)


# END OF MAIN PRACTICAL

# OPTIONAL EXTRAS
# Skip all sections below without affecting the analysis or descriptive tables.


# OPTIONAL: regression tables and a compact comparison

# These tables format the fitted models; they are not required to read the estimates.

t0 <- tbl_regression(fit0, exponentiate = TRUE,
                     include = stop_smoke, show_single_row = stop_smoke) %>%
  modify_caption("Stopped versus continued smoking: crude model")

t0

tab_adj <- tbl_regression(fit1, exponentiate = TRUE) %>%
  modify_fmt_fun(c(estimate, conf.low, conf.high) ~ label_style_number(digits = 6),
                 rows = variable == "income_pc") %>%
  modify_caption("Adjusted lung-cancer model: all predictors")

tab_adj

save_as_docx("Baseline characteristics" = as_flex_table(desc),
             "Crude model" = as_flex_table(t0),
             "Adjusted model" = as_flex_table(tab_adj),
             path = "output/tables/confounding_results.docx")

# Format the existing crude and adjusted estimates ----

# Select cessation for this compact comparison; the full model is shown above.

t1 <- tbl_regression(fit1, exponentiate = TRUE,
                     include = stop_smoke, show_single_row = stop_smoke)

tab <- tbl_merge(list(t0, t1), tab_spanner = c("**Crude**", "**Adjusted**")) %>%
  modify_header(label = "**Exposure**") %>%
  modify_caption("Cessation versus continued smoking: crude and adjusted models")

tab

save_as_docx(as_flex_table(tab),
             path = "output/tables/confounding_comparison.docx")


# OPTIONAL: view previous smoking history

# View previous smoking history in both groups ----

p1 <- ggplot(dat, aes(x = stop_smoke, y = pack_yr)) +
  geom_boxplot(fill = "lightblue") +
  labs(x = "Baseline smoking status", y = "Previous pack-years") +
  theme_minimal()

p1

# Similar or overlapping boxes do not establish that confounding is absent.


ggsave("output/figures/confounding_pack_years.png", p1,
       width = 6, height = 4, dpi = 300)
