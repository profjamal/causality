# STAT 8311 | Session 7: Mediation
# Main analysis: fit the mediator model, fit the outcome model, mediate(), then interpret summary(med).
# Descriptive tables are required; other presentation tables are optional.


# SETUP ----


# Setup 1. Set the working directory and create folders ----

# Edit and run this line for your own practical folder:
# setwd("~/STAT8311/S07 Mediation")

getwd()
dir.create("data")
dir.create("output")
dir.create("output/tables")
dir.create("output/figures")


# Setup 2. Install and load packages ----

# Install once if needed:
# install.packages(c("dplyr", "labelled", "dagitty", "ggdag", "ggplot2", "mediation", "gtsummary", "flextable"))

library(dplyr)
library(labelled)
library(dagitty)
library(mediation)
library(gtsummary)
library(flextable)
library(ggdag)
library(ggplot2)


# Setup 3. Import the raw data: dat_ori ----

url <- paste0("https://raw.githubusercontent.com/profjamal/causality/main/",
              "data/smoking_cohort_demo.csv")

dat_ori <- read.csv(url)

# If data already in the folder: dat_ori <- read.csv("data/smoking_cohort.csv")

# Setup 4. Select and rename variables: dat ----

# Use the complete cancer outcome to focus on mediation.

dat <- dat_ori %>%
  dplyr::select(stop_smoke = cessation,
                abstinent = sustained_abstinence,
                lung_ca = lung_cancer_complete,
                asbestos = asbestos_exposure,
                age, pack_yr, income_pc, clinic = clinic_id)


# Setup 5. Set variable labels, values and factor levels: dat ----

dat <- dat %>%
  mutate(
    stop_smoke = factor(stop_smoke, levels = c(0, 1),
                        labels = c("Continued smoking", "Stopped smoking")),
    lung_ca = factor(lung_ca, levels = c(0, 1), labels = c("No", "Yes")),
    asbestos = factor(asbestos, levels = c(0, 1), labels = c("No", "Yes")),
    abstinent = factor(abstinent, levels = c(0, 1), labels = c("No", "Yes"))
  )

var_label(dat) <- list(
  stop_smoke = "Baseline smoking status",
  abstinent = "Sustained abstinence (months 2–12)",
  lung_ca = "Later lung cancer",
  asbestos = "Previous asbestos exposure",
  age = "Age (years)",
  pack_yr = "Baseline pack-years",
  income_pc = "Annual income (RM per person)"
)

head(dat, 10)


# CAUSAL THINKING ----


# 1. State the causal question using PICO-T ----

# Causal question: Among people aged 30–65 with a smoking history in the teaching clinic
# cohort, would baseline cessation, compared with continued smoking, reduce lung cancer
# after year 1 through year 20; how much of that effect operates through sustained
# abstinence during months 2–12?
# PICO-T (I/E is the exposure; no cessation programme is assigned).
# P: People aged 30–65 with a smoking history in the teaching clinic cohort.
# I/E: Baseline cessation (seven-day abstinence at the baseline visit).
# C: Continued smoking at baseline.
# O: Lung cancer.
# T: Cancer after year 1 through year 20.
# Mediator: sustained abstinence during months 2–12; month 1 is a grace period.
#
# Mediation separates total, indirect and direct effects under causal assumptions.


# 2. DAG, adjustment and analysis plan ----

# Fit TWO logistic models using the SAME participants:
# Model 1: cessation and baseline factors predict sustained abstinence.
# Model 2: cessation, abstinence and baseline factors predict cancer.
# Then combine their predictions to estimate indirect, direct and total effects.
# Does stopping smoking at baseline reduce later lung cancer risk
# through sustained abstinence during months 2–12?
# X = stop_smoke; M = abstinent; Y = lung_ca.
# C = age, baseline pack-years, income and prior asbestos exposure.
# C is display shorthand; all named variables remain in the models.
# Use individual nodes to check which members need adjustment.

dag <- dagitty('dag {
  stop_smoke [exposure, pos="0,0"]
  abstinent [pos="2,-1"]
  lung_ca [outcome, pos="4,0"]
  C [pos="2,2"]
  stop_smoke -> abstinent -> lung_ca
  stop_smoke -> lung_ca
  C -> stop_smoke
  C -> abstinent
  C -> lung_ca
}')

plot(dag)

adjustmentSets(dag)  # Total effect: adjust for C.


# ANALYSIS ----


# 1. Describe the data ----


# Mean (SD) for age and pack-years; median (Q1, Q3) for skewed income.

tab <- dat %>%
  tbl_summary(
    by = stop_smoke,
    include = c(age, pack_yr, income_pc, asbestos, abstinent, lung_ca),
    statistic = list(all_continuous() ~ "{mean} ({sd})",
                     income_pc ~ "{median} ({p25}, {p75})"),
    type = list(c(asbestos, abstinent, lung_ca) ~ "categorical")
  ) %>%
  add_overall() %>%
  add_p(test = list(c(age, pack_yr) ~ "t.test",
                    income_pc ~ "wilcox.test",
                    c(asbestos, abstinent, lung_ca) ~ "chisq.test.no.correct")) %>%
  modify_caption("Participant characteristics and follow-up outcomes by baseline smoking status")

tab

# Group comparisons are descriptive; they do not select adjustment variables.


# 2. Estimate and interpret mediation ----


# 2a. Fit Model 1: predict the mediator (abstinence) ----

# family = binomial() fits logistic regression for the binary mediator.

fit_m <- glm(abstinent ~ stop_smoke + age + pack_yr + income_pc + asbestos,
             family = binomial(), data = dat)

summary(fit_m)

# Coefficients are log-odds; they are not the indirect effect.


# 2b. Fit Model 2: predict the outcome (cancer) ----

# Include abstinence as well as cessation and the baseline adjustment variables.

fit_y <- glm(lung_ca ~ stop_smoke + abstinent + age + pack_yr + income_pc + asbestos,
             family = binomial(), data = dat)

summary(fit_y)

# The stop_smoke coefficient is adjusted for abstinence and baseline factors.
# It is not the average direct risk difference reported below.


# 2c. Combine the two models to estimate mediation ----

# Compare the labelled Stopped smoking group with Continued smoking.
# set.seed() makes the simulation reproducible; sims = 1000 sets the number of draws.

set.seed(8311)
med <- mediate(fit_m, fit_y, treat = "stop_smoke", mediator = "abstinent",
               control.value = "Continued smoking", treat.value = "Stopped smoking",
               sims = 1000, cluster = dat$clinic)

summary(med)

# Quasi-Bayesian simulation CIs allow for clinic clustering.
# These are different from the Wald CIs used for moderation comparisons.
# Read ACME (average), ADE (average) and Total Effect in the output.

# 2d. Interpret the mediation results ----

# Read ACME (average), ADE (average), Total Effect and Proportion Mediated (average).
# Multiply risk differences and their CI limits by 100 to express percentage points (pp).
# ACME: the pathway through abstinence. ADE: the remaining pathways. Total: both together.
# A negative effect means lower cancer risk under stopped versus continued smoking.
# An ACME CI excluding 0 supports mediation under the stated assumptions.
# If its CI includes 0, the mediated effect is uncertain. Keep the estimate and CI.
# A nonsignificant ADE does not establish complete mediation.
# Interpret proportion mediated only when the total is away from 0 and effects agree in sign.
# The analysis needs the proposed time order, control of common causes, overlap
# and suitable models, with no exposure-induced mediator-outcome confounder.


# REPORTING ----


# 1. Report the methods and results ----

# Methods: Define exposure, mediator window, outcome, adjustment and the two models.
# Results: Indirect effect = __ pp (95% CI __ to __); direct = __ pp (__ to __);
# total = __ pp (__ to __); proportion mediated = __% (__ to __), if interpretable.


# 2. Answer the opening question ----

# Conclusion (answer the question): The findings are [consistent with mediation /
# inconclusive about mediation] through sustained abstinence, under the assumptions.
# The estimated risk difference through this pathway was __ pp; it accounted for
# __% of the total effect, if interpretable. State whether a direct effect remains.


# 3. Save the descriptive table and DAG ----

# A formatted mediation-results table and its Word export are optional below.

ft_desc <- as_flex_table(tab) %>%
  fontsize(size = 10, part = "all") %>%
  width(j = 1, width = 1.6) %>%
  width(j = 2:4, width = 1.3) %>%
  width(j = 5, width = 0.6)

save_as_docx(ft_desc,
             path = "output/tables/s07_descriptive.docx")


p_dag <- ggdag(dag, node = FALSE, text = FALSE) +
  geom_dag_label(aes(label = name), fill = "white", size = 4) +
  theme_dag() +
  scale_x_continuous(expand = expansion(mult = 0.2)) +
  scale_y_continuous(expand = expansion(mult = 0.15))

ggsave("output/figures/mediation_dag.png", p_dag,
       width = 7, height = 5, dpi = 300)


# END OF MAIN PRACTICAL

# OPTIONAL EXTRAS
# Skip all sections below without affecting the analysis or descriptive tables.


# OPTIONAL: a mediation table for display and Word export

# Format the same four reported effects as a table

res <- data.frame(
  Measure = c("Indirect (ACME), pp",
              "Direct (ADE), pp",
              "Total, pp",
              "Proportion mediated, %"),
  Estimate = c(med$d.avg, med$z.avg, med$tau.coef, med$n.avg),
  Lower = c(med$d.avg.ci[1], med$z.avg.ci[1], med$tau.ci[1], med$n.avg.ci[1]),
  Upper = c(med$d.avg.ci[2], med$z.avg.ci[2], med$tau.ci[2], med$n.avg.ci[2])
)

res[, 2:4] <- round(100 * res[, 2:4], 2)  # Risk differences: pp; proportion mediated: %.

res$`95% CI` <- paste(res$Lower, "to", res$Upper)

# Display the results in the RStudio Viewer.

tab_med <- flextable(res[, c("Measure", "Estimate", "95% CI")]) %>%
  colformat_double(digits = 2) %>%
  autofit()

tab_med

save_as_docx(tab_med, path = "output/tables/s07_results.docx")


# OPTIONAL: illustrate the decomposition

# Check the total-association model without the mediator (path c)

fit_c <- glm(lung_ca ~ stop_smoke + age + pack_yr + income_pc + asbestos,
             family = binomial(), data = dat)

summary(fit_c)

# Logistic coefficients do not give the additive risk decomposition.

# Decomposition check on the risk scale

med$tau.coef                 # total

med$z.avg + med$d.avg        # direct + indirect = total
