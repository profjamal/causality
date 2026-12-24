# STAT 8311 | Practical 12: Integrated SEM
# Main analysis: specify, fit, draw and interpret one SEM in two asbestos groups.
# Descriptive tables are required; other presentation tables are optional.
# Baseline cessation, sustained abstinence and later lung cancer.


# THE PROBLEM ----

# Cessation, sustained abstinence, asbestos and prior dependence may all relate to later cancer.


# QUESTION AND CAUSAL STRUCTURE ----

# 1. State the causal question using PICO-T ----
# Would baseline cessation reduce later lung cancer? Does the relationship
# differ by asbestos exposure, and is abstinence a possible pathway?
# P: Cohort members aged 30-65 with a smoking history.
# I/E: Baseline cessation (seven-day abstinence).
# C: Continued smoking at baseline.
# O: Complete simulated lung cancer outcome after year 1 through year 20.
# T: Abstinence in months 2-12 precedes the cancer outcome.

# Working DAG: cessation -> abstinence -> cancer, and cessation -> cancer.
# Asbestos defines the comparison groups; baseline factors have their stated roles.

# Proposed baseline adjustment: age, sex, pack-years, income and dependence.
# Cigarettes/day measures current intensity; pack-years measures cumulative exposure.

# Main question: cessation -> lung cancer.
# Confounding: age, sex, pack-years, income and latent dependence are baseline common causes.
# Mediation: cessation -> sustained abstinence -> lung cancer.
# Moderation: compare the cessation-cancer path between asbestos groups.
# Dependence is measured by cigarettes/day, urgency and withdrawal.

# ANALYSIS PLAN ----

# One SEM: cessation, sustained abstinence and lung cancer, with baseline predictors.
# Fit the same structure in both asbestos groups and compare the paths.
# The cessation-cancer path accounts for abstinence; it is not the overall effect.
# Variables: stop_smoke, lung_ca, abstinent, asbestos, age, sex, pack_yr, income and three dependence indicators.
# Draw and check the DAG after loading the packages below.


# SETUP ----


# Setup 1. Set the working directory and create folders ----

# setwd("~/STAT8311/S12 Integrated SEM")

getwd()
dir.create("data")
dir.create("output")
dir.create("output/tables")
dir.create("output/figures")


# Setup 2. Install and load packages ----

# Install once if needed; restart R after installing or updating packages.
# install.packages(c("dplyr", "labelled", "dagitty", "ggdag", "ggplot2",
#                    "gtsummary", "flextable", "tidyr", "lavaan", "semPlot"))

library(dplyr)
library(labelled)
library(dagitty)
library(ggdag)
library(ggplot2)
library(gtsummary)
library(flextable)
library(tidyr)
library(lavaan)
library(semPlot)


# Setup 3. Import the raw data: dat_ori ----

url <- "https://raw.githubusercontent.com/profjamal/causality/main/data/smoking_cohort_demo.csv"

dat_ori <- read.csv(url)

# Offline alternative: dat_ori <- read.csv("data/smoking_cohort.csv")


# Setup 4. Select and rename variables: dat ----

# Use the complete simulated outcome for this SEM teaching exercise.
# The observed outcome (lung_cancer) contains missing values and is reserved
# for the missing-data practical. A complete outcome would not be available
# for participants lost to follow-up in a real cohort.

dat <- dat_ori %>%
  select(id,
         age,
         sex,
         pack_yr,
         income_pc,
         cigs_day = cigarettes_per_day,
         urge = morning_urgency,
         withdraw = withdrawal_score,
         stop_smoke = cessation,
         abstinent = sustained_abstinence,
         asbestos = asbestos_exposure,
         lung_ca = lung_cancer_complete)

# Check every selected variable before analysis.

nrow(dat)

colSums(is.na(dat))


# Setup 5. Set variable labels, values and factor levels: dat ----

dat <- dat %>%
  mutate(male = ifelse(sex == "male", 1, 0),
         sex = factor(sex, levels = c("female", "male"),
                      labels = c("Female", "Male")),
         stop_smoke = factor(stop_smoke, levels = c(0, 1),
                             labels = c("Continued smoking", "Stopped smoking")),
         abstinent = factor(abstinent, levels = c(0, 1),
                            labels = c("No", "Yes")),
         asbestos = factor(asbestos, levels = c(0, 1),
                           labels = c("No", "Yes")),
         lung_ca = factor(lung_ca, levels = c(0, 1),
                          labels = c("No", "Yes")),
         income_1k = income_pc / 1000)

var_label(dat) <- list(
  id = "Participant ID",
  age = "Age (years)",
  sex = "Sex",
  male = "Male (1 vs 0)",
  pack_yr = "Baseline pack-years",
  income_pc = "Annual income (RM per person)",
  income_1k = "Annual income (RM1,000 per person)",
  cigs_day = "Cigarettes/day before baseline cessation",
  urge = "Morning urgency score (0-10)",
  withdraw = "Withdrawal score (0-20)",
  stop_smoke = "Baseline smoking status",
  abstinent = "Sustained abstinence (months 2-12)",
  asbestos = "Prior asbestos exposure",
  lung_ca = "Lung cancer after year 1 through year 20"
)

head(dat, 10)

# Recheck after recoding and creating variables.

colSums(is.na(dat))

table(dat$lung_ca, useNA = "ifany")

# Participants with any missing selected value.

sum(!complete.cases(dat))

# All selected variables should be complete in this teaching dataset.
# The expected cohort size is 3,000, with 405 lung cancer cases.


# Draw the planned DAG and check adjustment ----

# Arrows are working assumptions; baseline covariate relationships need justification.

dag <- dagitty('dag {
  stop_smoke [exposure, pos="1,0"]
  lung_ca [outcome, pos="7,0"]
  abstinent [pos="4,3"]
  dep [latent, pos="-1,3"]
  cigs_day [pos="-3,6"]
  urge [pos="0,6"]
  withdraw [pos="3,6"]
  age [pos="-4,-3"]
  pack_yr [pos="-1,-3"]
  male [pos="2,-5"]
  asbestos [pos="5,-3"]
  income_1k [pos="-4,2"]
  dep -> cigs_day; dep -> urge; dep -> withdraw
  age -> pack_yr; age -> dep; male -> dep
  income_1k -> dep; pack_yr -> dep
  dep -> stop_smoke; dep -> abstinent; dep -> lung_ca
  age -> stop_smoke; age -> abstinent; age -> lung_ca
  male -> stop_smoke; male -> abstinent; male -> lung_ca
  income_1k -> stop_smoke; income_1k -> abstinent; income_1k -> lung_ca
  pack_yr -> stop_smoke; pack_yr -> abstinent; pack_yr -> lung_ca
  income_1k -> asbestos; male -> asbestos
  asbestos -> lung_ca
  stop_smoke -> abstinent; stop_smoke -> lung_ca
  abstinent -> lung_ca
}')

plot(dag)

adjustmentSets(dag)

# Cessation is the exposure; dependence is a latent baseline predictor.
# The DAG has no sufficient observed adjustment set.
# The SEM uses its three indicators to model dependence.


# ANALYSIS ----


# 1. Describe the data ----


# 1a. Describe the cohort ----

tab_desc <- dat %>%
  tbl_summary(by = stop_smoke,
    include = c(age, sex, pack_yr, income_pc, cigs_day, urge, withdraw,
                asbestos, abstinent, lung_ca),
    statistic = list(all_continuous() ~ "{mean} ({sd})",
                     income_pc ~ "{median} ({p25}, {p75})")) %>%
  add_overall() %>%
  modify_caption("Cohort characteristics and outcomes by baseline smoking status")

tab_desc


# 1b. Compare cancer within asbestos groups ----

tab_ca <- dat %>%
  tbl_strata(strata = asbestos,
    .tbl_fun = ~ .x %>%
      tbl_summary(by = stop_smoke, include = lung_ca,
                  type = lung_ca ~ "categorical",
                  statistic = lung_ca ~ "{n} ({p}%)")) %>%
  modify_caption("Lung cancer by smoking status within each asbestos group")

tab_ca


# 2. Confirm the analysis sample ----

# The model uses all participants in the complete simulated cohort.
# Stop if any selected variable is unexpectedly missing after recoding.

stopifnot(all(complete.cases(dat)))

nrow(dat)

table(dat$lung_ca)

table(dat$asbestos)


# 3. Fit and interpret the SEM ----


# 3a. Specify the model ----

# One specification for both asbestos groups.
# =~ defines the measurement model; ~ defines a regression.

mod <- '
  dep =~ cigs_day + urge + withdraw
  dep ~ age + male + pack_yr + income_1k
  stop_smoke ~ dep + age + male + pack_yr + income_1k
  abstinent ~ stop_smoke + dep + age + male + pack_yr + income_1k
  lung_ca ~ stop_smoke + abstinent + dep + age + male + pack_yr + income_1k
'

# 3b. Fit the model ----

# Fit the same SEM in the No and Yes asbestos groups.

fit <- sem(mod, data = dat, group = "asbestos",
           group.label = c("No", "Yes"), group.equal = "loadings",
           ordered = c("stop_smoke", "abstinent", "lung_ca"),
           estimator = "WLSMV", auto.cov.y = FALSE)

# 3c. Draw the SEM with estimates ----

# Draw the same SEM separately for the two groups.

p_sem <- semPaths(fit, whatLabels = "std", layout = "tree", ask = FALSE,
                  nCharNodes = 0, residuals = TRUE, intercepts = FALSE,
                  thresholds = FALSE, exoVar = FALSE, exoCov = FALSE,
                  edge.color = "black", edge.label.cex = 0.7)

p_no <- p_sem[[1]]

p_yes <- p_sem[[2]]

# 3d. Read and interpret the summary ----

# Check convergence, fit, loadings and group-specific paths.

summary(fit, standardized = TRUE, ci = TRUE, fit.measures = TRUE)

# 4. Compare the asbestos groups ----

# Compare the cessation-cancer path between groups.
# parTable() finds the two paths; lavTestWald() compares them directly.

paths <- subset(parTable(fit),
                lhs == "lung_ca" & op == "~" & rhs == "stop_smoke")$plabel

test_mod <- lavTestWald(fit, paste(paths[1], "==", paths[2]))

test_mod

# This comparison is on the probit scale, accounting for abstinence.

# 5. Present the results ----

# Arrange the abstinence and cancer equations in one reporting table.

res <- parameterEstimates(fit, ci = TRUE) %>%
  filter(op == "~", lhs %in% c("abstinent", "lung_ca")) %>%
  mutate(Equation = if_else(lhs == "abstinent", "Sustained abstinence", "Lung cancer"),
         Predictor = recode(rhs,
           stop_smoke = "Cessation (stopped vs continued)",
           abstinent = "Sustained abstinence (yes vs no)",
           dep = "Nicotine dependence (latent)",
           age = "Age (per year)", male = "Sex (male vs female)",
           pack_yr = "Pack-years (per unit)",
           income_1k = "Annual income (per RM1,000)"),
         Asbestos = c("No asbestos", "Asbestos")[group],
         Estimate = sprintf("%.3f (%.3f to %.3f)", est, ci.lower, ci.upper)) %>%
  select(Equation, Predictor, Asbestos, Estimate) %>%
  pivot_wider(names_from = Asbestos, values_from = Estimate)

counts <- table(dat$asbestos, dat$lung_ca)

fit_measures <- fitMeasures(fit, c("cfi.scaled", "tli.scaled", "rmsea.scaled", "srmr"))

tab_sem <- flextable(res) %>%
  set_caption("Adjusted SEM paths by asbestos exposure") %>%
  set_header_labels(Equation = "Outcome", Predictor = "Predictor",
                    `No asbestos` = "No asbestos: estimate (95% CI)",
                    Asbestos = "Asbestos: estimate (95% CI)") %>%
  merge_v(j = "Equation") %>%
  valign(j = "Equation", valign = "top") %>%
  autofit() %>%
  add_footer_lines(c(
    sprintf("No asbestos: %d participants, %d cases; asbestos: %d participants, %d cases.",
            sum(counts[1, ]), counts[1, "Yes"], sum(counts[2, ]), counts[2, "Yes"]),
    sprintf("Cessation-cancer path difference: Wald chi-square(%d) = %.2f, %s.",
            test_mod$df, test_mod$stat, style_pvalue(test_mod$p.value, prepend_p = TRUE)),
    sprintf("Scaled CFI %.3f; scaled TLI %.3f; scaled RMSEA %.3f; SRMR %.3f.",
            fit_measures[1], fit_measures[2], fit_measures[3], fit_measures[4]),
    "Unstandardised probit coefficients and 95% CIs; both equations include the listed baseline predictors and latent dependence.",
    "The cessation-cancer path accounts for abstinence; it is not an overall effect. The two abstinence paths do not quantify a risk-scale indirect effect."
  ))

tab_sem

# Interpret the results ----

# Read cessation -> abstinence, abstinence -> cancer and cessation -> cancer
# in each group. Then read the Wald test for the cessation-cancer path.
# The cancer path includes abstinence and is not the overall cessation effect.
# The pathway estimates do not give a risk-difference indirect effect.


# REPORTING ----


# 1. Report the methods and results ----

# Methods: Describe the complete simulated outcome, indicators, adjustment,
# WLSMV, asbestos groups, equal loadings and the Wald test.
# Results: Report fit, group-specific cessation-cancer paths and their comparison,
# then the cessation-abstinence and abstinence-cancer paths with CIs.


# 2. Answer the opening question ----

# After accounting for abstinence and baseline factors, cessation was associated
# with __ cancer propensity in the No-asbestos group and __ in the Yes group.
# The group comparison gave __; the abstinence paths were __.
# This model does not estimate the overall cessation effect or a risk-scale
# indirect effect. Report the pathway estimates on their probit scale.


# 3. Save tables and figures ----


ft_desc <- as_flex_table(tab_desc) %>%
  fontsize(size = 10, part = "all") %>%
  set_table_properties(layout = "autofit", width = 1)

ft_ca <- as_flex_table(tab_ca) %>%
  fontsize(size = 10, part = "all") %>%
  set_table_properties(layout = "autofit", width = 1)

save_as_docx("Cohort" = ft_desc, "Cancer by asbestos" = ft_ca,
             path = "output/tables/s12_descriptive.docx")

save_as_docx(tab_sem, path = "output/tables/s12_sem_results.docx")


p_dag <- ggdag(dag, node = FALSE, text = FALSE) +
  geom_dag_label(aes(label = name), fill = "white", size = 3) +
  theme_dag() +
  scale_x_continuous(expand = expansion(mult = 0.15)) +
  scale_y_continuous(expand = expansion(mult = 0.15))

ggsave("output/figures/s12_structure.png", p_dag, width = 12, height = 8, dpi = 300)

p_no <- qgraph::qgraph(p_no, filetype = "png",
          filename = "output/figures/s12_sem_no_asbestos", width = 12, height = 8)

p_yes <- qgraph::qgraph(p_yes, filetype = "png",
           filename = "output/figures/s12_sem_asbestos", width = 12, height = 8)

# Summary: distinguish adjustment, mediation, moderation and measurement.


# END OF MAIN PRACTICAL

# OPTIONAL EXTRAS
# Skip all sections below without affecting the analysis or descriptive tables.


# OPTIONAL: challenge the conclusion

# Final exercise: challenge the causal conclusion ----

# Extend the DAG to include an unmeasured common cause U of cessation and cancer.
# Mark U latent and run adjustmentSets() again. What changes?
# Review every raw column: explain its role or why it stays outside the SEM.
# Explain whether complete outcomes and the three dependence indicators solve
# the problem of U. How could missing-outcome selection change the conclusion?
# Revise the conclusion to state what is still uncertain.
# Do not add unmeasured_health_risk as an observed predictor to solve the exercise.

# OPTIONAL: compare observed versus complete cancer outcomes ----

# These counts demonstrate loss to follow-up in the observed outcome.
# Do not replace missing observed outcomes with No cancer.

table(dat_ori$lung_cancer, useNA = "ifany")
table(dat_ori$lung_cancer_complete, useNA = "ifany")

# Revisit Practicals 9-10 for the analysis of missing observed outcomes.
