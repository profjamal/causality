# STAT 8311 | Practical 12: Integrated SEM
# Main analysis: check data completeness; specify, fit, draw and summarise the SEM.
# Then compare asbestos groups and interpret the proposed abstinence pathway.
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

# Pathway 1: cessation -> cancer (main relationship).
# Pathway 2: cessation -> abstinence -> cancer (proposed mediator).
# Pathway 3: asbestos modifies the cessation-cancer path (groups).
# Pathway 4: dependence =~ cigarettes/day + urgency + withdrawal (measurement).
# Pathway 5: baseline covariates and dependence predict cessation, abstinence and cancer.

# ANALYSIS PLAN ----

# Model 1: overall adjusted cessation-cancer association and moderation by asbestos.
# Model 2: proposed mediation pathway through sustained abstinence in each group.
# Both SEMs use the same complete simulated cohort and measurement model.
# First understand the models and group-specific paths; label coefficients only for the Wald test.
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

url <- paste0("https://raw.githubusercontent.com/profjamal/causality/main/",
              "data/smoking_cohort_demo.csv")

dat_ori <- read.csv(url)

# Offline alternative: dat_ori <- read.csv("data/smoking_cohort.csv")


# Setup 4. Select and rename variables: dat ----

# Use the complete simulated outcome for this SEM teaching exercise.
# The observed outcome (lung_cancer) contains missing values and is reserved
# for the missing-data practical. A complete outcome would not be available
# for participants lost to follow-up in a real cohort.

dat <- dat_ori %>%
  select(id, clinic = clinic_id,
         age, sex, pack_yr, income_pc,
         cigs_day = cigarettes_per_day, urge = morning_urgency,
         withdraw = withdrawal_score, stop_smoke = cessation,
         abstinent = sustained_abstinence, asbestos = asbestos_exposure,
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
         income_1k = income_pc / 1000,
         clinic = factor(clinic))

var_label(dat) <- list(
  id = "Participant ID", clinic = "Clinic ID",
  age = "Age (years)", sex = "Sex", male = "Male (1 vs 0)",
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

# Both models use all participants in the complete simulated cohort.
# Stop if any selected variable is unexpectedly missing after recoding.

stopifnot(all(complete.cases(dat)))

nrow(dat)

table(dat$lung_ca)

table(dat$asbestos)


# 3. Fit and interpret the SEMs ----


# 3a. Specify the models ----

# Model 1: overall adjusted cessation-cancer association (without abstinence).
# Model 2: add sustained abstinence to examine the proposed mediation pathway.
# The symbols =~ and ~ mean measurement and regression, respectively.
# Neither model needs coefficient labels at this stage.

mod1 <- '
  dep =~ cigs_day + urge + withdraw
  dep ~ age + male + pack_yr + income_1k
  stop_smoke ~ dep + age + male + pack_yr + income_1k
  lung_ca ~ stop_smoke + dep + age + male + pack_yr + income_1k
'

mod2 <- '
  dep =~ cigs_day + urge + withdraw
  dep ~ age + male + pack_yr + income_1k
  stop_smoke ~ dep + age + male + pack_yr + income_1k
  abstinent ~ stop_smoke + dep + age + male + pack_yr + income_1k
  lung_ca ~ stop_smoke + abstinent + dep + age + male + pack_yr + income_1k
'

# The dep regression accommodates baseline associations with the latent
# construct in the conditional WLSMV model; it does not establish causal
# directions between baseline variables. Pack-years is a baseline covariate,
# not an endogenous outcome or an indicator of dependence.


# 3b. Fit the models ----

# Two model specifications, each fitted across the same two asbestos groups.
# group.label sets the group order explicitly. Equal loadings retain a common
# measurement metric; structural paths are estimated separately by group.

fit1 <- sem(mod1, data = dat, group = "asbestos",
            group.label = c("No", "Yes"), group.equal = "loadings",
            ordered = c("stop_smoke", "lung_ca"), estimator = "WLSMV",
            auto.cov.y = FALSE)

fit2 <- sem(mod2, data = dat, group = "asbestos",
            group.label = c("No", "Yes"), group.equal = "loadings",
            ordered = c("stop_smoke", "abstinent", "lung_ca"),
            estimator = "WLSMV", auto.cov.y = FALSE)

lavInspect(fit1, "group.label")
lavInspect(fit2, "group.label")

# Check convergence before plotting or interpreting.
lavInspect(fit1, "converged")
lavInspect(fit2, "converged")
stopifnot(lavInspect(fit1, "converged"), lavInspect(fit2, "converged"))


# 3c. Draw the SEM with estimates ----

# Draw Model 2, which includes the abstinence pathway, for both asbestos groups.

set.seed(8312)
p_sem <- semPaths(fit2, whatLabels = "std", layout = "spring", ask = FALSE,
                  nCharNodes = 0, residuals = TRUE, intercepts = FALSE,
                  thresholds = FALSE, exoVar = FALSE, exoCov = FALSE,
                  edge.color = "black", edge.label.cex = 0.5)

# The plots follow the factor levels: No asbestos, then Yes asbestos.

p_no <- p_sem[[1]]

p_yes <- p_sem[[2]]


# 3d. Read and interpret the results ----

# Read each summary once: convergence, N, scaled fit, loadings and paths.

sum1 <- summary(fit1, standardized = TRUE, ci = TRUE, fit.measures = TRUE)

sum1

sum2 <- summary(fit2, standardized = TRUE, ci = TRUE, fit.measures = TRUE)

sum2

# Model 1: read cessation -> cancer without conditioning on abstinence.
# Model 2: read cessation -> abstinence, abstinence -> cancer, and the remaining
# cessation -> cancer path. Report each estimate with its 95% CI.
# Ordered outcomes use a probit scale; the diagram shows standardised estimates.


# 4. Compare the asbestos groups ----

# First display the two group-specific estimates from Model 1.
# Compare the same unstandardised path, not two separate p-values.

parameterEstimates(fit1, ci = TRUE) %>%
  filter(lhs == "lung_ca", op == "~", rhs == "stop_smoke") %>%
  select(group, est, se, ci.lower, ci.upper, pvalue)

# Only now introduce labels for the formal Wald comparison.
# c(overall_no, overall_yes) names the same path in the two groups.
# This relabels and refits Model 1 without changing its structure.

mod1_wald <- sub("lung_ca ~ stop_smoke",
                 "lung_ca ~ c(overall_no, overall_yes)*stop_smoke",
                 mod1, fixed = TRUE)

fit1_wald <- update(fit1, model = mod1_wald)

test_mod <- lavTestWald(fit1_wald,
                       constraints = "overall_no == overall_yes")

test_mod

# Small p: evidence of different cessation-cancer paths on the model's
# probit scale; otherwise the evidence of a difference is inconclusive.
# These are two main models; fit1_wald is only Model 1 with path labels.


# 5. Interpret the mediator pathway ----

# In Model 2, does cessation predict more abstinence, and does abstinence predict
# lower cancer propensity? Interpret both paths and CIs within each asbestos group.
# The remaining cessation-cancer path accounts for abstinence.
# Two SEMs answer different questions; binary outcomes do not themselves
# require two models. Ordered variables are modelled on a probit scale.
# These probit paths examine the proposed mechanism; they do not give the
# risk-difference ACME or proportion mediated. Do not subtract the two models'
# cessation coefficients or treat a product of probit paths as a risk difference.


# REPORTING ----


# 1. Report the methods and results ----

# Sample: Report the complete simulated outcome and number analysed.
# Methods: Describe the DAG, indicators, adjustment,
# WLSMV, asbestos groups, equal loadings and the Wald test.
# Results: Report fit, group-specific cessation-cancer estimates, the path-
# difference test, and the two linked abstinence paths with their CIs.


# 2. Answer the opening question ----

# Cessation was associated with __ cancer propensity in each asbestos group.
# There was __ evidence of differing paths on the model's probit scale.
# The abstinence paths were __ with the proposed mediating mechanism.
# These models do not establish a causal risk reduction or a proportion mediated.
# Complete simulated outcomes remove missing-outcome selection in this exercise,
# but do not remove confounding or establish causality.


# 3. Save tables and figures ----


ft_desc <- as_flex_table(tab_desc) %>%
  fontsize(size = 10, part = "all") %>%
  set_table_properties(layout = "autofit", width = 1)

ft_ca <- as_flex_table(tab_ca) %>%
  fontsize(size = 10, part = "all") %>%
  set_table_properties(layout = "autofit", width = 1)

save_as_docx("Cohort" = ft_desc, "Cancer by asbestos" = ft_ca,
             path = "output/tables/s12_descriptive.docx")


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


# OPTIONAL: one table for reporting ----

# Collect the key paths from the two fitted models.

res <- bind_rows(
  parameterEstimates(fit1, ci = TRUE) %>% mutate(model = "Model 1"),
  parameterEstimates(fit2, ci = TRUE) %>% mutate(model = "Model 2")
) %>%
  filter(op == "~", (lhs == "lung_ca" & rhs == "stop_smoke") |
           (model == "Model 2" & lhs == "abstinent" & rhs == "stop_smoke") |
           (model == "Model 2" & lhs == "lung_ca" & rhs == "abstinent")) %>%
  mutate(Path = case_when(
    model == "Model 1" ~ "Model 1: Cessation → lung cancer",
    lhs == "abstinent" ~ "Model 2: Cessation → abstinence",
    rhs == "abstinent" ~ "Model 2: Abstinence → lung cancer",
    TRUE ~ "Model 2: Cessation → lung cancer"),
    Asbestos = c("No asbestos", "Asbestos")[group],
    Result = sprintf("%.2f (%.2f to %.2f)", est, ci.lower, ci.upper)) %>%
  select(Path, Asbestos, Result) %>%
  arrange(match(Path, c("Model 1: Cessation → lung cancer",
                        "Model 2: Cessation → abstinence",
                        "Model 2: Abstinence → lung cancer",
                        "Model 2: Cessation → lung cancer"))) %>%
  pivot_wider(names_from = Asbestos, values_from = Result)

fit1_measures <- fitMeasures(fit1, c("cfi.scaled", "tli.scaled", "rmsea.scaled", "srmr"))

fit2_measures <- fitMeasures(fit2, c("cfi.scaled", "tli.scaled", "rmsea.scaled", "srmr"))

# The table reports unstandardised probit coefficients and 95% confidence intervals.

tab_sem <- flextable(res) %>%
  set_caption("SEM results by asbestos exposure") %>%
  set_header_labels(Path = "Model and relationship",
                    `No asbestos` = "No asbestos: estimate (95% CI)",
                    Asbestos = "Asbestos: estimate (95% CI)") %>%
  autofit() %>%
  add_footer_lines(c(
    sprintf("Complete simulated cohort: %d participants.", nrow(dat)),
    sprintf("Wald test of Model 1 group difference: chi-square(%d) = %.2f, %s.",
            test_mod$df, test_mod$stat, style_pvalue(test_mod$p.value, prepend_p = TRUE)),
    sprintf("Model 1 fit: CFI %.3f; TLI %.3f; RMSEA %.3f; SRMR %.3f.",
            fit1_measures[1], fit1_measures[2], fit1_measures[3], fit1_measures[4]),
    sprintf("Model 2 fit: CFI %.3f; TLI %.3f; RMSEA %.3f; SRMR %.3f.",
            fit2_measures[1], fit2_measures[2], fit2_measures[3], fit2_measures[4]),
    "Model 1 omits abstinence; Model 2 includes abstinence. CFI, TLI and RMSEA are scaled.",
    "Coefficients and CIs are unstandardised and on the probit scale. Cancer and abstinence paths adjust for latent dependence, age, sex, pack-years and income."
  ))

tab_sem

save_as_docx(tab_sem, path = "output/tables/s12_sem_results.docx")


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
