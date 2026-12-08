# STAT 8311 | Practical 12: Integrated SEM
# Baseline cessation, sustained abstinence and later lung cancer.


# SETUP ----


# Setup 1. Set the working directory and create folders ----

# setwd("~/STAT8311/S12 Integrated SEM")

getwd()
dir.create("data")
dir.create("output")
dir.create("output/tables")
dir.create("output/figures")


# Setup 2. Install and load packages ----

# Install once if needed:
# install.packages(c("dplyr", "labelled", "dagitty", "ggdag", "ggplot2",
#                    "gtsummary", "flextable", "lavaan", "semPlot"))

library(dplyr)
library(labelled)
library(dagitty)
library(ggdag)
library(ggplot2)
library(gtsummary)
library(flextable)
library(lavaan)
library(semPlot)


# Setup 3. Import the raw data: dat_ori ----

url <- paste0("https://raw.githubusercontent.com/profjamal/causality/main/",
              "data/smoking_cohort_demo.csv")
dat_ori <- read.csv(url)

# Offline alternative: dat_ori <- read.csv("data/smoking_cohort.csv")


# Setup 4. Select and rename variables: dat ----

# Use the complete cancer outcome for every participant.

dat <- dat_ori %>%
  select(id, clinic = clinic_id, support = clinic_support,
         depriv = clinic_deprivation,
         age, sex, pack_yr, income_pc,
         cigs_day = cigarettes_per_day, urge = morning_urgency,
         withdraw = withdrawal_score, stop_smoke = cessation,
         abstinent = sustained_abstinence, asbestos = asbestos_exposure,
         lung_ca = lung_cancer_complete)

# Check missing values in every selected variable.

colSums(is.na(dat))

# If any are missing, decide how to handle them before analysis.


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
         income_10k = income_pc / 10000)

var_label(dat) <- list(
  id = "Participant ID", clinic = "Clinic ID",
  support = "Clinic cessation-support score",
  depriv = "Clinic deprivation score",
  age = "Age (years)", sex = "Sex", male = "Male (1 vs 0)",
  pack_yr = "Baseline pack-years",
  income_pc = "Annual income (RM per person)",
  income_10k = "Annual income (RM10,000 per person)",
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


# ANALYSIS ----


# Analysis 1. Question and PICO-T ----

# Would baseline cessation reduce later lung cancer? Does the relationship
# differ by asbestos exposure, and is abstinence a possible pathway?
# P: Cohort members aged 30-65 with a smoking history.
# I/E: Baseline cessation (seven-day abstinence).
# C: Continued smoking at baseline.
# O: Lung cancer after year 1 through year 20, using the complete outcome.
# T: Abstinence in months 2-12 precedes the cancer outcome.


# Analysis 2. Structure and analysis plan ----

# X = stop_smoke; Y = lung_ca; M = abstinent; E = asbestos.
# Other nodes keep their named roles; identify confounders from this DAG.
# Working DAG: the final exercise considers an omitted common cause.

dag <- dagitty('dag {
  stop_smoke [exposure, pos="1,0"]
  lung_ca [outcome, pos="7,0"]
  abstinent [pos="4,0"]
  dep [latent, pos="-1,3"]
  cigs_day [pos="-3,6"]
  urge [pos="0,6"]
  withdraw [pos="3,6"]
  age [pos="-4,-3"]
  pack_yr [pos="-1,-3"]
  male [pos="2,-5"]
  asbestos [pos="5,-3"]
  income_10k [pos="-4,3"]
  support [pos="-4,0"]
  depriv [pos="-6,5"]
  dep -> cigs_day; dep -> urge; dep -> withdraw
  dep -> pack_yr; dep -> stop_smoke
  age -> pack_yr; age -> stop_smoke
  age -> abstinent; age -> lung_ca
  income_10k -> dep; income_10k -> stop_smoke
  income_10k -> abstinent; income_10k -> lung_ca
  income_10k -> asbestos; male -> asbestos
  depriv -> income_10k; depriv -> dep
  support -> stop_smoke
  pack_yr -> abstinent; pack_yr -> lung_ca
  asbestos -> lung_ca
  stop_smoke -> abstinent; stop_smoke -> lung_ca
  abstinent -> lung_ca
}')

plot(dag)

adjustmentSets(dag)

# Reassess adjustment for this exposure-outcome question, not dep -> cessation.
# Asbestos is the grouping variable; a DAG alone does not show moderation.

# Plan: Model 1 examines the overall adjusted association within asbestos groups.
# Model 2 adds abstinence to examine the proposed mediating pathway.
# Both retain the dependence measurement model and baseline relationships.


# Analysis 3. Descriptive analysis and presentation tables ----


# 3a. Assess missing data before analysis ----

miss <- data.frame(
  Variable = names(dat),
  Missing = colSums(is.na(dat)),
  Percent = round(100 * colMeans(is.na(dat)), 2)
)
tab_miss <- flextable(miss) %>% autofit()
tab_miss

# Total participants, then participants with any missing selected value.

nrow(dat)
sum(!complete.cases(dat))

# Here all selected variables are complete: no imputation is needed.
# If missing values are found, review their pattern and likely reasons,
# then justify a suitable method before fitting the SEM. Do not assume MAR.


# 3b. Describe the cohort ----

tab_desc <- dat %>%
  tbl_summary(by = stop_smoke,
    include = c(age, sex, pack_yr, income_pc, cigs_day, urge, withdraw,
                asbestos, abstinent, lung_ca, support, depriv),
    statistic = list(all_continuous() ~ "{mean} ({sd})",
                     income_pc ~ "{median} ({p25}, {p75})")) %>%
  add_overall() %>%
  modify_caption("Cohort characteristics and outcomes by baseline smoking status")
tab_desc


# 3c. Compare cancer within asbestos groups ----

tab_ca <- dat %>%
  tbl_strata(strata = asbestos,
    .tbl_fun = ~ .x %>%
      tbl_summary(by = stop_smoke, include = lung_ca,
                  type = lung_ca ~ "categorical",
                  statistic = lung_ca ~ "{n} ({p}%)")) %>%
  modify_caption("Lung cancer by smoking status within each asbestos group")
tab_ca


# Analysis 4. SEM analysis and interpretation ----


# 4a. Model 1: overall cessation-cancer association; mediator omitted ----

mod0 <- '
  dep =~ cigs_day + urge + withdraw
  income_10k ~ depriv
  dep ~ income_10k + depriv
  pack_yr ~ dep + age
  stop_smoke ~ dep + age + income_10k + support
  lung_ca ~ c(c0, c1)*stop_smoke + age + male + pack_yr + income_10k
'


# Fit Model 1 ----

fit0 <- sem(mod0, data = dat, group = "asbestos", group.equal = "loadings",
            ordered = c("stop_smoke", "lung_ca"), estimator = "WLSMV",
            auto.cov.y = FALSE)
lavInspect(fit0, "converged")
lavInspect(fit0, "nobs")
summary(fit0, standardized = TRUE, fit.measures = TRUE)

# group fits No and Yes asbestos together. group.equal keeps loadings equal.
# Comparable measurement is an assumption here; it needs checking in real work.


# Present Model 1 estimates ----

res0 <- parameterEstimates(fit0) %>%
  filter(lhs == "lung_ca", op == "~", rhs == "stop_smoke") %>%
  mutate(Asbestos = c("No", "Yes")[group],
         CI = paste(round(ci.lower, 3), "to", round(ci.upper, 3)),
         p = style_pvalue(pvalue)) %>%
  select(Asbestos, b = est, CI, p)

tab_total <- flextable(res0) %>%
  set_header_labels(b = "Probit coefficient", CI = "95% CI", p = "p-value") %>%
  colformat_double(j = "b", digits = 3) %>%
  autofit() %>%
  set_table_properties(layout = "autofit", width = 1) %>%
  add_footer_lines("Mediator omitted. Adjusted for age, sex, baseline pack-years and annual income. Coefficients use the probit response scale.")
tab_total

# Negative b: higher cessation propensity is associated with lower cancer propensity.
# These are probit associations, not ORs, risk differences or proven causal effects.


# 4b. Test moderation: are the cessation-cancer paths equal? ----

# c0 is the No-asbestos path; c1 is the Yes-asbestos path.

test_mod <- lavTestWald(fit0, "c0 == c1")
test_mod

mod_res <- data.frame(Test = "Equal cessation-cancer paths",
                      Chi_square = test_mod$stat, df = test_mod$df,
                      p = style_pvalue(test_mod$p.value))

tab_mod <- flextable(mod_res) %>%
  set_header_labels(Chi_square = "Wald chi-square", p = "p-value") %>%
  colformat_double(j = "Chi_square", digits = 2) %>%
  autofit() %>%
  set_table_properties(layout = "autofit", width = 1)
tab_mod

# Small p: evidence that the paths differ on this model's probit scale.
# Otherwise: insufficient evidence of a difference; do not claim equality.
# Read both group estimates and CIs. Do not compare subgroup p-values.


# 4c. Model 2: add the proposed abstinence pathway ----

mod1 <- '
  dep =~ cigs_day + urge + withdraw
  income_10k ~ depriv
  dep ~ income_10k + depriv
  pack_yr ~ dep + age
  stop_smoke ~ dep + age + income_10k + support
  abstinent ~ stop_smoke + age + pack_yr + income_10k
  lung_ca ~ stop_smoke + abstinent + age + male + pack_yr + income_10k
'


# Fit Model 2 ----

fit1 <- sem(mod1, data = dat, group = "asbestos", group.equal = "loadings",
            ordered = c("stop_smoke", "abstinent", "lung_ca"),
            estimator = "WLSMV", auto.cov.y = FALSE)
lavInspect(fit1, "converged")
lavInspect(fit1, "nobs")
summary(fit1, standardized = TRUE, fit.measures = TRUE)


# Present Model 2 paths ----

res1 <- parameterEstimates(fit1, standardized = TRUE) %>%
  filter(op == "~", lhs %in% c("abstinent", "lung_ca"),
         rhs %in% c("stop_smoke", "abstinent")) %>%
  mutate(Asbestos = c("No", "Yes")[group], Path = paste(lhs, "~", rhs),
         CI = paste(round(ci.lower, 3), "to", round(ci.upper, 3)),
         p = style_pvalue(pvalue)) %>%
  select(Asbestos, Path, b = est, CI, Std = std.all, p)

tab_paths <- flextable(res1) %>%
  set_header_labels(b = "Estimate (b)", CI = "95% CI for b",
                    Std = "Standardised", p = "p-value") %>%
  colformat_double(j = c("b", "Std"), digits = 3) %>%
  autofit() %>%
  set_table_properties(layout = "autofit", width = 1) %>%
  add_footer_lines("b and its CI are unstandardised; Std = Std.all. CIs use robust-SE Wald calculations. Ordered endogenous paths concern underlying response propensities.")
tab_paths

# Read stop_smoke -> abstinent, then abstinent -> lung_ca.
# The stop_smoke -> lung_ca path now conditions on abstinence.
# Ordered endogenous variables represent underlying response propensities.
# Binary-variable path products are not the risk-difference ACME from mediate().
# Do not subtract Model 2's probit coefficient from Model 1's as an indirect effect.


# 4d. Check fit, then show the SEM estimates ----

fm0 <- fitMeasures(fit0, c("cfi.scaled", "tli.scaled", "rmsea.scaled", "srmr"))
fm1 <- fitMeasures(fit1, c("cfi.scaled", "tli.scaled", "rmsea.scaled", "srmr"))

fit_res <- data.frame(Model = c("1: Mediator omitted", "2: Abstinence pathway"),
                      rbind(fm0, fm1), row.names = NULL)

tab_fit <- flextable(fit_res) %>%
  set_header_labels(cfi.scaled = "Scaled CFI", tli.scaled = "Scaled TLI",
                    rmsea.scaled = "Scaled RMSEA", srmr = "SRMR") %>%
  colformat_double(j = 2:5, digits = 3) %>%
  autofit() %>%
  set_table_properties(layout = "autofit", width = 1)
tab_fit

# Check convergence, plausible estimates, loadings and fit together.
# Good fit supports model compatibility; it does not establish causality.

# Show standardised estimates for both asbestos groups.

set.seed(8312)
p_sem <- semPaths(fit1, whatLabels = "std", layout = "spring", ask = FALSE,
                  nCharNodes = 0, residuals = TRUE, intercepts = FALSE,
                  thresholds = FALSE, exoVar = FALSE, exoCov = FALSE,
                  edge.color = "black", edge.label.cex = 0.5)

# The plots follow the factor levels: No asbestos, then Yes asbestos.

p_no <- p_sem[[1]]
p_yes <- p_sem[[2]]


# Analysis 5. Suggested methods and results ----

# Missing data: Report missing counts/percentages and affected participants.
# All selected values are complete here; no imputation or missing-data exclusion.
# Methods: Describe complete outcomes, DAG, indicators, adjustment, WLSMV,
# asbestos groups and the equal-loading assumption. Describe the Wald test.
# Results: Report fit, group-specific cessation-cancer estimates, the path-
# difference test, and the two linked abstinence paths with their CIs.


# Analysis 6. Conclusion: answer the question ----

# Cessation was associated with __ cancer propensity in each asbestos group.
# There was __ evidence of differing paths on the model's probit scale.
# The abstinence paths were __ with the proposed mediating mechanism.
# These models do not establish a causal risk reduction or a proportion mediated.
# Complete outcomes do not remove unmeasured confounding or shared-clinic effects.


# Analysis 7. Save tables and figures ----

save_as_docx(tab_miss, path = "output/tables/s12_missing_data.docx")

ft_desc <- as_flex_table(tab_desc) %>%
  fontsize(size = 10, part = "all") %>%
  set_table_properties(layout = "autofit", width = 1)

ft_ca <- as_flex_table(tab_ca) %>%
  fontsize(size = 10, part = "all") %>%
  set_table_properties(layout = "autofit", width = 1)

save_as_docx("Cohort" = ft_desc, "Cancer by asbestos" = ft_ca,
             path = "output/tables/s12_descriptive.docx")

save_as_docx("Model 1" = tab_total, "Moderation test" = tab_mod,
             "Model 2 paths" = tab_paths, "Model fit" = tab_fit,
             path = "output/tables/s12_sem_results.docx")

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
# End of guided practical


# Final exercise: challenge the causal conclusion ----

# Extend the DAG to include an unmeasured common cause U of cessation and cancer.
# Mark U latent and run adjustmentSets() again. What changes?
# Review every raw column: explain its role or why it stays outside the SEM.
# Explain whether complete outcomes and the three dependence indicators solve
# the problem of U. Revise the conclusion to state what is still uncertain.
# Do not add unmeasured_health_risk as an observed predictor to solve the exercise.
