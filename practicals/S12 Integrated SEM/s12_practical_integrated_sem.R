# STAT 8311 | Practical 12: Integrated SEM
# Main analysis: prepare missing data; specify, fit, draw and summarise the SEM.
# Then compare asbestos groups and interpret the proposed abstinence pathway.
# Descriptive tables are required; other presentation tables are optional.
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

# Install or update these packages before running the practical:
# install.packages(c("dplyr", "labelled", "dagitty", "ggdag", "ggplot2",
#                    "gtsummary", "flextable", "mice", "lavaan", "lavaan.mi", "semPlot"))

library(dplyr)
library(labelled)
library(dagitty)
library(ggdag)
library(ggplot2)
library(gtsummary)
library(flextable)
library(mice)
library(lavaan)
library(lavaan.mi)
library(semPlot)


# Setup 3. Import the raw data: dat_ori ----

url <- paste0("https://raw.githubusercontent.com/profjamal/causality/main/",
              "data/smoking_cohort_demo.csv")

dat_ori <- read.csv(url)

# Offline alternative: dat_ori <- read.csv("data/smoking_cohort.csv")


# Setup 4. Select and rename variables: dat ----

# Use the observed cancer outcome; keep its missing values.

dat <- dat_ori %>%
  select(id, clinic = clinic_id, support = clinic_support,
         depriv = clinic_deprivation,
         age, sex, pack_yr, income_pc,
         cigs_day = cigarettes_per_day, urge = morning_urgency,
         withdraw = withdrawal_score, stop_smoke = cessation,
         abstinent = sustained_abstinence, asbestos = asbestos_exposure,
         lung_ca = lung_cancer)

# Check every selected variable before analysis.

nrow(dat)

colSums(is.na(dat))

md.pattern(dat, plot = FALSE)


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
         clinic = factor(clinic),
         obs = ifelse(is.na(lung_ca), 0, 1),
         status = factor(obs, levels = c(1, 0),
                         labels = c("Observed", "Missing")))

var_label(dat) <- list(
  id = "Participant ID", clinic = "Clinic ID",
  support = "Clinic cessation-support score",
  depriv = "Clinic deprivation score",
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
  lung_ca = "Lung cancer after year 1 through year 20",
  obs = "Cancer outcome observed", status = "Cancer outcome status"
)

head(dat, 10)

# Recheck after recoding and creating variables.

colSums(is.na(dat))

table(dat$lung_ca, useNA = "ifany")

# Participants with any missing selected value.

sum(!complete.cases(dat))

# Missing outcomes remain NA; they are not No cancer.
# Here only lung_ca is incomplete. Review the pattern before choosing a method.


# CAUSAL THINKING ----


# 1. State the causal question using PICO-T ----

# Would baseline cessation reduce later lung cancer? Does the relationship
# differ by asbestos exposure, and is abstinence a possible pathway?
# P: Cohort members aged 30-65 with a smoking history.
# I/E: Baseline cessation (seven-day abstinence).
# C: Continued smoking at baseline.
# O: Lung cancer after year 1 through year 20; some outcomes are missing.
# T: Abstinence in months 2-12 precedes the cancer outcome.


# 2. DAG, adjustment and analysis plan ----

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
  income_1k [pos="-4,3"]
  support [pos="-4,0"]
  depriv [pos="-6,5"]
  dep -> cigs_day; dep -> urge; dep -> withdraw
  dep -> pack_yr; dep -> stop_smoke
  age -> pack_yr; age -> stop_smoke
  age -> abstinent; age -> lung_ca
  income_1k -> dep; income_1k -> stop_smoke
  income_1k -> abstinent; income_1k -> lung_ca
  income_1k -> asbestos; male -> asbestos
  depriv -> income_1k; depriv -> dep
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

# Plan: follow the four SEM steps used in Practical 11.
# Model 1 examines the overall adjusted association within asbestos groups.
# Model 2 adds abstinence to examine the proposed mediating pathway.
# Both retain the dependence measurement model and baseline relationships.
# Use mice() to impute missing lung_ca values, then sem.mi() to fit and pool.
# Keep the original missing values in dat. Interpret results under the MAR assumption.


# ANALYSIS ----


# 1. Describe the data ----


# 1a. Compare participants with observed and missing cancer outcomes ----

tab_obs <- dat %>%
  tbl_summary(by = status,
    include = c(stop_smoke, age, sex, pack_yr, income_pc, asbestos),
    statistic = list(all_continuous() ~ "{mean} ({sd})",
                     income_pc ~ "{median} ({p25}, {p75})")) %>%
  modify_caption("Baseline characteristics by cancer-outcome observation status")

tab_obs

# Group differences can suggest selection; they do not prove MAR or MCAR.

# 1b. Describe the cohort ----

tab_desc <- dat %>%
  tbl_summary(by = stop_smoke,
    include = c(age, sex, pack_yr, income_pc, cigs_day, urge, withdraw,
                asbestos, abstinent, lung_ca, support, depriv),
    statistic = list(all_continuous() ~ "{mean} ({sd})",
                     income_pc ~ "{median} ({p25}, {p75})")) %>%
  add_overall() %>%
  modify_caption("Cohort characteristics and outcomes by baseline smoking status")

tab_desc


# 1c. Compare cancer within asbestos groups ----

tab_ca <- dat %>%
  tbl_strata(strata = asbestos,
    .tbl_fun = ~ .x %>%
      tbl_summary(by = stop_smoke, include = lung_ca,
                  type = lung_ca ~ "categorical",
                  statistic = lung_ca ~ "{n} ({p}%)")) %>%
  modify_caption("Lung cancer by smoking status within each asbestos group")

tab_ca


# 2. Handle missing outcomes before fitting the SEM ----

# The setup identified missing cancer outcomes. Impute and check them first.
# The formula preserves asbestos interactions and uses the dependence indicators.

forms <- list(lung_ca = lung_ca ~ asbestos *
  (stop_smoke + abstinent + age + male + pack_yr + income_1k +
     cigs_day + urge + withdraw) + clinic)

imp <- mice(dat %>% select(-id, -sex, -income_pc, -obs, -status),
            m = 20, maxit = 10, formulas = forms, auxiliary = FALSE,
            seed = 8312, printFlag = FALSE)

imp

# Inspect the trace plot and any logged problems before fitting the SEMs.
# The formula selects the predictors; auxiliary = FALSE prevents extra ones.
# Binary lung_ca uses logistic imputation. Other missing variables need a revised plan.

p_imp <- plot(imp, layout = c(2, 1))

p_imp

imp$loggedEvents

# dat retains the original NAs. sem.mi() fits and pools all 20 imputations.
# MAR is a working assumption; these checks do not prove it.


# 3. Fit and interpret the SEMs ----


# 3a. Specify the models ----

# Model 1: cessation-cancer association without the mediator.

mod0 <- '
  dep =~ cigs_day + urge + withdraw
  income_1k ~ depriv
  dep ~ income_1k + depriv
  pack_yr ~ dep + age
  stop_smoke ~ dep + age + income_1k + support
  lung_ca ~ c(c0, c1)*stop_smoke + age + male + pack_yr + income_1k
'

# Model 2: add the proposed abstinence pathway.

mod1 <- '
  dep =~ cigs_day + urge + withdraw
  income_1k ~ depriv
  dep ~ income_1k + depriv
  pack_yr ~ dep + age
  stop_smoke ~ dep + age + income_1k + support
  abstinent ~ stop_smoke + age + pack_yr + income_1k
  lung_ca ~ stop_smoke + abstinent + age + male + pack_yr + income_1k
'


# 3b. Fit the models ----

# sem.mi() fits and pools all imputations; sem() in Practical 11 used complete data.
# group fits the two asbestos groups together; group.equal keeps loadings equal.

fit0 <- sem.mi(mod0, data = imp, group = "asbestos", group.equal = "loadings",
            ordered = c("stop_smoke", "lung_ca"), estimator = "WLSMV",
            auto.cov.y = FALSE)

fit1 <- sem.mi(mod1, data = imp, group = "asbestos", group.equal = "loadings",
            ordered = c("stop_smoke", "abstinent", "lung_ca"),
            estimator = "WLSMV", auto.cov.y = FALSE)


# 3c. Draw the SEM with estimates ----

# Draw Model 2, which includes the abstinence pathway, for both asbestos groups.

set.seed(8312)
p_sem <- semPaths(fit1, whatLabels = "std", layout = "spring", ask = FALSE,
                  nCharNodes = 0, residuals = TRUE, intercepts = FALSE,
                  thresholds = FALSE, exoVar = FALSE, exoCov = FALSE,
                  edge.color = "black", edge.label.cex = 0.5)

# The plots follow the factor levels: No asbestos, then Yes asbestos.

p_no <- p_sem[[1]]

p_yes <- p_sem[[2]]


# 3d. Read and interpret the results ----

# Read each pooled summary once: convergence, N, scaled fit, loadings and paths.

sum0 <- summary(fit0, standardized = TRUE, ci = TRUE, fit.measures = TRUE,
                 pool.robust = TRUE)

sum0

sum1 <- summary(fit1, standardized = TRUE, ci = TRUE, fit.measures = TRUE,
                 pool.robust = TRUE)

sum1

# Model 1: read cessation -> cancer without conditioning on abstinence.
# Model 2: read cessation -> abstinence, abstinence -> cancer, and the remaining
# cessation -> cancer path. Report each estimate with its pooled 95% CI.
# Ordered outcomes use a probit scale; the diagram shows standardised estimates.


# 4. Compare the asbestos groups ----

# In Model 1, c0 is the No-asbestos path and c1 is the Yes-asbestos path.
# Test their difference directly; do not compare the two subgroup p-values.

test_mod <- lavTestWald.mi(fit0, "c0 == c1")

test_mod

# A small p-value supports different cessation-cancer paths across asbestos groups.
# Otherwise, the evidence for a difference is inconclusive. Read both paths and CIs.


# 5. Interpret the mediator pathway ----

# In Model 2, does cessation predict more abstinence, and does abstinence predict
# lower cancer propensity? Interpret both paths and CIs within each asbestos group.
# The remaining cessation-cancer path accounts for abstinence.
# These probit paths examine the proposed mechanism; they do not give the
# risk-difference ACME or proportion mediated. Do not subtract the two models'
# cessation coefficients or treat a product of probit paths as a risk difference.


# REPORTING ----


# 1. Report the methods and results ----

# Missing data: Report missing counts/percentages and affected participants.
# Methods: State 20 logistic imputations, predictors, interactions, checks and working MAR.
# Estimates, SEs and CIs are pooled; do not report just one imputation.
# Describe observed outcomes,
# the DAG, indicators, adjustment, WLSMV,
# asbestos groups and the equal-loading assumption. Describe the pooled Wald test.
# Results: Report fit, group-specific cessation-cancer estimates, the path-
# difference test, and the two linked abstinence paths with their CIs.


# 2. Answer the opening question ----

# Cessation was associated with __ cancer propensity in each asbestos group.
# There was __ evidence of differing paths on the model's probit scale.
# The abstinence paths were __ with the proposed mediating mechanism.
# These models do not establish a causal risk reduction or a proportion mediated.
# The pooled analysis retains all participants under the imputation assumptions.
# Departures from MAR, unmeasured confounding and shared-clinic effects remain concerns.


# 3. Save tables and figures ----


ft_desc <- as_flex_table(tab_desc) %>%
  fontsize(size = 10, part = "all") %>%
  set_table_properties(layout = "autofit", width = 1)

ft_obs <- as_flex_table(tab_obs) %>%
  fontsize(size = 10, part = "all") %>%
  set_table_properties(layout = "autofit", width = 1)

ft_ca <- as_flex_table(tab_ca) %>%
  fontsize(size = 10, part = "all") %>%
  set_table_properties(layout = "autofit", width = 1)

save_as_docx("Outcome observation status" = ft_obs,
             "Cohort" = ft_desc, "Cancer by asbestos" = ft_ca,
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

ggsave("output/figures/s12_imputation_trace.png", grid::grid.grabExpr(print(p_imp), width = 8, height = 5),
       width = 8, height = 5, dpi = 300, bg = "white")

# Summary: distinguish adjustment, mediation, moderation and measurement.


# END OF MAIN PRACTICAL

# OPTIONAL EXTRAS
# Skip all sections below without affecting the analysis or descriptive tables.


# OPTIONAL: a missingness presentation table

# The main colSums()/md.pattern() checks already identify missing values.
# This table only formats the counts and percentages for display and Word export.

miss <- data.frame(
  Variable = names(dat),
  Missing = colSums(is.na(dat)),
  Percent = round(100 * colMeans(is.na(dat)), 2)
)

tab_miss <- flextable(miss) %>% autofit()

tab_miss

save_as_docx(tab_miss, path = "output/tables/s12_missing_data.docx")


# OPTIONAL: presentation tables from the existing pooled results

# These tables format the summaries and group test already interpreted above.
# They fit no new model and repeat no hypothesis test.

# Present Model 1 estimates ----

res0 <- parameterEstimates.mi(fit0) %>%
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
  add_footer_lines("Pooled across 20 imputations; mediator omitted. Adjusted for age, sex, baseline pack-years and annual income. Coefficients use the probit response scale.")

tab_total

mod_res <- data.frame(Test = "Equal cessation-cancer paths",
                      F = test_mod["F"], df1 = test_mod["df1"],
                      df2 = test_mod["df2"],
                      p = style_pvalue(test_mod["pvalue"]))

tab_mod <- flextable(mod_res) %>%
  set_header_labels(F = "Pooled Wald F", df1 = "Numerator df",
                    df2 = "Denominator df", p = "p-value") %>%
  colformat_double(j = c("F", "df2"), digits = 2) %>%
  autofit() %>%
  set_table_properties(layout = "autofit", width = 1)

tab_mod

# Present Model 2 paths ----

res1 <- parameterEstimates.mi(fit1, standardized = TRUE) %>%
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
  add_footer_lines("b and its CI are unstandardised; Std = Std.all. Estimates and t-based CIs are pooled across 20 imputations. Ordered endogenous paths concern underlying response propensities.")

tab_paths

fm0 <- sum0$fit[c("cfi.scaled", "tli.scaled", "rmsea.scaled", "srmr")]

fm1 <- sum1$fit[c("cfi.scaled", "tli.scaled", "rmsea.scaled", "srmr")]

fit_res <- data.frame(Model = c("1: Mediator omitted", "2: Abstinence pathway"),
                      rbind(fm0, fm1), row.names = NULL)

tab_fit <- flextable(fit_res) %>%
  set_header_labels(cfi.scaled = "Scaled CFI", tli.scaled = "Scaled TLI",
                    rmsea.scaled = "Scaled RMSEA", srmr = "SRMR") %>%
  colformat_double(j = 2:5, digits = 3) %>%
  autofit() %>%
  set_table_properties(layout = "autofit", width = 1)

tab_fit

save_as_docx("Model 1" = tab_total, "Moderation test" = tab_mod,
             "Model 2 paths" = tab_paths, "Model fit" = tab_fit,
             path = "output/tables/s12_sem_results.docx")


# OPTIONAL: challenge the conclusion

# Final exercise: challenge the causal conclusion ----

# Extend the DAG to include an unmeasured common cause U of cessation and cancer.
# Mark U latent and run adjustmentSets() again. What changes?
# Review every raw column: explain its role or why it stays outside the SEM.
# Explain whether observed outcomes and the three dependence indicators solve
# the problem of U. How could missing-outcome selection change the conclusion?
# Revise the conclusion to state what is still uncertain.
# Do not add unmeasured_health_risk as an observed predictor to solve the exercise.
