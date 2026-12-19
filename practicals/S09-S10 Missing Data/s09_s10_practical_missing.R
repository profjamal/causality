# STAT 8311 | Sessions 9 and 10: Missing Data
# Main analysis: describe missingness, compare complete cases, observation weighting and pooled imputation results.
# Descriptive tables are required; other presentation tables are optional.


# Missing-data strategy:
# Identify -> investigate and justify assumptions -> manage -> evaluate -> report.
# Evaluation includes diagnostics and sensitivity to reasonable alternatives.


# SETUP ----


# Setup 1. Set the working directory and create folders ----

# Edit and run this line for your own practical folder:
# setwd("~/STAT8311/S09-S10 Missing Data")

getwd()
dir.create("data")
dir.create("output")
dir.create("output/tables")
dir.create("output/figures")


# Setup 2. Install and load packages ----

# Install once if needed:
# install.packages(c("dplyr", "labelled", "ggplot2", "gtsummary", "flextable", "mice",
#                    "survey", "dagitty", "ggdag"))

library(dplyr)
library(labelled)
library(ggplot2)
library(gtsummary)
library(flextable)
library(mice)
library(survey)
library(dagitty)
library(ggdag)


# Setup 3. Import the raw data: dat_ori ----

url <- paste0("https://raw.githubusercontent.com/profjamal/causality/main/",
              "data/smoking_cohort_demo.csv")

dat_ori <- read.csv(url)

# Offline: dat_ori <- read.csv("data/smoking_cohort.csv")


# Setup 4. Select and rename variables: dat ----

# lung_ca: 0 = no cancer; 1 = cancer; NA = outcome not observed.
# income_pc: annual household income / members, RM/person/year.
# clinic identifies participants sharing a clinic.

dat <- dat_ori %>%
  dplyr::select(stop_smoke = cessation, lung_ca = lung_cancer,
                age, sex, pack_yr, income_pc,
                asbestos = asbestos_exposure, clinic = clinic_id)

# Check every selected variable before choosing how to handle missing data.

nrow(dat)

colSums(is.na(dat))

round(100 * colMeans(is.na(dat)), 1)

sum(!complete.cases(dat))

md.pattern(dat, plot = FALSE)

# Here the checks identify missing lung_ca only. In real data, any variable
# may be incomplete. If others are missing, revise the plan before modelling.


# Setup 5. Set variable labels, values and factor levels: dat ----

dat <- dat %>%
  mutate(
    stop_smoke = factor(stop_smoke, levels = c(0, 1),
                        labels = c("Continued smoking", "Stopped smoking")),
    lung_ca = factor(lung_ca, levels = c(0, 1), labels = c("No", "Yes")),
    sex = factor(sex, levels = c("female", "male"), labels = c("Female", "Male")),
    asbestos = factor(asbestos, levels = c(0, 1), labels = c("No", "Yes")),
    clinic = factor(clinic),
    obs = ifelse(is.na(lung_ca), 0, 1),
    status = factor(obs, levels = c(1, 0), labels = c("Observed", "Missing"))
  )

var_label(dat) <- list(
  stop_smoke = "Baseline smoking status",
  lung_ca = "Later lung cancer",
  age = "Age (years)",
  sex = "Sex",
  pack_yr = "Baseline pack-years",
  income_pc = "Annual income (RM per person)",
  asbestos = "Previous asbestos exposure",
  clinic = "Clinic ID", obs = "Outcome observed",
  status = "Outcome observation status"
)

# Do not select lung_cancer_complete or unmeasured_health_risk.
# Researchers would not have these hidden values in an actual study.


head(dat, 10)

# Check again: recoding unexpected values can introduce new NAs.

colSums(is.na(dat))

# obs: 1 = observed; 0 = missing. Missing cancer outcomes are not zero.


# CAUSAL THINKING ----


# 1. State the causal question using PICO-T ----

# Causal question: Among people aged 30–65 with a smoking history in the teaching clinic
# cohort, would baseline cessation, compared with continued smoking, reduce lung cancer
# after year 1 through year 20?
# Analysis question: What can we conclude about that effect when some cancer
# outcomes are missing, under the assumptions of each handling method?
# PICO-T (I/E is the exposure; no cessation programme is assigned).
# P: People aged 30–65 with a smoking history in the teaching clinic cohort.
# I/E: Baseline cessation (seven-day abstinence at the baseline visit).
# C: Continued smoking at baseline.
# O: Lung cancer.
# T: Cancer after year 1 through year 20.
#
# Missing cancer outcomes can reduce precision and create selection bias.
# MCAR, MAR and MNAR describe missingness assumptions; data alone cannot prove MAR.
# Compare complete cases, observation weighting and multiple imputation.


# 2. DAG, adjustment and analysis plan ----

# X = stop_smoke; Y = lung_ca; R = obs (outcome observed).
# C = age, sex, previous pack-years and annual income per person.
# C is display shorthand; all named variables remain in the models.
# Use individual nodes to check which members need adjustment.
# obs = 1 means the outcome is observed. U is an unmeasured health-risk cause.

dag <- dagitty('dag {
  stop_smoke [exposure, pos="0,0"]
  lung_ca [outcome, pos="5,0"]
  C [pos="1.5,2"]
  U [latent, pos="3.5,-2"]
  obs [selected, pos="5,-2"]
  C -> stop_smoke
  C -> lung_ca
  C -> obs
  U -> stop_smoke
  U -> lung_ca
  U -> obs
  stop_smoke -> lung_ca
  stop_smoke -> obs
}')

plot(dag)

adjustmentSets(dag)

# U is unmeasured: this DAG has no sufficient measured adjustment set.
# The working models adjust for C; they cannot guarantee removal of bias.
# Weighting/imputation need assumptions about why outcomes are missing.
# Describe missingness, examine observation probabilities and fit the same
# adjusted cancer model using complete cases, observation weights and imputation.
# Inspect imputation diagnostics before comparing ORs and CIs across methods.


# ANALYSIS ----


# 1. Identify missingness ----


# Count observed and missing outcomes ----

# The setup checks identified which variables have missing values.
# Descriptive check 1: count observed and missing cancer outcomes.

table(dat$status)

round(100 * mean(dat$obs == 0), 1)

# 2. Investigate and justify assumptions ----

# Review collection procedures and reasons for missing values.
# Compare observed and missing groups, then justify a working assumption.

# Compare people with and without observed outcomes.
# Income is right-skewed, so use median (Q1, Q3).

tab_desc <- tbl_summary(
  dat, by = status, include = c(stop_smoke, age, sex, pack_yr, income_pc),
  statistic = list(all_continuous() ~ "{mean} ({sd})",
                   income_pc ~ "{median} ({p25}, {p75})")
) %>%
  modify_caption("Characteristics by outcome observation status")

tab_desc


# Use MAR as a working assumption for the weighting and imputation analyses.
# Explain whether the recorded predictors could account for missingness.
# md.pattern() and group comparisons cannot establish MAR or exclude MNAR.

# MCAR: missingness is independent of observed and unseen information.
# MAR: given observed predictors, missingness is independent of the unseen outcome.
# MNAR: dependence on unseen information remains after using observed predictors.
# These descriptive checks cannot establish MAR or distinguish MAR from MNAR.
# U affects cancer and observation in this cohort, so measured predictors may
# not fully explain missingness. Discuss reasons for missing outcomes.


# 3. Manage missingness and estimate the association ----


# 3a. Method 1: fit the outcome model in complete cases ----

dat_cc <- dat %>% filter(obs == 1)

nrow(dat_cc)

# Compare nrow(dat) and nrow(dat_cc): how many outcomes are unavailable?
# survey allows for shared clinics; ~1 gives equal participant weights.

des_cc <- svydesign(ids = ~clinic, weights = ~1, data = dat_cc)

fit_cc <- svyglm(lung_ca ~ stop_smoke + age + sex + pack_yr + income_pc,
                 family = quasibinomial(), design = des_cc)

exp(cbind(OR = coef(fit_cc), confint(fit_cc)))


# Read the OR and CI. Complete-case validity depends on the selection process;
# it does not always require MCAR, and it is not guaranteed here.


# 3b. Method 2: model observation, calculate weights and fit the weighted model ----

# Model observation using information available for ALL participants.
# Do not include lung_ca, which is missing for the very people being modelled.

fit_obs <- glm(obs ~ stop_smoke + age + sex + pack_yr + income_pc + clinic,
               family = binomial(), data = dat)

dat$pr_obs <- predict(fit_obs, type = "response")

summary(dat$pr_obs)

dat$wt <- 1 / dat$pr_obs

dat_cc$wt <- dat$wt[dat$obs == 1]

summary(dat_cc$wt)

# People less likely to have an observed outcome receive greater weight.
# Very low observation probabilities and large weights can cause instability.

des_wt <- svydesign(ids = ~clinic, weights = ~wt, data = dat_cc)

fit_wt <- svyglm(lung_ca ~ stop_smoke + age + sex + pack_yr + income_pc,
                 family = quasibinomial(), design = des_wt)

exp(cbind(OR = coef(fit_wt), confint(fit_wt)))


# These are observation weights, not exposure propensity weights.
# Validity needs adequate observation probabilities and a suitable observation model.
# quasibinomial avoids the fractional-weight binomial warning.


# 3c. Method 3: impute, fit the same model in each dataset and pool ----

# Include the analysis variables and measured auxiliary predictors.
# clinic is a factor, allowing different imputation intercepts by clinic.
# Exclude obs/status: obs=0 identifies exactly the people whose outcome is NA.
# Select imputation inputs from the prepared dat.

dat_mi <- dat %>%
  dplyr::select(lung_ca, stop_smoke, age, sex, pack_yr, income_pc,
                asbestos, clinic)

# mice chooses logistic imputation for this binary factor; other fields are complete.

imp <- mice(dat_mi, m = 20, maxit = 10, seed = 8310, printFlag = FALSE)

imp$method

imp$loggedEvents

# Inspect any logged events; they may indicate collinearity or fitting problems.
# Inspect diagnostics before proceeding.

p2 <- plot(imp, layout = c(2, 1))

p2

# Look for mixing without persistent drift or separation.
# These summaries use factor codes, not cancer-risk estimates.
# Only lung_ca is incomplete, so there is no multivariable feedback loop.
# A good trace or no logged events does not establish MAR or model validity.

# Fit the same outcome model in each imputed dataset.

fits <- list()

for (i in seq_len(imp$m)) {
  dat_imp <- complete(imp, i)
  des_mi <- svydesign(ids = ~clinic, weights = ~1, data = dat_imp)
  fits[[i]] <- svyglm(
    lung_ca ~ stop_smoke + age + sex + pack_yr + income_pc,
    family = quasibinomial(), design = des_mi
  )
}

# Pool the coefficients and uncertainty, not the datasets or ORs.

fit_mi <- as.mira(fits)

pooled <- pool(fit_mi)

summary(pooled, conf.int = TRUE, exponentiate = TRUE)


# pool() combines coefficients and uncertainty using Rubin's rules.
# exponentiate = TRUE presents the pooled ORs and their 95% CIs.
# Twenty imputations are for class; check adequacy and stability in real work.


# 4. Evaluate diagnostics and sensitivity ----

# Diagnostics: review observation probabilities, weights, imputation methods,
# logged events and traces already shown above. Investigate problems first.
# Sensitivity to method choice: compare ORs, CIs and sample sizes across methods.
# Similar estimates do not establish MAR.
# Sensitivity to missingness assumptions asks what would change if unseen
# outcomes differed from the MAR predictions; this needs specified scenarios.
# Comparing these three methods does not test those MNAR scenarios.
# Report which alternatives were examined and which remain unassessed.


# REPORTING ----


# 1. Report the methods and results ----

# Methods: Describe the missing variable, number/percentage missing and reasons.
# Explain the working missingness assumption and the information supporting it.
# State the analysis, observation and imputation predictors; report diagnostics.
# Separate diagnostic findings from sensitivity comparisons.
# Describe alternatives actually examined; do not claim that MAR was tested.
# Results: Missing outcomes = __ of __ (__%).
# Complete-case OR = __ (95% CI __ to __).
# Weighted OR = __ (95% CI __ to __).
# MI OR = __ (95% CI __ to __).


# 2. Answer the opening question ----

# Conclusion (answer the question): Accounting for missing outcomes using __,
# cessation was associated with __ cancer odds compared with continued smoking.
# The results were [consistent with a protective effect / inconclusive], under __
# assumptions. Explain how missingness affects confidence in this causal answer.
# Neither imputation nor weighting guarantees removal of unmeasured bias.
# Never use hidden simulation truth to fill missing outcomes.


# 3. Save tables and figures ----

ft_desc <- as_flex_table(tab_desc) %>%
  set_table_properties(layout = "autofit", width = 1)

save_as_docx(ft_desc, path = "output/tables/s09_s10_descriptive.docx")

ggsave("output/figures/s09_s10_imputation_trace.png",
       grid::grid.grabExpr(print(p2), width = 7, height = 4),
       width = 7, height = 4, dpi = 300, bg = "white")


p_dag <- ggdag(dag, node = FALSE, text = FALSE) +
  geom_dag_label(aes(label = name), fill = "white", size = 4) +
  theme_dag() +
  scale_x_continuous(expand = expansion(mult = 0.25)) +
  scale_y_continuous(expand = expansion(mult = 0.15))

ggsave("output/figures/s09_s10_dag.png", p_dag, width = 7, height = 5, dpi = 300)


# END OF MAIN PRACTICAL

# OPTIONAL EXTRAS
# Skip all sections below without affecting the analysis or descriptive tables.


# OPTIONAL: a plot of missingness by smoking group

miss <- dat %>%
  group_by(stop_smoke) %>%
  summarise(n = n(), missing = sum(obs == 0),
            missing_pct = 100 * mean(obs == 0), .groups = "drop")

miss

p1 <- ggplot(miss, aes(x = stop_smoke, y = missing_pct)) +
  geom_col(fill = "steelblue") +
  labs(x = "Baseline smoking status", y = "Cancer outcomes missing (%)") +
  theme_minimal()

p1

ggsave("output/figures/s09_s10_missing.png", p1,
       width = 6, height = 4, dpi = 300)


# OPTIONAL: regression tables and a combined presentation table

t_cc <- tbl_regression(fit_cc, exponentiate = TRUE, include = stop_smoke,
                       show_single_row = stop_smoke) %>%
  modify_caption("Complete cases: cessation vs continued smoking")

t_cc

t_wt <- tbl_regression(fit_wt, exponentiate = TRUE, include = stop_smoke,
                       show_single_row = stop_smoke) %>%
  modify_caption("Observation weighting: cessation vs continued smoking")

t_wt

t_mi <- tbl_regression(fit_mi, exponentiate = TRUE, include = stop_smoke,
                       show_single_row = stop_smoke) %>%
  modify_caption("Multiple imputation: cessation vs continued smoking")

t_mi

ft_desc <- as_flex_table(tab_desc)

ft_cc <- as_flex_table(t_cc) %>%
  set_table_properties(layout = "autofit", width = 1)

ft_wt <- as_flex_table(t_wt) %>%
  set_table_properties(layout = "autofit", width = 1)

ft_mi <- as_flex_table(t_mi) %>%
  set_table_properties(layout = "autofit", width = 1)

save_as_docx("Characteristics by outcome observation" = ft_desc,
             "Complete cases" = ft_cc, "Observation weighted" = ft_wt,
             "Multiple imputation" = ft_mi,
             path = "output/tables/s09_s10_results.docx")



res <- bind_rows(t_cc$table_body, t_wt$table_body, t_mi$table_body) %>%
  filter(!is.na(estimate)) %>%
  mutate(Method = c("Complete cases", "Observation weighted", "Multiple imputation"),
         N = c(nrow(dat_cc), nrow(dat_cc), nrow(dat)),
         OR_CI = sprintf("%.2f (%.2f–%.2f)", estimate, conf.low, conf.high),
         p = style_pvalue(p.value, digits = 2)) %>%
  select(Method, N, OR_CI, p)

tab_compare <- flextable(res) %>%
  set_header_labels(N = "Analysed n", OR_CI = "Adjusted OR (95% CI)", p = "p-value") %>%
  autofit() %>%
  set_table_properties(layout = "autofit", width = 1) %>%
  add_footer_lines(c(
    "Cessation vs continued smoking. All models adjust for age, sex, pack-years and annual income.",
    "Uncertainty allows for shared clinics; MI uses Rubin pooling. Its n includes imputed cancer outcomes.",
    "OR = odds ratio; CI = confidence interval."
  ))

tab_compare

save_as_docx(tab_compare, path = "output/tables/s09_s10_comparison.docx")
