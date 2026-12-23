# STAT 8311 | Session 11: Structural Equation Modelling
# Main analysis: specify mod, fit with sem(), draw with semPaths(), then read summary(fit).
# Descriptive tables are required; other presentation tables are optional.
# Nicotine dependence is represented by three indicators and related to cessation.


# THE PROBLEM ----

# Nicotine dependence is not directly measured; three indicators help represent it.


# QUESTION AND CAUSAL STRUCTURE ----

# 1. State the causal question using PICO-T ----
# Causal question: Would lower longstanding nicotine dependence increase cessation?
# P: People aged 30–65 with a smoking history in the teaching cohort.
# I/E: Longstanding nicotine dependence, represented by three baseline indicators.
# C: Lower versus higher dependence on the model scale.
# O: Baseline smoking cessation.
# T: Baseline visit; the indicators describe dependence before baseline cessation.
# Analysis question: Is higher dependence associated with less cessation?

# Working DAG: dependence -> cessation; income is a common cause.

# Proposed minimal adjustment: income; age also predicts cessation.

# ANALYSIS PLAN ----

# Specify, fit, draw and interpret a latent-dependence SEM for cessation.
# Variables: cigs_day, urge and withdraw measure dep; stop_smoke, income and age are model variables.
# Draw and check the DAG after loading the packages below.


# SETUP ----


# Setup 1. Set the working directory and create folders ----

# Edit and run for your own folder:
# setwd("~/STAT8311/S11 SEM")

getwd()
dir.create("data")
dir.create("output")
dir.create("output/tables")
dir.create("output/figures")


# Setup 2. Install and load packages ----

# Install once if needed:
# install.packages(c("dplyr", "labelled", "dagitty", "ggdag", "ggplot2",
#                    "gtsummary", "flextable", "mice", "lavaan", "semPlot"))

library(dplyr)
library(labelled)
library(dagitty)
library(ggdag)
library(ggplot2)
library(gtsummary)
library(flextable)
library(mice)
library(lavaan)
library(semPlot)


# Setup 3. Import the raw data: dat_ori ----

url <- paste0("https://raw.githubusercontent.com/profjamal/causality/main/",
              "data/smoking_cohort_demo.csv")

dat_ori <- read.csv(url)

# Offline alternative: dat_ori <- read.csv("data/smoking_cohort.csv")


# Setup 4. Select and rename variables: dat ----

dat <- dat_ori %>%
  select(stop_smoke = cessation, cigs_day = cigarettes_per_day,
         urge = morning_urgency, withdraw = withdrawal_score,
         age, pack_yr, income_pc)

# Check every selected variable before analysis.

nrow(dat)

colSums(is.na(dat))

md.pattern(dat, plot = FALSE)


# Setup 5. Set variable labels, values and factor levels: dat ----

dat <- dat %>%
  mutate(stop_smoke = factor(stop_smoke, levels = c(0, 1),
                            labels = c("Continued smoking", "Stopped smoking")),
         income_1k = income_pc / 1000)

var_label(dat) <- list(
  stop_smoke = "Baseline smoking status",
  cigs_day = "Cigarettes/day before baseline cessation",
  urge = "Morning urgency score (0–10)",
  withdraw = "Withdrawal score (0–20)",
  age = "Age (years)",
  pack_yr = "Baseline pack-years",
  income_pc = "Annual income (RM per person)",
  income_1k = "Annual income (RM1,000 per person)"
)

head(dat, 10)

# Recheck after recoding and creating variables.

colSums(is.na(dat))

# Participants with any missing selected value.

sum(!complete.cases(dat))

# These selected variables are complete; no imputation is needed.
# Cancer is not in this model: its missing values do not require exclusions here.


# Draw the planned DAG and check adjustment ----

dag <- dagitty('dag {
  dep [exposure, latent, pos="0,1"]
  cigs_day [pos="-3,3"]
  urge [pos="0,3"]
  withdraw [pos="3,3"]
  stop_smoke [outcome, pos="4,-1"]
  pack_yr [pos="-3,-1"]
  age [pos="0,-3"]
  income_1k [pos="4,1"]
  dep -> cigs_day
  dep -> urge
  dep -> withdraw
  dep -> stop_smoke
  dep -> pack_yr
  age -> stop_smoke
  age -> pack_yr
  income_1k -> dep
  income_1k -> stop_smoke
}')

plot(dag)

adjustmentSets(dag)


# ANALYSIS ----


# 1. Describe the data ----

tab_desc <- dat %>%
  tbl_summary(
    by = stop_smoke)

tab_desc

tab_desc <- dat %>%
  tbl_summary(
    by = stop_smoke,
    include = c(cigs_day, urge, withdraw, age, pack_yr, income_1k),
    statistic = list(all_continuous() ~ "{mean} ({sd})",
                     income_1k ~ "{median} ({p25}, {p75})")
  ) %>%
  add_overall() %>%
  add_p() |> 
  modify_caption("Dependence indicators and baseline characteristics by smoking status")

tab_desc


# 2. Fit and interpret the SEM ----


# 2a. Specify the model ----

mod <- '
  dep =~ cigs_day + urge + withdraw
  dep ~ income_1k
  pack_yr ~ dep + age
  stop_smoke ~ dep + age + income_1k
'


# 2b. Fit the model ----

fit <- sem(mod, data = dat, ordered = "stop_smoke", estimator = "WLSMV",
           auto.cov.y = FALSE, missing = "listwise")


# 2c. Draw the SEM with estimates ----

p_sem <- semPaths(fit, whatLabels = "std", nCharNodes = 0,
                  residuals = TRUE, intercepts = FALSE, thresholds = FALSE,
                  exoVar = FALSE)


# 2d. Read and interpret the results ----

summary(fit, standardized = TRUE, fit.measures = TRUE, rsquare = TRUE,
        ci = TRUE)

# Read once: convergence and N, model fit, loadings, paths, then R-square.
# For model fit, read the Scaled column where available.


# REPORTING ----


# 1. Report the methods and results ----

# Missing data: Report missing counts/percentages and affected participants.
# The setup checks found no missing selected values, so all participants were used.
# No records were removed because of missing values in unselected columns.
# Methods: Describe indicators, structural paths, WLSMV and model-fit assessment.
# Results: Report fit indices, loadings and the dependence–cessation path with its CI.


# 2. Answer the opening question ----

# Higher dependence was associated with __ cessation propensity, accounting for age and income.
# Baseline data do not establish that reducing dependence would cause cessation.

# 3. Save tables and figures ----


ft_desc <- as_flex_table(tab_desc) %>%
  fontsize(size = 10, part = "all") %>%
  set_table_properties(layout = "autofit", width = 1)

save_as_docx(ft_desc, path = "output/tables/s11_descriptive.docx")

p_dag <- ggdag(dag, node = FALSE, text = FALSE) +
  geom_dag_label(aes(label = name), fill = "white", size = 3.5) +
  theme_dag() +
  scale_x_continuous(expand = expansion(mult = 0.2)) +
  scale_y_continuous(expand = expansion(mult = 0.15))

ggsave("output/figures/s11_structure.png", p_dag, width = 10, height = 7, dpi = 300)

p_sem <- qgraph::qgraph(p_sem, filetype = "png", filename = "output/figures/s11_sem_estimates",
               width = 10, height = 7)

# Summary: specify, fit and draw, then interpret and answer the question.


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

save_as_docx(tab_miss, path = "output/tables/s11_missing_data.docx")


# OPTIONAL: presentation tables for display and Word export

# The summary above is sufficient for interpretation.
# These tables format the same results; no model is fitted or tested again.

fm <- fitMeasures(fit, c("cfi.scaled", "tli.scaled", "rmsea.scaled", "srmr"))

fit_res <- data.frame(Measure = c("Scaled CFI", "Scaled TLI", "Scaled RMSEA", "SRMR"),
                      Value = as.numeric(fm))

tab_fit <- flextable(fit_res) %>%
  colformat_double(digits = 3) %>%
  autofit()

tab_fit

res <- parameterEstimates(fit, standardized = TRUE) %>%
  filter(op %in% c("=~", "~")) %>%
  mutate(Path = paste(lhs, op, rhs),
         CI = ifelse(se == 0, "Fixed",
                     paste(round(ci.lower, 3), "to", round(ci.upper, 3))),
         p = style_pvalue(pvalue)) %>%
  select(Path, b = est, CI, Std = std.all, p)

tab_sem <- flextable(res) %>%
  set_header_labels(b = "Estimate (b)", CI = "95% CI for b",
                    Std = "Standardised", p = "p-value") %>%
  colformat_double(j = c("b", "Std"), digits = 3) %>%
  fontsize(size = 10, part = "all") %>%
  autofit() %>%
  add_footer_lines(c(
    "b and its 95% CI are unstandardised; Standardised = Std.all. CIs use robust-SE Wald calculations.",
    "The first unstandardised loading is fixed at 1 to set the latent scale; it has no estimated CI or p-value."
  ))

tab_sem


save_as_docx("Model fit" = tab_fit, "Loadings and paths" = tab_sem,
             path = "output/tables/s11_sem_results.docx")
