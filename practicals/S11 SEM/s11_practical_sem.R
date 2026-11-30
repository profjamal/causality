# STAT 8311 | Session 11: Structural Equation Modelling
# Nicotine dependence is represented by three indicators and related to cessation.

# SETUP

# Setup 1. Set the working directory and create folders
# Edit and run for your own folder:
# setwd("~/STAT8311/S11 SEM")
getwd()
dir.create("data")
dir.create("output")
dir.create("output/tables")
dir.create("output/figures")

# Setup 2. Install and load packages
# Install once if needed:
# install.packages(c("dplyr", "labelled", "dagitty", "ggdag", "ggplot2",
#                    "gtsummary", "flextable", "lavaan"))
library(dplyr)
library(labelled)
library(dagitty)
library(ggdag)
library(ggplot2)
library(gtsummary)
library(flextable)
library(lavaan)

# Setup 3. Import the raw data: dat_ori
url <- paste0("https://raw.githubusercontent.com/profjamal/causality/main/",
              "data/smoking_cohort_demo.csv")
dat_ori <- read.csv(url)
# Offline alternative: dat_ori <- read.csv("data/smoking_cohort.csv")

# Setup 4. Select and rename variables: dat
dat <- dat_ori %>%
  select(stop_smoke = cessation, cigs_day = cigarettes_per_day,
         urge = morning_urgency, withdraw = withdrawal_score,
         age, pack_yr, income_pc)

# Setup 5. Set variable labels, values and factor levels: dat
dat <- dat %>%
  mutate(stop_smoke = factor(stop_smoke, levels = c(0, 1),
                            labels = c("Continued smoking", "Stopped smoking")),
         income_10k = income_pc / 10000)
var_label(dat) <- list(
  stop_smoke = "Baseline smoking status",
  cigs_day = "Cigarettes/day before baseline cessation",
  urge = "Morning urgency score (0–10)",
  withdraw = "Withdrawal score (0–20)",
  age = "Age (years)",
  pack_yr = "Baseline pack-years",
  income_pc = "Annual income (RM per person)",
  income_10k = "Annual income (RM10,000 per person)"
)
head(dat, 10)

# ANALYSIS

# Analysis 1. Question and PICO-T
# Causal question: Would lower longstanding nicotine dependence increase cessation?
# P: People aged 30–65 with a smoking history in the teaching cohort.
# E: Longstanding nicotine dependence, represented by three baseline indicators.
# C: Lower versus higher dependence on the model scale.
# O: Baseline smoking cessation.
# T: Baseline visit; the indicators describe dependence before baseline cessation.
# Analysis question: Is higher dependence associated with less cessation?
# Baseline measurements cannot establish the effect of reducing dependence.

# Analysis 2. Structure and analysis plan
# dep is a latent (unobserved) construct; cigs_day, urge and withdraw are indicators.
# Plan: describe the data, specify one SEM, fit it, assess fit, then read its paths.
# Age and annual income are baseline adjustment variables for cessation.
# Pack-years is modelled as a consequence of longstanding dependence and age;
# it is not added to the cessation equation as a confounder in this structure.
dag <- dagitty('dag {
  dep [latent, pos="0,1"]
  cigs_day [pos="-3,3"]
  urge [pos="0,3"]
  withdraw [pos="3,3"]
  stop_smoke [pos="4,-1"]
  pack_yr [pos="-3,-1"]
  age [pos="0,-3"]
  income_10k [pos="4,1"]
  dep -> cigs_day
  dep -> urge
  dep -> withdraw
  dep -> stop_smoke
  dep -> pack_yr
  age -> stop_smoke
  age -> pack_yr
  income_10k -> dep
  income_10k -> stop_smoke
}')
plot(dag)
# This diagram records assumptions; it does not establish them.

# Analysis 3. Descriptive analysis and presentation table
tab_desc <- dat %>%
  tbl_summary(
    by = stop_smoke,
    include = c(cigs_day, urge, withdraw, age, pack_yr, income_pc),
    statistic = list(all_continuous() ~ "{mean} ({sd})",
                     income_pc ~ "{median} ({p25}, {p75})")
  ) %>%
  add_overall() %>%
  modify_caption("Dependence indicators and baseline characteristics by smoking status")
tab_desc
# Compare the three indicator values between groups. These are descriptive comparisons.

# Analysis 4. SEM analysis and interpretation
# 4a. Specify the model
# =~ defines a latent variable through its indicators; ~ defines a regression.
mod <- '
  dep =~ cigs_day + urge + withdraw
  dep ~ income_10k
  pack_yr ~ dep + age
  stop_smoke ~ dep + age + income_10k
'
# The first line is the measurement component; the remaining lines are structural.
# Higher values of all three indicators represent greater nicotine dependence.

# 4b. Fit the model
fit <- sem(mod, data = dat, ordered = "stop_smoke", estimator = "WLSMV",
           auto.cov.y = FALSE)
# ordered identifies the binary outcome; WLSMV handles it as categorical.
# auto.cov.y = FALSE keeps unlisted residual covariances fixed at zero.
summary(fit, standardized = TRUE, fit.measures = TRUE, rsquare = TRUE)

# 4c. Check convergence and model fit
lavInspect(fit, "converged")
# Continue interpreting only if this is TRUE and estimation has no unresolved warnings.
fm <- fitMeasures(fit, c("cfi.scaled", "tli.scaled", "rmsea.scaled", "srmr"))
fm
fit_res <- data.frame(Measure = c("Scaled CFI", "Scaled TLI", "Scaled RMSEA", "SRMR"),
                      Value = as.numeric(fm))
tab_fit <- flextable(fit_res) %>%
  colformat_double(digits = 3) %>%
  autofit()
tab_fit
# CFI/TLI near 1 and small RMSEA/SRMR suggest better fit; consider them together.
# TLI may be slightly above 1. Good fit does not prove causation.

# 4d. Present and interpret the loadings and structural paths
# parameterEstimates() extracts the numbers from fit; it does not fit another model.
res <- parameterEstimates(fit, standardized = TRUE) %>%
  filter(op %in% c("=~", "~")) %>%
  mutate(Path = paste(lhs, op, rhs),
         CI = ifelse(se == 0, "Fixed",
                     paste(round(ci.lower, 3), "to", round(ci.upper, 3))),
         p = style_pvalue(pvalue)) %>%
  select(Path, b = est, CI, Std = std.all, p)
res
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
# First read the =~ rows: do all three indicators reflect dependence in the expected direction?
# Then read stop_smoke ~ dep: a negative coefficient indicates less cessation
# propensity at higher dependence, accounting for age and income.
# This is a probit coefficient, NOT an OR, risk difference or percentage change.
# Other ~ rows describe the baseline relationships included in the model.

# Analysis 5. Suggested methods and results
# Methods: One SEM linked nicotine dependence to three indicators and to baseline
# cessation, with the specified age, income and pack-year relationships.
# Cessation was binary; estimation used WLSMV. Report fit indices and path CIs.
# Results: Standardised loadings were __, __ and __. Scaled CFI = __,
# TLI = __, RMSEA = __ and SRMR = __. The dependence–cessation path was
# b = __ (95% CI __ to __), with standardised coefficient __.

# Analysis 6. Conclusion: answer the question
# Higher dependence was associated with [lower / higher / uncertain] cessation
# propensity, accounting for age and income. The findings [support / do not
# clearly support] the proposed relationship. These baseline data do not show
# that an intervention reducing dependence would cause cessation.

# Analysis 7. Save tables and figures
ft_desc <- as_flex_table(tab_desc) %>%
  fontsize(size = 10, part = "all") %>%
  set_table_properties(layout = "autofit", width = 1)
save_as_docx(ft_desc, path = "output/tables/s11_descriptive.docx")
save_as_docx("Model fit" = tab_fit, "Loadings and paths" = tab_sem,
             path = "output/tables/s11_sem_results.docx")
p_dag <- ggdag(dag, node = FALSE, text = FALSE) +
  geom_dag_label(aes(label = name), fill = "white", size = 3.5) +
  theme_dag() +
  scale_x_continuous(expand = expansion(mult = 0.2)) +
  scale_y_continuous(expand = expansion(mult = 0.15))
ggsave("output/figures/s11_structure.png", p_dag, width = 10, height = 7, dpi = 300)

# Summary: define the measurement model, fit the SEM, assess fit, read the paths,
# and answer the question without treating good model fit as proof of causation.
# End of practical
