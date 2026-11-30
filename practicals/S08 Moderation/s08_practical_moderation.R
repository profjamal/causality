# STAT 8311 | Session 8: Moderation and Interaction

# SETUP

# Setup 1. Set the working directory and create folders
# Edit and run this line for your own practical folder:
# setwd("~/STAT8311/S08 Moderation")
getwd()
dir.create("data")
dir.create("output")
dir.create("output/tables")
dir.create("output/figures")

# Setup 2. Install and load packages
# Install once if needed:
# install.packages(c("dplyr", "labelled", "dagitty", "ggdag", "ggplot2",
#                    "gtsummary", "flextable", "emmeans"))
library(dplyr)
library(labelled)
library(dagitty)
library(gtsummary)
library(flextable)
library(emmeans)
library(ggdag)
library(ggplot2)

# Setup 3. Import the raw data: dat_ori
url <- paste0("https://raw.githubusercontent.com/profjamal/causality/main/",
              "data/smoking_cohort_demo.csv")
dat_ori <- read.csv(url)
# If data already in the folder: dat_ori <- read.csv("data/smoking_cohort.csv")

# Setup 4. Select and rename variables: dat
# Use the complete cancer outcome to focus on interaction.
dat <- dat_ori %>%
  dplyr::select(stop_smoke = cessation, lung_ca = lung_cancer_complete,
                asbestos = asbestos_exposure, age, sex, pack_yr, income_pc)

# Setup 5. Set variable labels, values and factor levels: dat
dat <- dat %>%
  mutate(
    stop_smoke = factor(stop_smoke, levels = c(0, 1),
                        labels = c("Continued smoking", "Stopped smoking")),
    lung_ca = factor(lung_ca, levels = c(0, 1), labels = c("No", "Yes")),
    sex = factor(sex, levels = c("female", "male"), labels = c("Female", "Male")),
    asbestos = factor(asbestos, levels = c(0, 1), labels = c("No", "Yes"))
  )

var_label(dat) <- list(
  stop_smoke = "Baseline smoking status",
  lung_ca = "Later lung cancer",
  asbestos = "Previous asbestos exposure",
  age = "Age (years)",
  sex = "Sex",
  pack_yr = "Baseline pack-years",
  income_pc = "Annual income (RM per person)"
)


head(dat, 10)


# ANALYSIS

# Analysis 1. Question and PICO-T
# Causal question: Among people aged 30–65 with a smoking history in the teaching clinic
# cohort, would baseline cessation, compared with continued smoking, reduce lung cancer
# after year 1 through year 20; does the effect differ by prior asbestos exposure on the
# odds-ratio scale?
# PICO-T (I/E is the exposure; no cessation programme is assigned).
# P: People aged 30–65 with a smoking history in the teaching clinic cohort.
# I/E: Baseline cessation (seven-day abstinence at the baseline visit).
# C: Continued smoking at baseline.
# O: Lung cancer.
# T: Cancer after year 1 through year 20.
# Modifier: occupational asbestos exposure before baseline.
#
# Moderation concerns a stronger or weaker effect at different moderator levels.
# State the scale: this practical compares odds ratios.

# Interaction may be numerical x numerical, categorical x categorical,
# or numerical x categorical. The interaction model has the same structure.
# Numerical predictors: report slopes at meaningful values or in each group.
# Categorical predictors: report comparisons within the other variable's groups.
# Here: cessation x asbestos are categorical; lung cancer is the binary outcome.

# Analysis 2. DAG and adjustment plan
# Four analysis steps:
# - Describe cancer by smoking group, overall and within asbestos groups.
# - Fit the adjusted outcome model with interaction.
# - Use emmeans to estimate cessation ORs and compare them.
# - Interpret the comparisons and save the two-panel results table.
# C = age, sex, baseline pack-years and annual income per person.

# Structure A: ordinary causal DAG - identify adjustment with this diagram.
dag <- dagitty('dag {
  stop_smoke [exposure, pos="0,2"]
  lung_ca [outcome, pos="5,0"]
  asbestos [pos="0,-2"]
  C [pos="2,4"]
  stop_smoke -> lung_ca
  asbestos -> lung_ca
  C -> stop_smoke
  C -> asbestos
  C -> lung_ca
}')
plot(dag)
adjustmentSets(dag)
# Adjust for C; include asbestos and its interaction to estimate group effects.
# Do not adjust for subsequent abstinence or smoking in this total-association model.

# Structure B: the product node illustrates the proposed moderation.
# It is calculated from the two variables, not an additional confounder.
# Use Structure A for adjustmentSets(); test interaction in the regression.
# Published proposal: https://doi.org/10.1093/ije/dyac126
dag_int <- dagitty('dag {
  stop_smoke [exposure, pos="0,2"]
  lung_ca [outcome, pos="5,0"]
  asbestos [pos="0,-2"]
  interaction [pos="2,0"]
  C [pos="2,4"]
  stop_smoke -> lung_ca
  asbestos -> lung_ca
  stop_smoke -> interaction
  asbestos -> interaction
  interaction -> lung_ca
  C -> stop_smoke
  C -> asbestos
  C -> lung_ca
}')
plot(dag_int)
# interaction represents stop_smoke × asbestos; the drawing does not prove it exists.

# Analysis 3. Descriptive analysis and presentation table
# 3a. Describe lung cancer in the comparison groups
# Descriptive check 1: overall comparison.
tab_group <- dat %>%
  tbl_summary(
    by = stop_smoke, include = lung_ca,
    type = lung_ca ~ "categorical",
    statistic = all_categorical() ~ "{n} ({p}%)"
  ) %>%
  add_p(test = lung_ca ~ "chisq.test.no.correct") %>%
  modify_caption("Lung cancer by baseline smoking group")
tab_group
# Percentages are within each smoking group; compare the Yes row.

# Descriptive check 2: repeat the comparison within each asbestos group.
tab_cancer <- dat %>%
  tbl_strata(
    strata = asbestos, .header = "**Asbestos: {strata}**",
    .tbl_fun = ~ .x %>%
      tbl_summary(
        by = stop_smoke, include = lung_ca,
        type = lung_ca ~ "categorical",
        statistic = all_categorical() ~ "{n} ({p}%)"
      ) %>%
      add_p(test = lung_ca ~ "chisq.test.no.correct")
  ) %>%
  modify_caption("Lung cancer by smoking status, within each asbestos group")
tab_cancer
# Each column is one smoking–asbestos group; read the Yes row for cancer %.
# These are unadjusted comparisons. Separate p-values do not test interaction.
# Use the interaction model below to compare the effects between asbestos groups.


# 3b. Optional illustration: see within-group differences more clearly
# This extra table and plot are descriptive, not required for the interaction analysis.
# You may skip this block and continue at 3c.
risk <- dat %>%
  group_by(asbestos, stop_smoke) %>%
  summarise(n = n(), cases = sum(lung_ca == "Yes"),
            cancer_pct = 100 * cases / n, .groups = "drop")

comp <- dat %>%
  group_by(asbestos) %>%
  summarise(
    continued = 100 * mean(lung_ca[stop_smoke == "Continued smoking"] == "Yes"),
    stopped = 100 * mean(lung_ca[stop_smoke == "Stopped smoking"] == "Yes"),
    .groups = "drop"
  ) %>%
  mutate(difference = continued - stopped)

ft_risk <- flextable(comp) %>%
  set_header_labels(asbestos = "Asbestos", continued = "Continued: cancer %",
                    stopped = "Stopped: cancer %", difference = "Difference, pp") %>%
  colformat_double(digits = 1) %>%
  autofit() %>%
  add_footer_lines("Difference = continued minus stopped, in percentage points (pp). Unadjusted observed comparisons.")
ft_risk

p_risk <- ggplot(risk, aes(x = stop_smoke, y = cancer_pct, fill = stop_smoke)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = sprintf("%.1f%%", cancer_pct)), vjust = -0.4) +
  facet_wrap(~asbestos, labeller = label_both) +
  expand_limits(y = 40) +
  labs(x = "Baseline smoking status", y = "Participants with lung cancer (%)",
       title = "Compare continued with stopped smoking within each asbestos group") +
  theme_minimal() +
  theme(legend.position = "none")
p_risk
# Compare the two bars WITHIN each panel, then compare those differences.
# Similar cancer percentages among quitters do not mean similar cessation effects.
# These are unadjusted risk differences; they do not test adjusted OR interaction.
# The model below compares adjusted cessation ORs on the odds scale.

# End of optional illustration

# 3c. Describe baseline characteristics
# Mean (SD) for age and pack-years; median (Q1, Q3) for income; n (%) for categories.
tab_desc <- dat %>%
  tbl_summary(
    by = asbestos,
    include = c(age, sex, pack_yr, income_pc),
    statistic = list(all_continuous() ~ "{mean} ({sd})",
                     income_pc ~ "{median} ({p25}, {p75})")
  ) %>%
  add_overall() %>%
  modify_caption("Baseline characteristics by previous asbestos exposure")
tab_desc

# Analysis 4. Analysis and interpretation
# Two core steps: fit and understand the model, then show cessation ORs by asbestos.
# 4a. Fit the adjusted model with interaction
# * includes cessation, asbestos and their interaction.
# family = binomial() fits logistic regression for the binary cancer outcome.
fit <- glm(lung_ca ~ stop_smoke * asbestos + age + sex + pack_yr + income_pc,
           family = binomial(), data = dat)
summary(fit)
# KEY: stop_smoke * asbestos includes stop_smoke + asbestos + stop_smoke:asbestos.
# The interaction row (with :) tests whether the cessation OR differs by asbestos.
# The stop_smoke row alone describes the No-asbestos reference group.
# age, sex, pack_yr and income_pc are the baseline adjustment variables.
# The coefficients are log odds; step 4b presents the easier-to-read ORs.

# 4b. Estimate cessation ORs within each asbestos group
# NEW TOOL: emmeans uses fit; it does not fit another regression.
# summary(fit) gives the cessation coefficient for No asbestos only.
# We now ask: what is the cessation OR in EACH asbestos group?
# emmeans() prepares model-based comparisons; pairs() compares stopped vs continued.
# summary(..., type = "response") shows these comparisons as ORs with CIs.
# These are adjusted comparisons from the same model, not separate subgroup models.
# | asbestos means: do this separately within each asbestos group.
em <- emmeans(fit, ~ stop_smoke | asbestos)
# reverse = TRUE compares stopped with continued smoking (our factor order).
cmp <- pairs(em, reverse = TRUE)
res <- as.data.frame(summary(cmp, type = "response", infer = TRUE, adjust = "none"))
res
# For these logistic-model contrasts, type = "response" gives ORs.
# infer = TRUE includes CIs and tests. These are pointwise 95% Wald CIs.

# Show the two cessation ORs in a simple table.
tab_cess <- flextable(res[, c("asbestos", "odds.ratio", "asymp.LCL", "asymp.UCL")]) %>%
  set_header_labels(asbestos = "Asbestos", odds.ratio = "Cessation OR",
                    asymp.LCL = "Lower 95% CI", asymp.UCL = "Upper 95% CI") %>%
  colformat_double(digits = 2) %>%
  autofit()
tab_cess
# Each OR compares stopped with continued smoking within that asbestos group.
# OR < 1 means lower cancer odds. Read each OR with its CI.
# Use the interaction term in summary(fit) to assess whether the ORs differ.
# Two separate subgroup p-values are not an interaction test.

# Analysis 5. Suggested methods and results
# The core analysis is complete. These commands prepare the fuller paper table.
# 5a. Publication reporting: compare the two cessation ORs
# Compare the asbestos Yes OR with the asbestos No OR.
cmp_int <- pairs(cmp, by = NULL, reverse = TRUE)
res_int <- as.data.frame(summary(cmp_int, type = "response", infer = TRUE,
                                  adjust = "none"))
res_int
p_int <- res_int$p.value
# Ratio of ORs: Yes / No. Null = 1. A CI excluding 1 supports different ORs.
# If inconclusive, report uncertainty; do not conclude equal effects or
# automatically remove interaction. Do not compare separate subgroup p-values.

# 5b. Publication reporting: joint group comparisons
# Order: Continued/No, Stopped/No, Continued/Yes, Stopped/Yes.
groups <- emmeans(fit, ~ stop_smoke * asbestos)
# Row 2 (Stopped/No) is the reference for all three joint comparisons.
cmp_joint <- contrast(groups, "trt.vs.ctrl", ref = 2)
res_joint <- as.data.frame(summary(cmp_joint, type = "response", infer = TRUE,
                                    adjust = "none"))
# Count the four groups independently of the optional illustration.
joint <- dat %>%
  group_by(asbestos, stop_smoke) %>%
  summarise(n = n(), cases = sum(lung_ca == "Yes"),
            cancer_pct = 100 * cases / n, .groups = "drop")
joint$Count <- sprintf("%d/%d (%.1f%%)", joint$cases, joint$n, joint$cancer_pct)
joint$Estimate <- "1.00 (reference)"
joint$Estimate[-2] <- sprintf("%.2f (%.2f to %.2f)", res_joint$odds.ratio,
                              res_joint$asymp.LCL, res_joint$asymp.UCL)

# 5c. Publication reporting: display the full table
# Panel A: all four groups use the SAME reference (Stopped/No).
tab_joint <- flextable(joint[, c("stop_smoke", "asbestos", "Count", "Estimate")]) %>%
  set_header_labels(stop_smoke = "Smoking status", asbestos = "Asbestos",
                    Count = "Cancer cases/N (%)", Estimate = "Adjusted OR (95% CI)") %>%
  fontsize(size = 10, part = "all") %>%
  autofit() %>%
  add_footer_lines("Reference: stopped smoking without asbestos. Counts are observed; ORs are adjusted.")
tab_joint

# Panel B: cessation ORs within groups, followed by their ratio.
effects <- bind_rows(res, res_int) %>%
  select(OR = odds.ratio, Lower = asymp.LCL, Upper = asymp.UCL)
effects$Comparison <- c("Cessation: asbestos No", "Cessation: asbestos Yes",
                         "Interaction: ratio of ORs (Yes / No)")
effects$Estimate <- sprintf("%.2f (%.2f to %.2f)", effects$OR,
                            effects$Lower, effects$Upper)
effects$p <- c("", "", ifelse(p_int < 0.001, "<0.001", sprintf("%.3f", p_int)))
tab_effect <- flextable(effects[, c("Comparison", "Estimate", "p")]) %>%
  set_header_labels(Estimate = "OR / ratio (95% CI)", p = "Interaction p-value") %>%
  fontsize(size = 10, part = "all") %>%
  autofit() %>%
  add_footer_lines(c(
    "Cessation compares stopped with continued smoking. The final row compares these ORs: asbestos Yes / No.",
    "Adjusted for age, sex, baseline pack-years and annual income per person. CI = confidence interval; OR = odds ratio.",
    "Pointwise 95% Wald CIs and Wald tests from emmeans; no multiplicity adjustment. Odds-ratio scale only."
  ))
tab_effect
# Read estimates AND CIs. OR < 1 means lower cancer odds, not risk.
# These model comparisons do not by themselves establish causation.

# Write the methods and results
# Methods: State exposure coding, references, adjustment variables and interaction.
# Group comparisons used emmeans with pointwise 95% Wald CIs and Wald tests.
# Planned comparisons were not adjusted for multiplicity.
# Results: Report joint ORs against the stated common reference.
# Cessation OR without asbestos = __ (95% CI __ to __);
# with asbestos = __ (__ to __); ratio of ORs = __ (__ to __), p = __.

# Analysis 6. Conclusion: answer the question
# Conclusion (answer the question): The cessation–cancer association was
# [stronger / weaker / not clearly different] in those with prior asbestos exposure,
# on the odds-ratio scale. Use the interaction estimate and CI to support this
# answer; a causal interpretation requires the stated assumptions.

# Analysis 7. Save tables and figures
save_as_docx(tab_cess, path = "output/tables/s08_cessation.docx")

# Optional: run these save commands only if you ran step 3b.
# save_as_docx(ft_risk, path = "output/tables/s08_risk_comparison.docx")
# ggsave("output/figures/s08_risk_comparison.png", p_risk,
#        width = 9, height = 5, dpi = 300)

ft_group <- as_flex_table(tab_group) %>%
  fontsize(size = 10, part = "all") %>%
  set_table_properties(layout = "autofit", width = 1)
save_as_docx(ft_group,
             path = "output/tables/s08_groups.docx")
ft_cancer <- as_flex_table(tab_cancer) %>%
  fontsize(size = 10, part = "all") %>%
  set_table_properties(layout = "autofit", width = 1)
save_as_docx(ft_cancer,
             path = "output/tables/s08_cancer_groups.docx")


ft_desc <- as_flex_table(tab_desc) %>%
  fontsize(size = 10, part = "all") %>%
  set_table_properties(layout = "autofit", width = 1)
save_as_docx(ft_desc, path = "output/tables/s08_descriptive.docx")

save_as_docx("A. Joint associations" = tab_joint,
             "B. Cessation associations and interaction" = tab_effect,
             path = "output/tables/s08_results.docx")

p_dag <- ggdag(dag, node = FALSE, text = FALSE) +
  geom_dag_label(aes(label = name), fill = "white", size = 4) +
  theme_dag() +
  scale_x_continuous(expand = expansion(mult = 0.25)) +
  scale_y_continuous(expand = expansion(mult = 0.15))
ggsave("output/figures/s08_dag.png", p_dag, width = 9, height = 6, dpi = 300)

p_int <- ggdag(dag_int, node = FALSE, text = FALSE) +
  geom_dag_label(aes(label = ifelse(name == "interaction",
                                  "stop_smoke × asbestos", name)),
                 fill = "white", size = 4) +
  theme_dag() +
  scale_x_continuous(expand = expansion(mult = 0.25)) +
  scale_y_continuous(expand = expansion(mult = 0.15))
ggsave("output/figures/s08_interaction_dag.png", p_int,
       width = 9, height = 6, dpi = 300)

# End of practical

