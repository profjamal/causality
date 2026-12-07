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
#                    "gtsummary", "flextable"))
library(dplyr)
library(labelled)
library(dagitty)
library(gtsummary)
library(flextable)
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
# Plan: describe the groups, fit the interaction model, then show the
# cessation OR with each asbestos group as the reference.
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
# 4a. Fit the adjusted model with interaction
fit <- glm(lung_ca ~ stop_smoke * asbestos + age + sex + pack_yr + income_pc,
           family = binomial(), data = dat)
summary(fit)
# * includes stop_smoke + asbestos + stop_smoke:asbestos.
# Read the interaction row (with :) to assess whether the cessation ORs differ.
# The stop_smoke coefficient alone describes the No-asbestos reference group.
# A small interaction p-value supports different ORs; a large one is inconclusive.
# Keep the interaction in both versions below to describe this model.

# 4b. Show the cessation OR without asbestos
# exponentiate = TRUE presents odds ratios instead of log-odds coefficients.
tab_no <- tbl_regression(fit, exponentiate = TRUE, include = stop_smoke) %>%
  modify_caption("Cessation vs continued smoking: no asbestos exposure")
tab_no

# 4c. Show the cessation OR with asbestos
# relevel() changes the reference; update() repeats the same model formula.
fit_yes <- update(fit, data = dat %>%
                    mutate(asbestos = relevel(asbestos, ref = "Yes")))
tab_yes <- tbl_regression(fit_yes, exponentiate = TRUE, include = stop_smoke) %>%
  modify_caption("Cessation vs continued smoking: asbestos exposure")
tab_yes
# Both fits use everyone and retain the interaction. Only the reference changes.
# The change is inside update(), so dat keeps its original labels and levels.
# Each OR compares stopped with continued smoking within that asbestos group.
# OR < 1 means lower cancer odds; read each OR with its 95% CI.
# Use the interaction test in 4a, not the two subgroup p-values, to compare ORs.



# 4d. OPTIONAL: combine the findings into one presentation table ----

# The tables above are sufficient for interpretation.
# Skip this block and continue at Analysis 5 if you do not need a combined table.
# This repeats the same model with income expressed per RM1,000.

dat <- dat %>%
  mutate(income_1k = income_pc / 1000)
var_label(dat$income_1k) <- "Annual income (RM1,000 per person)"

fit_tab <- glm(
  lung_ca ~ stop_smoke * asbestos + age + sex + pack_yr + income_1k,
  family = binomial(), data = dat
)

fit_tab_yes <- update(
  fit_tab,
  data = dat %>% mutate(asbestos = relevel(asbestos, ref = "Yes"))
)

# Extract the estimates already prepared by gtsummary.
x <- tbl_regression(fit_tab, exponentiate = TRUE)$table_body %>%
  filter(!is.na(estimate))

y <- tbl_regression(fit_tab_yes, exponentiate = TRUE)$table_body %>%
  filter(variable == "stop_smoke", !is.na(estimate))

res <- bind_rows(
  filter(x, variable == "stop_smoke"),
  y,
  filter(x, variable == "stop_smoke:asbestos"),
  filter(x, variable %in% c("age", "sex", "pack_yr", "income_1k"))
)

res <- res %>%
  mutate(
    Term = c("Cessation, asbestos No",
             "Cessation, asbestos Yes",
             "Interaction: ratio of ORs (Yes / No)",
             "Age, per year", "Sex, male vs female",
             "Pack-years, per pack-year", "Income, per RM 1,000"),
    OR_CI = sprintf("%.2f (%.2f–%.2f)", estimate, conf.low, conf.high),
    p = style_pvalue(p.value, digits = 2)
  ) %>%
  select(Term, OR_CI, p)

# Display the combined table; highlight the interaction row.
tab_result <- flextable(res) %>%
  set_header_labels(OR_CI = "Adjusted OR (95% CI)", p = "p-value") %>%
  bold(i = 3, part = "body") %>%
  bg(i = 3, bg = "#FFF2CC", part = "body") %>%
  autofit() %>%
  set_table_properties(layout = "autofit", width = 1) %>%
  add_footer_lines(c(
    "Cessation compares stopped with continued smoking within each asbestos group.",
    "The model includes both main effects and their interaction. The asbestos main-effect row is omitted here.",
    "OR = odds ratio; CI = confidence interval. CIs: profile likelihood; p-values: Wald tests."
  ))
tab_result

# End of optional presentation table

# Analysis 5. Suggested methods and results
# Methods: Logistic regression included cessation, asbestos, their interaction,
# and baseline age, sex, pack-years and annual income per person.
# Repeating the model with the other asbestos reference gave its cessation OR.
# Results: The cessation OR was __ (95% CI __ to __) without asbestos and
# __ (95% CI __ to __) with asbestos; interaction p = __ from summary(fit).
# Tables use profile-likelihood CIs; summary(fit) gives a Wald interaction test.

# Analysis 6. Conclusion: answer the question
# Conclusion (answer the question): The cessation–cancer association was
# [stronger / weaker / not clearly different] in those with prior asbestos exposure,
# on the odds-ratio scale. Support this answer with both ORs, their CIs and
# the interaction test; a causal interpretation requires the stated assumptions.

# Analysis 7. Save tables and figures
# Optional: run these save commands only if you ran step 3b.
# save_as_docx(ft_risk, path = "output/tables/s08_risk_comparison.docx")
# ggsave("output/figures/s08_risk_comparison.png", p_risk,
#        width = 9, height = 5, dpi = 300)

save_as_docx(as_flex_table(tab_group), path = "output/tables/s08_groups.docx")
save_as_docx(as_flex_table(tab_cancer), path = "output/tables/s08_cancer_groups.docx")
save_as_docx(as_flex_table(tab_desc), path = "output/tables/s08_descriptive.docx")

# Optional: save the combined table only if you ran step 4d.
# save_as_docx(tab_result, path = "output/tables/s08_combined_results.docx")

# Convert the two regression tables and save them together to Word.
save_as_docx(as_flex_table(tab_no), as_flex_table(tab_yes),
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

# Summary: fit the interaction, show each group OR, and answer the question.
# End of practical

