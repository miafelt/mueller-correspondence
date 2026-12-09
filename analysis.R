# Cohesive Messages or Persuasive Demands?
# Replication and extension of Mueller (2024)
# Mia Felt
# Run from the repository root containing MuellerCorrespondence-final.qmd and Mueller_replication/.

# 1. Setup -----------------------------------------------------------------

library(tidyverse)
library(margins)
library(broom)
library(brglm2)
library(sandwich)
library(lmtest)

data_dir <- "Mueller_replication"

# 2. Observational replication ---------------------------------------------

# Load and prepare the protest-level data.
crossnat <- read_csv(
  file.path(data_dir, "cohesion_crossnat_replication_data.csv"),
  show_col_types = FALSE
) %>%
  mutate(
    country_factor = factor(country),
    size_factor = factor(
      size, levels = 1:4,
      labels = c("0-1,000", "1,001-10,000", "10,001-100,000",
                 "100,001-million")
    ),
    word2vec_1_all_para_normalized =
      (word2vec_1_all_para - min(word2vec_1_all_para)) /
      (max(word2vec_1_all_para) - min(word2vec_1_all_para))
  )

# Reproduce the six original logistic regressions.
# Separation warnings in models 2-6 are expected and match Mueller's log.
model1 <- glm(
  concession_delivered ~ word2vec_1_all_para_normalized +
    concession_promised + country_factor,
  family = binomial, data = crossnat
)
model2 <- update(model1, . ~ . + size_factor)
model3 <- update(model2, . ~ . + violence)
model4 <- update(model3, . ~ . + intattention)
model5 <- update(model4, . ~ . + e_migdppcln)
model6 <- update(model5, . ~ . + v2x_polyarchy)

models <- list(
  "Cohesion + Concession Promised" = model1,
  "+ Size" = model2,
  "+ Violence" = model3,
  "+ International Attention" = model4,
  "+ Log GDP Per Capita" = model5,
  "+ Democracy" = model6
)

# Average marginal effects and replication of Figure 1.
figure1_data <- imap_dfr(models, function(model, label) {
  summary(margins::margins(model)) %>%
    as_tibble() %>%
    filter(factor == "word2vec_1_all_para_normalized") %>%
    mutate(specification = label, n = nobs(model))
}) %>%
  mutate(specification = factor(specification, levels = rev(names(models))))

figure1 <- ggplot(figure1_data, aes(x = AME, y = specification)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
  geom_errorbar(aes(xmin = lower, xmax = upper), orientation = "y", width = 0.15) +
  geom_point(size = 2.5) +
  scale_x_continuous(breaks = seq(0, 1, by = 0.2)) +
  labs(x = "Average Marginal Effect", y = NULL) +
  theme_bw(base_size = 12) +
  theme(panel.grid = element_blank(), axis.ticks.y = element_blank())

# 3. Experimental replication ----------------------------------------------

sadata <- read_csv(
  file.path(data_dir, "cohesion_experiment_replication_data.csv"),
  col_types = cols(.default = col_character())
)

# Replicate Mueller's removal of metadata and test responses.
sadata <- sadata[-c(1:21), ]

# Treatment assignment and issue.
sadata <- sadata %>%
  mutate(
    cohesion = case_when(
      Block2_DO == "Q2C|Q2O" ~ 1,
      Block2_DO == "Q2D|Q2O" ~ 0,
      Block1_DO == "Q1C|Q1O" ~ 1,
      Block1_DO == "Q1D|Q1O" ~ 0,
      Block3_DO == "Q3C|Q3O" ~ 1,
      Block3_DO == "Q3D|Q3O" ~ 0,
      TRUE ~ NA_real_
    ),
    issue = case_when(
      !is.na(Q2O) ~ 1,
      !is.na(Q1O) ~ 2,
      !is.na(Q3O) ~ 3,
      TRUE ~ NA_real_
    ),
    answer = case_when(
      issue == 1 ~ Q2O,
      issue == 2 ~ Q1O,
      issue == 3 ~ Q3O,
      TRUE ~ NA_character_
    )
  )

# Original four-category response, binary funding outcome and recall.
sadata <- sadata %>%
  mutate(
    support = case_when(
      answer == "I would not vote for any tax increase, because I do not support the protesters' demands." ~ 0,
      answer == "I support the protesters' demands, but I would not vote for a tax increase." ~ 1,
      answer == "I would vote to approve a tax increase of one percent." ~ 2,
      answer == "I would vote to approve a tax increase of more than one percent [enter percent]." ~ 3,
      TRUE ~ NA_real_
    ),
    voteyes = case_when(
      support %in% c(0, 1) ~ 0,
      support %in% c(2, 3) ~ 1,
      TRUE ~ NA_real_
    ),
    recall = case_when(
      Q30 == "Education" ~ 1,
      Q30 == "Unemployment" ~ 2,
      Q30 == "Environmental protection" ~ 3,
      TRUE ~ NA_real_
    ),
    recallcorrect = as.integer(issue == recall)
  )

# Demographic controls: preserve Mueller's original coding.
sadata <- sadata %>%
  mutate(
    age = 2021 - as.numeric(Q33_1),
    male = case_when(
      Q34 == "Male" ~ 1,
      Q34 %in% c("Female", "Neither") ~ 0,
      TRUE ~ NA_real_
    ),
    race = case_when(
      Q39 == "Black" ~ 4,
      Q39 == "White" ~ 3,
      Q39 == "Coloured" ~ 2,
      Q39 == "Asian" ~ 1,
      Q39 == "Other" ~ 0,
      TRUE ~ NA_real_
    ),
    educ = case_when(
      Q40 == "No formal schooling" ~ 0,
      Q40 == "Informal schooling only" ~ 1,
      Q40 == "Some primary schooling" ~ 2,
      Q40 == "Primary school completed" ~ 3,
      Q40 == "Some secondary school" ~ 4,
      Q40 == "Secondary school completed" ~ 5,
      Q40 == "Some university" ~ 6,
      Q40 == "University completed" ~ 7,
      Q40 == "Post-graduate" ~ 8,
      TRUE ~ NA_real_
    ),
    income = case_when(
      Q38 == "1 (lowest income group)" ~ 1,
      Q38 == "10 (highest income group)" ~ 10,
      TRUE ~ suppressWarnings(as.numeric(Q38))
    )
  )

# Reproduce the original adjusted and unadjusted logistic regressions.
exp_model1 <- glm(voteyes ~ cohesion, family = binomial, data = sadata)
exp_model2 <- glm(
  voteyes ~ cohesion + age + male + factor(race) + educ + income,
  family = binomial, data = sadata
)
exp_model3 <- glm(recallcorrect ~ cohesion, family = binomial, data = sadata)
exp_model4 <- glm(
  recallcorrect ~ cohesion + age + male + factor(race) + educ + income,
  family = binomial, data = sadata
)

# Replication of Figure 4: adjusted log-odds coefficients and Wald intervals.
figure4_data <- bind_rows(
  tidy(exp_model2) %>% filter(term == "cohesion") %>%
    mutate(outcome = "Voted for Tax Increase"),
  tidy(exp_model4) %>% filter(term == "cohesion") %>%
    mutate(outcome = "Remembered Demands")
) %>%
  mutate(
    lower = estimate - 1.96 * std.error,
    upper = estimate + 1.96 * std.error,
    outcome = factor(outcome, levels = c("Voted for Tax Increase", "Remembered Demands"))
  )

figure4 <- ggplot(figure4_data, aes(x = outcome, y = estimate)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.08) +
  geom_point(size = 2.5) +
  labs(x = NULL, y = "Treatment Effect") +
  theme_bw(base_size = 12) +
  theme(panel.grid = element_blank(), axis.ticks.x = element_blank())

# 4. Observational extension: bias-reduced estimation -----------------------

models_br <- map(models, function(model) {
  update(model, method = brglm2::brglmFit, type = "AS_mean")
})

# Compare log-odds coefficients using native summary() output for brglmFit.
# This avoids the broom warning about its unsupported brglmFit tidier.
cohesion_coefficient <- function(model) {
  co <- coef(summary(model))["word2vec_1_all_para_normalized", ]
  tibble(
    term = "word2vec_1_all_para_normalized",
    estimate = unname(co[1]),
    std.error = unname(co[2]),
    statistic = unname(co[3]),
    p.value = unname(co[4])
  )
}

coefficient_comparison <- imap_dfr(models, function(model, label) {
  bind_rows(
    cohesion_coefficient(model) %>% mutate(estimator = "Maximum likelihood"),
    cohesion_coefficient(models_br[[label]]) %>% mutate(estimator = "Bias-reduced")
  ) %>% mutate(specification = label)
})

figure1_br_data <- imap_dfr(models_br, function(model, label) {
  summary(margins::margins(model)) %>%
    as_tibble() %>%
    filter(factor == "word2vec_1_all_para_normalized") %>%
    mutate(specification = label, n = nobs(model))
})

# 5. Observational extension: promised concessions --------------------------

models_br_no_promise <- map(models_br, function(model) {
  update(model, . ~ . - concession_promised)
})

# Verify that the paired models use the same observations.
promise_sample_sizes <- data.frame(
  specification = names(models_br),
  with_promises = map_int(models_br, nobs),
  without_promises = map_int(models_br_no_promise, nobs)
)

promise_same_rows <- map2_lgl(models_br, models_br_no_promise, function(m1, m2) {
  identical(rownames(model.frame(m1)), rownames(model.frame(m2)))
})
stopifnot(all(promise_same_rows))

figure1_no_promise_data <- imap_dfr(models_br_no_promise, function(model, label) {
  summary(margins::margins(model)) %>%
    as_tibble() %>%
    filter(factor == "word2vec_1_all_para_normalized") %>%
    mutate(specification = label, n = nobs(model))
})

# Combine estimates and create the observational extension figure.
extension1_data <- bind_rows(
  figure1_data %>% mutate(estimator = "Original logit"),
  figure1_br_data %>% mutate(estimator = "Bias-reduced logit"),
  figure1_no_promise_data %>% mutate(estimator = "Bias-reduced, without promises")
) %>%
  mutate(
    specification = factor(
      as.character(specification), levels = rev(names(models)),
      labels = rev(c("Baseline", "+ Size", "+ Violence", "+ International Attention",
                     "+ Log GDP Per Capita", "+ Democracy"))
    ),
    estimator = factor(estimator, levels = c(
      "Original logit", "Bias-reduced logit", "Bias-reduced, without promises"
    ))
  )

extension1 <- ggplot(extension1_data, aes(x = AME, y = specification,
                                         color = estimator, shape = estimator)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
  geom_errorbar(aes(xmin = lower, xmax = upper), orientation = "y", width = 0.12,
                position = position_dodge(width = 0.6)) +
  geom_point(size = 2.5, position = position_dodge(width = 0.6)) +
  scale_color_manual(values = c(
    "Original logit" = "gray50",
    "Bias-reduced logit" = "#0072B2",
    "Bias-reduced, without promises" = "#D55E00"
  )) +
  scale_shape_manual(values = c(16, 17, 15)) +
  labs(x = "Average Marginal Effect", y = NULL, color = NULL, shape = NULL) +
  theme_bw(base_size = 12) +
  theme(panel.grid = element_blank(), axis.ticks.y = element_blank(),
        legend.position = "bottom", legend.box = "vertical") +
  guides(color = guide_legend(nrow = 2), shape = guide_legend(nrow = 2))

# 6. Experimental extension: response distribution -------------------------

response_distribution <- sadata %>%
  filter(!is.na(cohesion), !is.na(support)) %>%
  count(cohesion, support) %>%
  group_by(cohesion) %>%
  mutate(proportion = n / sum(n)) %>%
  ungroup() %>%
  mutate(
    treatment = factor(cohesion, levels = c(0, 1), labels = c("Diverse", "Cohesive")),
    response = factor(support, levels = 0:3, labels = c(
      "Oppose demands", "Support without funding", "Approve 1% tax increase",
      "Approve greater than 1%"
    ))
  )

extension2 <- ggplot(response_distribution, aes(x = response, y = proportion, fill = treatment)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  scale_y_continuous(labels = scales::label_percent()) +
  scale_fill_manual(values = c("Diverse" = "gray65", "Cohesive" = "#0072B2")) +
  coord_flip() +
  labs(x = NULL, y = "Proportion of Respondents", fill = NULL) +
  theme_bw(base_size = 12) +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
        legend.position = "bottom")

# 7. Experimental extension: alternative outcomes ---------------------------

sadata <- sadata %>%
  mutate(
    endorse = as.integer(support >= 1),
    support_no_funding = as.integer(support == 1),
    fund = as.integer(support >= 2),
    fund_one_percent = as.integer(support == 2),
    fund_more_than_one = as.integer(support == 3),
    oppose = as.integer(support == 0)
  )

experimental_outcomes <- c(
  "fund", "endorse", "support_no_funding", "fund_one_percent",
  "fund_more_than_one", "recallcorrect"
)

# Linear probability models with issue fixed effects and HC1 robust SEs.
experimental_extension <- map_dfr(experimental_outcomes, function(outcome) {
  fit <- lm(reformulate(c("cohesion", "factor(issue)"), response = outcome), data = sadata)
  robust <- coeftest(fit, vcov. = vcovHC(fit, type = "HC1"))
  tibble(
    outcome = outcome,
    estimate = robust["cohesion", 1],
    std.error = robust["cohesion", 2],
    p.value = robust["cohesion", 4],
    n = nobs(fit)
  )
}) %>%
  mutate(
    lower = estimate - 1.96 * std.error,
    upper = estimate + 1.96 * std.error,
    p_holm = p.adjust(p.value, method = "holm")
  )

# Plot effects in percentage points; intervals are not multiplicity-adjusted.
experimental_plot_data <- experimental_extension %>%
  mutate(
    outcome = factor(outcome, levels = rev(experimental_outcomes), labels = rev(c(
      "Willingness to Fund", "Any Endorsement", "Support without Funding",
      "Approve Exactly 1%", "Approve Greater than 1%", "Correct Recall"
    ))),
    estimate_pp = estimate * 100,
    lower_pp = lower * 100,
    upper_pp = upper * 100
  )

extension3 <- ggplot(experimental_plot_data, aes(x = estimate_pp, y = outcome)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
  geom_errorbar(aes(xmin = lower_pp, xmax = upper_pp), orientation = "y", width = 0.15,
                color = "#0072B2") +
  geom_point(size = 2.5, color = "#0072B2") +
  scale_x_continuous(breaks = seq(-15, 10, by = 5)) +
  labs(x = "Treatment Effect (Percentage Points)", y = NULL) +
  theme_bw(base_size = 12) +
  theme(panel.grid = element_blank(), axis.ticks.y = element_blank())

# 8. Verification ---------------------------------------------------------

# Confirm the original model sample sizes and expected plot objects.
stopifnot(
  identical(unname(map_int(models, nobs)), c(97L, 97L, 97L, 96L, 96L, 96L)),
  nobs(exp_model2) == 1051,
  nobs(exp_model4) == 1049,
  all(vapply(list(figure1, figure4, extension1, extension2, extension3),
             inherits, logical(1), what = "ggplot"))
)

# The paper's Quarto chunks display the figures and tables.
# To inspect them interactively after source("analysis.R"), type their names.
