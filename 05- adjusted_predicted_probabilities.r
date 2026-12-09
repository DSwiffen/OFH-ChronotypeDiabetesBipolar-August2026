### Generate predicted probabilities from logistic regression data and present these alongside odds ratio ###

# This code is to be run after '03 - logreg.r'

#Load libraries
library(dplyr)
library(marginaleffects)

# Calculate adjusted probabilities for type 2 diabetes across different chronotypes, sexes and mental health groups
get_probabilities <- function(model, model_name, sex_label, sample_size) {
  avg_predictions(model,
                  variables = c("chronotype", "mhp_status"),
                  type = "response") %>%
    as.data.frame() %>%
    mutate(sex = sex_label,
           model = model_name,
           N = sample_size,
           probability_CI = sprintf("%.2f%% (%.2f–%.2f)", estimate * 100, conf.low * 100, conf.high * 100)) %>%
    select(sex, model, chronotype, mhp_status, N, probability_CI)
}

N_both <- nrow(model.frame(fit8))
N_female <- nrow(model.frame(fit16))
N_male <- nrow(model.frame(fit20))

prob_all <- bind_rows(get_probabilities(fit8, "Fully adjusted", "Both", N_both),
                      get_probabilities(fit16, "Fully adjusted", "Female", N_female),
                      get_probabilities(fit20, "Fully adjusted", "Male", N_male))

# Calculate ORs for type 2 diabetes across different chronotypes, sexes and mental health groups
get_chronotype_or <- function(model, model_name, sex_label) {
  beta <- coef(model)
  V <- vcov(model)
  chronotypes <- levels(model.frame(model)$chronotype)
  bind_rows(lapply(chronotypes, function(ct) {
    main_term <- "mhp_statusbipolar"
    interaction_term <- paste0("chronotype", ct, ":mhp_statusbipolar")
    interaction_alt <- paste0("mhp_statusbipolar:chronotype", ct)
    terms <- main_term
    if (ct != "definite morning") {
      if (interaction_term %in% names(beta)) {
        terms <- c(terms, interaction_term)
      } else if (interaction_alt %in% names(beta)) {
        terms <- c(terms, interaction_alt)
      }
    }
    
    log_or <- sum(beta[terms])
    se <- sqrt(sum(V[terms, terms, drop = FALSE]))
    
    data.frame(
      sex = sex_label,
      model = model_name,
      chronotype = ct,
      OR = exp(log_or),
      lower = exp(log_or - 1.96 * se),
      upper = exp(log_or + 1.96 * se))
  }))
}

or_all <- bind_rows(get_chronotype_or(fit8, "Fully adjusted", "Both"),
                    get_chronotype_or(fit16, "Fully adjusted", "Female"),
                    get_chronotype_or(fit20, "Fully adjusted", "Male")) %>%
  mutate(OR_CI = sprintf("%.2f (%.2f–%.2f)", OR, lower, upper)) %>%
  select(sex, model, chronotype, OR_CI)

# Combine all into a single table
combined_table <- prob_all %>%
  left_join(
    or_all,
    by = c("sex", "model", "chronotype")
  ) %>%
  mutate(
    OR_CI = ifelse(
      mhp_status == "bipolar",
      OR_CI,
      "Reference"
    ),
    sex = factor(sex, levels = c("Both", "Female", "Male")),
    mhp_status = factor(mhp_status, levels = c("bipolar", "no_mhp"))
  ) %>%
  arrange(sex, mhp_status, chronotype) %>%
  select(sex, chronotype, mhp_status, N, probability_CI, OR_CI)

print(combined_table)

# Write CSV
write.csv(combined_table, "interaction_models_probs_and_ORs.csv", row.names = FALSE)

### The output is a table containing ORs (and CIs) that comprise the main effects + additional interaction effects ###
## as well as a measure of predicted probability for each chronotype, separated by mental health status ##


#######################################################################################################
### Repeat code to produce tables with separated out probabilities, ORs and confidence intervals ###

#Load libraries
library(dplyr)
library(marginaleffects)

# Calculate adjusted probabilities for type 2 diabetes across different chronotypes, sexes and mental health groups
get_probabilities <- function(model, model_name, sex_label, sample_size) {
  avg_predictions(model,
                  variables = c("chronotype", "mhp_status"),
                  type = "response") %>%
    as.data.frame() %>%
    mutate(sex = sex_label,
           model = model_name,
           N = sample_size,
           probability = estimate * 100,
           prob_lower_CI = conf.low * 100,
           prob_upper_CI = conf.high * 100,
           probability_CI = sprintf("%.2f%% (%.2f–%.2f)", estimate * 100, conf.low * 100, conf.high * 100)) %>%
    select(sex, model, chronotype, mhp_status, N, probability, prob_lower_CI, prob_upper_CI, probability_CI)
}

N_both <- nrow(model.frame(fit8))
N_female <- nrow(model.frame(fit16))
N_male <- nrow(model.frame(fit20))

prob_all <- bind_rows(
  get_probabilities(fit8, "Fully adjusted", "Both", N_both),
  get_probabilities(fit16, "Fully adjusted", "Female", N_female),
  get_probabilities(fit20, "Fully adjusted", "Male", N_male)
)

# Calculate ORs for type 2 diabetes across different chronotypes, sexes and mental health groups
get_chronotype_or <- function(model, model_name, sex_label) {
  beta <- coef(model)
  V <- vcov(model)
  chronotypes <- levels(model.frame(model)$chronotype)
  bind_rows(lapply(chronotypes, function(ct) {
    main_term <- "mhp_statusbipolar"
    interaction_term <- paste0("chronotype", ct, ":mhp_statusbipolar")
    interaction_alt <- paste0("mhp_statusbipolar:chronotype", ct)
    terms <- main_term
    if (ct != "definite morning") {
      if (interaction_term %in% names(beta)) {
        terms <- c(terms, interaction_term)
      } else if (interaction_alt %in% names(beta)) {
        terms <- c(terms, interaction_alt)
      }
    }
    
    log_or <- sum(beta[terms])
    se <- sqrt(sum(V[terms, terms, drop = FALSE]))
    
    data.frame(
      sex = sex_label,
      model = model_name,
      chronotype = ct,
      OR = exp(log_or),
      lower = exp(log_or - 1.96 * se),
      upper = exp(log_or + 1.96 * se))
  }))
}

or_all <- bind_rows(get_chronotype_or(fit8, "Fully adjusted", "Both"),
                    get_chronotype_or(fit16, "Fully adjusted", "Female"),
                    get_chronotype_or(fit20, "Fully adjusted", "Male")) %>%
  mutate(OR = OR,
         OR_lower_CI = lower,
         OR_upper_CI = upper,
         OR_CI = sprintf("%.2f (%.2f–%.2f)", OR, lower, upper)) %>%
  select(sex, model, chronotype, OR, OR_lower_CI, OR_upper_CI, OR_CI)

# Combine all into a single table
combined_table <- prob_all %>%
  left_join(
    or_all,
    by = c("sex", "model", "chronotype")
  ) %>%
  mutate(
    OR_CI = ifelse(
      mhp_status == "bipolar",
      OR_CI,
      "Reference"
    ),
    sex = factor(sex, levels = c("Both", "Female", "Male")),
    mhp_status = factor(mhp_status, levels = c("bipolar", "no_mhp"))
  ) %>%
  arrange(sex, mhp_status, chronotype) %>%
  select(sex, chronotype, mhp_status, N, probability, prob_lower_CI, prob_upper_CI, probability_CI, OR, OR_lower_CI, OR_upper_CI, OR_CI)

print(combined_table)

# Write CSV
write.csv(combined_table, "interaction_probs_and_ORs_expanded.csv", row.names = FALSE)
