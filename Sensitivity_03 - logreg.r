### Aim: Sensitivity analyses A and B
##      Generate odds ratio for the relationship between chronotype and t2dm across people with bipolar and no_bp (alternative comparison group) using logistic regression
##          - Adjusted for a range of potential confounders (Sensitivity A)
##          - Additionally adjusted for use of psychotropic medications (Sensitivity B)
##          - Stratified according to sex

## Run this code after Sensitivity_01 - cleaning.r and Sensitivity_02 - covariates.r

# Open Python kernel
%%bash
dx download "/sleep_bipolar/alldata_clean_01_sensitivity.csv" # this data includes a no-BD comparison group, rather than a no-MHP comparison group

# Switch to R kernel
# Read CSV
alldata <- read.csv("alldata_clean_01_sensitivity.csv")
# Load libraries
library(dplyr)
library(tidyr)

## Create a mhp_status variable
alldata <- alldata %>%
  mutate(mhp_status = ifelse(bipolar == TRUE, "bipolar", "no_mhp"))

## Convert covariates variables to factors and relevel
factorcols <- c("chronotype", "mhp_status", "sex", "ethnicity", "mdi_quintile", "edu", "activity", "smoking", "alcohol", "psychotropics", "sleep_meds", "multimorbidity")
alldata[factorcols] <- lapply(alldata[factorcols], as.factor)
alldata$chronotype <- relevel(alldata$chronotype, ref = "definite morning")
alldata$sex <- relevel(alldata$sex, ref = "Male")
alldata$ethnicity <- relevel(alldata$ethnicity, ref = "White")
alldata$mdi_quintile <- relevel(alldata$mdi_quintile, ref = "5")
alldata$edu <- relevel(alldata$edu, ref = "Degree")
alldata$smoking <- relevel(alldata$smoking, ref = "Never regularly smoked cigarettes, cigars or tobacco pipes")
alldata$alcohol <- relevel(alldata$alcohol, ref = "Never drinks alcohol")
alldata$activity <- relevel(alldata$activity, ref = "High level physical activity")
alldata$psychotopics <- relevel(alldata$psychotropics, ref = "No psychotropics")
alldata$sleep_meds <- relevel(alldata$sleep_meds, ref = "Not taking sleeping medications")
alldata$multimorbidity <- relevel(alldata$multimorbidity, ref = "0")
alldata$mhp_status <- relevel(alldata$mhp_status, ref = "no_mhp")

rm(factorcols)

## Convert relevant variables to numeric
numcols <- c("age", "bmi")
alldata[numcols] <- lapply(alldata[numcols], as.numeric)
rm(numcols)

#Create blank table
extract_or <- function(model, model_name) {
  coefs <- coef(summary(model))
  if (is.vector(coefs)) {
    coefs <- matrix(coefs, nrow = 1)
    colnames(coefs) <- c("Estimate", "Std. Error", "z value", "Pr(>|z|)")
    rownames(coefs) <- names(coef(model))
  }
  coefs <- coefs[rownames(coefs) != "(Intercept)", , drop = FALSE]
  ci <- confint.default(model)
  ci <- ci[rownames(coefs), , drop = FALSE]
  data.frame(
    model = model_name,
    predictor = rownames(coefs),
    n = nobs(model),
    OR = exp(coefs[, "Estimate"]),
    lower = exp(ci[, 1]),
    upper = exp(ci[, 2]),
    p.value = coefs[, "Pr(>|z|)"],
    stringsAsFactors = FALSE
  )
}

### Question 1
## What are the odds of type 2 diabetes in those with bipolar (versus no MHP) independent of chronotype,
## and what are the odds of type 2 diabetes in evening chronotypes (versus morning chronotype) independent of MHP status?
## Sen1 is adjusted for all covariates except psychotropics; Sen2 is adjusted for all including psychotropics
sen1 <- glm(t2dm ~ chronotype + mhp_status + age + I(age^2) + sex + ethnicity + smoking + alcohol + sleep_meds +
              edu +  mdi_quintile + multimorbidity + activity + bmi+ I(bmi^2),
            family = binomial(link="logit"),
            data = alldata)
sen2 <- glm(t2dm ~ chronotype + mhp_status + age + I(age^2) + sex + ethnicity + smoking + alcohol + sleep_meds +
              edu +  mdi_quintile + multimorbidity + psychotropics + activity + bmi+ I(bmi^2),
            family = binomial(link="logit"),
            data = alldata)


### Question 2
## How much does chronotype influence the association between bipolar status and T2DM?
## Sen3 is adjusted for all covariates except psychotropics; Sen4 is adjusted for all including psychotropics
sen3 <- glm(t2dm ~ chronotype * mhp_status + age + I(age^2) + sex + ethnicity + smoking + alcohol + sleep_meds +
              edu +  mdi_quintile + multimorbidity + activity + bmi+ I(bmi^2),
            family = binomial(link="logit"),
            data = alldata)
sen4 <- glm(t2dm ~ chronotype * mhp_status + age + I(age^2) + sex + ethnicity + smoking + alcohol + sleep_meds +
              edu +  mdi_quintile + multimorbidity + psychotropics + activity + bmi+ I(bmi^2),
            family = binomial(link="logit"),
            data = alldata)


### Question 3
## How much does chronotype influence the association between bipolar status and T2DM, stratified by sex?
## Sen5, Sen7, Sen9, Sen11 are adjusted for all covariates except psychotropics; Sen6, Sen8, Sen10, Sen12 are adjusted for all including psychotropics

#Filter female
female <- alldata %>%
  filter(sex == "Female")

# Estimate association of chronotype and mhp_status independent of each other in females
sen5 <- glm(t2dm ~ chronotype + mhp_status + age + I(age^2) + ethnicity + smoking + alcohol + sleep_meds +
              edu +  mdi_quintile + multimorbidity + activity + bmi+ I(bmi^2),
            family = binomial(link="logit"),
            data = female)
sen6 <- glm(t2dm ~ chronotype + mhp_status + age + I(age^2) + ethnicity + smoking + alcohol + sleep_meds +
              edu +  mdi_quintile + multimorbidity + psychotropics + activity + bmi+ I(bmi^2),
            family = binomial(link="logit"),
            data = female)

# Estimate the interaction effect of chronotype on type 2 diabetes in bipolar in females
sen7 <- glm(t2dm ~ chronotype * mhp_status + age + I(age^2) + ethnicity + smoking + alcohol + sleep_meds +
              edu +  mdi_quintile + multimorbidity + activity + bmi+ I(bmi^2),
            family = binomial(link="logit"),
            data = female)
sen8 <- glm(t2dm ~ chronotype * mhp_status + age + I(age^2) + ethnicity + smoking + alcohol + sleep_meds +
              edu +  mdi_quintile + multimorbidity + psychotropics + activity + bmi+ I(bmi^2),
            family = binomial(link="logit"),
            data = female)


#Filter male
male <- alldata %>%
  filter(sex == "Male")

# Estimate association of chronotype and mhp_status independent of each other in males
sen9 <- glm(t2dm ~ chronotype + mhp_status + age + I(age^2) + ethnicity + smoking + alcohol + sleep_meds +
              edu +  mdi_quintile + multimorbidity + activity + bmi+ I(bmi^2),
            family = binomial(link="logit"),
            data = male)
sen10 <- glm(t2dm ~ chronotype + mhp_status + age + I(age^2) + ethnicity + smoking + alcohol + sleep_meds +
               edu +  mdi_quintile + multimorbidity + psychotropics + activity + bmi+ I(bmi^2),
             family = binomial(link="logit"),
             data = male)

# Estimate the interaction effect of chronotype on type 2 diabetes in bipolar in males
sen11 <- glm(t2dm ~ chronotype * mhp_status + age + I(age^2)  + ethnicity + smoking + alcohol + sleep_meds +
               edu +  mdi_quintile + multimorbidity + activity + bmi+ I(bmi^2),
             family = binomial(link="logit"),
             data = male)
sen12 <- glm(t2dm ~ chronotype * mhp_status + age + I(age^2)  + ethnicity + smoking + alcohol + sleep_meds +
               edu +  mdi_quintile + multimorbidity + psychotropics + activity + bmi+ I(bmi^2),
             family = binomial(link="logit"),
             data = male)


#Generate output
output <- rbind(
  extract_or(sen1, "Q1_adjusted_independent"),
  extract_or(sen2, "Q1_adjust_meds_independent"),
  extract_or(sen3, "Q2_adjusted_interaction"),
  extract_or(sen4, "Q2_adjust_meds_interaction"),
  extract_or(sen5, "Q3_independent_female_adjusted"),
  extract_or(sen6, "Q3_independent_female_adjust_meds"),
  extract_or(sen7, "Q3_interaction_female_adjusted"),
  extract_or(sen8, "Q3_interaction_female_adjust_meds"),
  extract_or(sen9, "Q3_independent_male_adjusted"),
  extract_or(sen10, "Q3_independent_male_adjust_meds"),
  extract_or(sen11, "Q3_interaction_male_adjusted"),
  extract_or(sen12, "Q3_interaction_male_adjust_meds")
)


#Complete the false discovery rate adjustment
output$adj.p.value <- p.adjust(output$p.value,method="fdr")

#Create simplified output containing only predictor variables and cleaner outputs
output_filtered <- output %>%
  filter(grepl("chronotype|mhp_status", predictor))%>%
  mutate(OR_CI = paste0((round(OR,2)), " (", (round(lower,2)), "-", (round(upper,2)), ")"),) %>%
  mutate(adj.p.value_2d = round(adj.p.value,4))%>%
  mutate(question = case_when(
    grepl("Q1", model) ~ "chronotype+mhp_status vs T2DM",
    grepl("Q2", model) ~ "chronotype*mhp_status vs T2DM",
    grepl("Q3_independent", model) ~ "chronotype+mhp_status vs T2DM by sex",
    grepl("Q3_interaction", model) ~ "chronotype*mhp_status vs T2DM by sex",
    TRUE ~ NA)) %>%
  mutate(sex = case_when(
    grepl("_male_", model) ~ "Male",
    grepl("_female_", model) ~ "Female",
    TRUE ~ "Both"
  )) %>%
  mutate(sex = as.factor(sex)) %>%
  relocate(question, .before = model) %>%
  relocate(sex, .before = n) %>%
  mutate(adjust = case_when(
    grepl("adjusted", model) ~ "Full except meds",
    grepl("adjust_meds", model) ~ "Full including meds",
    TRUE ~ NA)) %>%
  relocate(adjust, .before = predictor) %>%
  select(-model)

output_filtered$predictor <- gsub("chronotype", "", output_filtered$predictor)
output_filtered$predictor <- gsub("mhp_status", "", output_filtered$predictor)

write.csv(output_filtered, "logreg_sensitivity_a_b.csv",row.names = FALSE)


### Compare main effects models with interaction models to generate p-values
## Whole sample
a1 <- anova(sen1, sen3, test = "LRT") # partially adjusted
a2 <- anova(sen2, sen4, test = "LRT") # fully adjusted

## Female participants
a3 <- anova(sen5, sen7, test = "LRT") # partially adjusted
a4 <- anova(sen6, sen8, test = "LRT") # fully adjusted

## Male participants
a5 <- anova(sen9, sen11, test = "LRT") # partially adjusted
a6 <- anova(sen10, sen12, test = "LRT") # fully adjusted


#Combine into single table
LR_table <- bind_rows(
  mutate(a1, sex = "Both", adjust = "Partial", N = nobs(sen1)),
  mutate(a2, sex = "Both", adjust = "Full", N = nobs(sen2)),
  mutate(a3, sex = "Female", adjust = "Partial", N = nobs(sen5)),
  mutate(a4, sex = "Female", adjust = "Full", N = nobs(sen6)),
  mutate(a5, sex = "Male", adjust = "Partial", N = nobs(sen9)),
  mutate(a6, sex = "Male", adjust = "Full", N = nobs(sen10))
) %>%
  mutate(model = rep(c("Main effects", "Interaction"), 6))

LR_table$adj.p.value <- NA

LR_table$adj.p.value[!is.na(LR_table$`Pr(>Chi)`)] <-
  p.adjust(
    LR_table$`Pr(>Chi)`[!is.na(LR_table$`Pr(>Chi)`)],
    method = "fdr"
  )
LR_table <- LR_table %>%
  select(c(N, Df, Deviance, `Pr(>Chi)`, sex, model, adjust, adj.p.value)) %>%
  rename(p.value = `Pr(>Chi)`)

write.csv(LR_table, "LR_output_sensitivity_a_b.csv",row.names = FALSE)


#Switch to Python kernel
%%bash
dx upload "logreg_sensitivity_a_b.csv"
dx upload "LR_output_sensitivity_a_b.csv"
