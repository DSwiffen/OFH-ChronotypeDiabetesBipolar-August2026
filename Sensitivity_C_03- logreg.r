### Aim: Sensitivity analysis C
### Generate odds ratio for the relationship between chronotype and t2dm across people with bipolar and no_mhp using logistic regression
##          - Fully adjusted for a range of potential confounders
##          - Partially adjusted for covariates not including the health-related covariates BMI, physical activity and physical multimorbidity
##          - Stratified according to sex

### To run after '02- covariates.r'

# Open Python kernel
%%bash
dx download "/sleep_bipolar/alldata_clean_01.csv"

# Switch to R kernel
# Read CSV
alldata <- read.csv("alldata_clean_01.csv")
# Load libraries
library(dplyr)
library(tidyr)

## Create a mhp_status variable
alldata <- alldata %>%
  mutate(mhp_status = ifelse(bipolar == TRUE, "bipolar", "no_mhp"))

## Convert covariates variables to factors and relevel
factorcols <- c("chronotype", "mhp_status", "sex", "ethnicity", "mdi_quintile", "edu", "activity", "smoking", "alcohol", "meds", "multimorbidity")
alldata[factorcols] <- lapply(alldata[factorcols], as.factor)
alldata$chronotype <- relevel(alldata$chronotype, ref = "definite morning")
alldata$sex <- relevel(alldata$sex, ref = "Male")
alldata$ethnicity <- relevel(alldata$ethnicity, ref = "White")
alldata$mdi_quintile <- relevel(alldata$mdi_quintile, ref = "5")
alldata$edu <- relevel(alldata$edu, ref = "Degree")
alldata$smoking <- relevel(alldata$smoking, ref = "Never regularly smoked cigarettes, cigars or tobacco pipes")
alldata$alcohol <- relevel(alldata$alcohol, ref = "Never drinks alcohol")
alldata$activity <- relevel(alldata$activity, ref = "High level physical activity")
alldata$meds <- relevel(alldata$meds, ref = "Not taking sleeping medications")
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
## Sen1 is adjusted for sociodemographic and lifestyle factors and excludes potential mediators, multimorbidiy, phyical activity and BMI

#Filter to include only complete cases so the sample for both sequential model are the same (allowing for direct comparison)
alldata <- alldata %>%
  filter(complete.cases(t2dm, chronotype, mhp_status, age, sex, ethnicity, smoking, alcohol, edu, mdi_quintile, multimorbidity,
                        meds, activity, bmi))

sen1 <- glm(t2dm ~ chronotype + mhp_status + age + I(age^2) + sex + ethnicity + smoking + alcohol +
            edu + mdi_quintile + meds,
            family = binomial(link="logit"),
            data = alldata)

### Question 2
## How much does chronotype influence the association between bipolar status and T2DM?
## Sen3 is adjusted for sociodemographic and lifestyle factors and excludes potential mediators, multimorbidiy, phyical activity and BMI
sen3 <- glm(t2dm ~ chronotype * mhp_status + age + I(age^2) + sex + ethnicity + smoking + alcohol +
            edu + mdi_quintile + meds,
            family = binomial(link="logit"),
            data = alldata)


### Question 3
## How much does chronotype influence the association between bipolar status and T2DM, stratified by sex?
## Sen5, sen7, sen9 and sen11 are adjusted for sociodemographic and lifestyle factors and excludes potential mediators, multimorbidiy, phyical activity and BMI

#Filter female
female <- alldata %>%
  filter(sex == "Female")

# Estimate association of chronotype and mhp_status independent of each other in females
sen5 <- glm(t2dm ~ chronotype + mhp_status + age + I(age^2) + ethnicity + smoking + alcohol +
             edu + mdi_quintile + meds,
             family = binomial(link="logit"),
             data = female)

# Estimate the interaction effect of chronotype on type 2 diabetes in bipolar in females
sen7 <- glm(t2dm ~ chronotype * mhp_status + age + I(age^2) + ethnicity + smoking + alcohol +
             edu + mdi_quintile + meds,
             family = binomial(link="logit"),
             data = female)


#Filter male
male <- alldata %>%
  filter(sex == "Male")

# Estimate association of chronotype and mhp_status independent of each other in males
sen9 <- glm(t2dm ~ chronotype + mhp_status + age + I(age^2) +  ethnicity + smoking + alcohol +
             edu + mdi_quintile + meds,
             family = binomial(link="logit"),
             data = male)

# Estimate the interaction effect of chronotype on type 2 diabetes in bipolar in males
sen11 <- glm(t2dm ~ chronotype * mhp_status + age + I(age^2) +  ethnicity + smoking + alcohol +
             edu + mdi_quintile + meds,
             family = binomial(link="logit"),
             data = male)


#Generate output
output <- rbind(
  extract_or(sen1, "Q1_partially_adjusted_independent"),
  extract_or(sen3, "Q2_partially_adjusted_interaction"),
  extract_or(sen5, "Q3_independent_female_partially_adjusted"),
  extract_or(sen7, "Q3_interaction_female_partially_adjusted"),
  extract_or(sen9, "Q3_independent_male_partially_adjusted"),
  extract_or(sen11, "Q3_interaction_male_partially_adjusted")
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
    grepl("partially_adjusted", model) ~ "partial",
    TRUE ~ NA)) %>%
  relocate(adjust, .before = predictor) %>%
  select(-model)

output_filtered$predictor <- gsub("chronotype", "", output_filtered$predictor)
output_filtered$predictor <- gsub("mhp_status", "", output_filtered$predictor)

write.csv(output_filtered, "logreg_sensitivity_c.csv",row.names = FALSE)


### Compare main effects models with interaction models to generate p-values
## Whole sample
a1 <- anova(sen1, sen3, test = "LRT") # partially adjusted

## Female participants
a3 <- anova(sen5, sen7, test = "LRT") # partially adjusted

## Male participants
a5 <- anova(sen9, sen11, test = "LRT") # partially adjusted

#Combine into single table
LR_table <- bind_rows(
  mutate(a1, sex = "Both", adjust = "Partial", N = nobs(sen1)),
  mutate(a3, sex = "Female", adjust = "Partial", N = nobs(sen5)),
  mutate(a5, sex = "Male", adjust = "Partial", N = nobs(sen9)),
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

write.csv(LR_table, "LR_output_sensitivity_c.csv",row.names = FALSE)


#Switch to Python kernel
%%bash
dx upload "logreg_sensitivity_c.csv"
dx upload "LR_output_sensitivity_c.csv"
