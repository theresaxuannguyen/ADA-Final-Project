## Associations between Frequent Mental Distress and E-Cigarette Use among Young Adults in the United States: A Cross-Sectional Analysis of the 2025 Behavioral Risk Factor Surveillance System

#### Theresa Xuan Nguyen

The following contains all the necessary code to run the analysis for this research project.

Loading packages and open the dataset:

```{r}
#First, loading all necessary packages

library(haven) 
library(tidyverse)
library(readr)
library(dbplyr) 
library(openxlsx) 
library(pacman)
library(haven)
library(survey)

#then, opening the dataset
#The dataset is from the BRFSS 2025.
  
BRFSS2025 <- read_xpt("LLCP2025.XPT ")

```

After loading, the next step is to rename my variables.

```{r}
brfss <- BRFSS2025 %>%
  select(
    `_CURECI3`,
    `_MENT14D`,
    `_AGE80`,
    SEXVAR,
    `_RACEGR3`,
    `_INCOMG1`,
    `_LLCPWT`,
    `_STSTR`,
    `_PSU`,
    `_STATE`
  ) %>%
  rename(
    vaping_raw = `_CURECI3`,
    fmd_raw = `_MENT14D`,
    age = `_AGE80`,
    sex_raw = SEXVAR,
    race_raw = `_RACEGR3`,
    income_raw = `_INCOMG1`,
    weight = `_LLCPWT`,
    strata = `_STSTR`,
    psu = `_PSU`,
    state = `_STATE`
  )

#To cut down on the number of variables, I will exclude variables that will not be examined. Now, there should be just the 10 variables of interest with the same number of observations as the original dataset.   

dim(brfss)

head(brfss)

str(brfss)


```

Now, I will recode the variables. This is to create cleaned analytical variables while retaining the raw codes for verification.

```{r}
brfss <- brfss %>%
  mutate(
    vaping = case_when(
      vaping_raw == 1 ~ 0,
      vaping_raw == 2 ~ 1,
      TRUE ~ NA_real_
    ),

    fmd = case_when(
      fmd_raw %in% c(1, 2) ~ 0,
      fmd_raw == 3 ~ 1,
      TRUE ~ NA_real_
    ),

    sex = factor(
      sex_raw,
      levels = c(1, 2),
      labels = c("Male", "Female")
    ),

    race = factor(
      race_raw,
      levels = c(1, 2, 3, 4, 5),
      labels = c(
        "Non-Hispanic White",
        "Non-Hispanic Black",
        "Non-Hispanic other single race",
        "Non-Hispanic multiracial",
        "Hispanic"
      )
    ),

    income = factor(
      income_raw,
      levels = c(1, 2, 3, 4, 5, 6, 7),
      labels = c(
        "Under $15,000",
        "$15,000-24,999",
        "$25,000-34,999",
        "$35,000-49,999",
        "$50,000-99,999",
        "$100,000-199,999",
        "$200,000 or more"
      )
    ),

    vaping_group = factor(
      vaping,
      levels = c(0, 1),
      labels = c("Non-current user", "Current user")
    ),

    fmd_group = factor(
      fmd,
      levels = c(0, 1),
      labels = c("No", "Yes")
    )
  )
```

Now, just verify the recoding was successful.

```{r}
table(brfss$vaping_raw, brfss$vaping,
      useNA = "always")

table(brfss$fmd_raw, brfss$fmd,
      useNA = "always")

table(brfss$sex_raw, brfss$sex,
      useNA = "always")

table(brfss$race_raw, brfss$race,
      useNA = "always")

table(brfss$income_raw, brfss$income,
      useNA = "always")
```

Next step is to apply the inclusion/exclusion criteria. For this study, I will only explore U.S. states, therefore, Guam and Puerto Rico will be excluded. The age range for this project is 18-39 years of age, so I will exclude ages outside of this range. Also, must exclude those with missing exposure and outcome information as well as missing confounder information.

```{r}
# exclude respondents from outside of U.S. states
sample1 <- brfss %>%
  filter(state >= 1, state <= 56)

#then, restrict the data to ages 18-39
sample2 <- sample1 %>%
  filter(age >= 18, age <= 39)

#exclude those with missing exposure information
sample3 <- sample2 %>%
  filter(!is.na(vaping))

#exclude missing outcome information
sample4 <- sample3 %>%
  filter(!is.na(fmd))

#exclude missing confounder information
sample5 <- sample4 %>%
  filter(
    !is.na(age),
    !is.na(sex),
    !is.na(race),
    !is.na(income)
  )

```

Because the BRFSS uses complex survey sampling, the analyses needs to account for thus. The next step is to ensures that every respondent in the final analytic dataset has valid information for conducting survey-weighted statistical analyses.

```{r}
analytic_data <- sample5 %>%
  filter(
    !is.na(weight),
    is.finite(weight),
    weight > 0,
    !is.na(strata),
    !is.na(psu)
  )
```

Just as a precaution, I will calculate the sample size of every sample.

```{r}
sample_flow <- data.frame(
  Stage = c(
    "Original BRFSS dataset",
    "Participating states and DC",
    "Adults aged 18-39",
    "Valid vaping information",
    "Valid mental distress information",
    "Complete confounder information",
    "Valid survey design information"
  ),

  Remaining = c(
    nrow(brfss),
    nrow(sample1),
    nrow(sample2),
    nrow(sample3),
    nrow(sample4),
    nrow(sample5),
    nrow(analytic_data)
  )
)

sample_flow$Excluded <- c(
  0,
  -diff(sample_flow$Remaining)
)

sample_flow
```

Next, I want to assess my missing data.

```{r}
missing_summary <- sample2 %>%
  summarise(
    across(
      c(vaping, fmd, age, sex, race, income),
      ~ sum(is.na(.))
    )
  )

missing_summary

#now convert into percentages

missing_percent <- sample2 %>%
  summarise(
    across(
      c(vaping, fmd, age, sex, race, income),
      ~ round(mean(is.na(.)) * 100, 2)
    )
  )

missing_percent
```

I can see the amount of missingness for each variable of interest. Income particularly has a large amount of missing information.I will now check the preliminary unweighted comparisons for evaluating missingness.

```{r}
sample4 %>%
  mutate(
    included = complete.cases(
      age, sex, race, income
    )
  ) %>%
  group_by(included) %>%
  summarise(
    n = n(),
    mean_age = mean(age, na.rm = TRUE),
    vaping_percent = mean(vaping) * 100,
    fmd_percent = mean(fmd) * 100
  )
```

Now, creating the survey design.

BRFSS survey weights account for unequal selection probabilities and adjust for population representation. Strata and primary sampling units account for the complex sampling structure when estimating standard errors and confidence intervals. The survey design was constructed using the larger dataset before restricting it to the analytic subgroup to preserve the sampling structure for domain analysis. Standard domain variance estimation was used, with an adjustment for strata containing a single primary sampling unit in the original survey design.

```{r}
library(survey)

options(survey.lonely.psu = "adjust")
options(survey.adjust.domain.lonely = FALSE)


#Construct the design base
brfss_design_base <- brfss %>%
  filter(
    !is.na(weight),
    is.finite(weight),
    weight > 0,
    !is.na(strata),
    !is.na(psu)
  )

#Construct the survey design
design_full <- svydesign(
  ids = ~psu,
  strata = ~strata,
  weights = ~weight,
  data = brfss_design_base,
  nest = TRUE
)

#Define the analytic subpopulation
design <- subset(
  design_full,
  state >= 1 &
  state <= 56 &
  age >= 18 &
  age <= 39 &
  !is.na(vaping) &
  !is.na(fmd) &
  !is.na(sex) &
  !is.na(race) &
  !is.na(income)
)
```

Now, I must check that the sample sizes match.

```{r}
nrow(design$variables)

nrow(analytic_data)

degf(design)

stopifnot(
  nrow(design$variables) ==
  nrow(analytic_data)
)
```

Also load these packages:

```{r}
library(gtsummary)
library(gt)
```

## Descriptives

Now, I will generate descriptive tables that will display unweighted respondent counts and survey-weighted percentages, stratified by current vaping status.

```{r}
library(dplyr)
library(survey)
library(gt)

# Retain survey settings for later regression analyses
options(
  survey.lonely.psu = "adjust",
  survey.adjust.domain.lonely = FALSE)

# Extract analytic data and survey weights
table_data <- design$variables
table_data$survey_weight <- as.numeric(
  weights(design, type = "sampling")
)

# Function for categorical variables
cat_summary <- function(data, variable) {

  data %>%
    group_by(
  Category = .data[[variable]],
  .drop = FALSE
) %>%
    summarise(
      n = n(),
      weighted_n = sum(survey_weight),
      .groups = "drop"
    ) %>%
    mutate(
      percent = 100 * weighted_n / sum(weighted_n),
      Result = sprintf("%s (%.1f%%)", n, percent)
    ) %>%
    select(Category, Result)
}

# Function for continuous age
age_summary <- function(data) {

  avg <- weighted.mean(
    data$age,
    data$survey_weight
  )

  sd <- sqrt(weighted.mean(
    (data$age - avg)^2,
    data$survey_weight
  ))

  sprintf("%.1f (%.1f)", avg, sd)
}

# Divide participants by vaping status
non_current <- table_data %>%
  filter(vaping == 0)

current <- table_data %>%
  filter(vaping == 1)

# Create categorical sections
make_section <- function(variable, label) {

  overall <- cat_summary(table_data, variable)
  no <- cat_summary(non_current, variable)
  yes <- cat_summary(current, variable)

  overall %>%
    rename(Overall = Result) %>%
    left_join(
      rename(no, Non_current = Result),
      by = "Category"
    ) %>%
    left_join(
      rename(yes, Current = Result),
      by = "Category"
    ) %>%
    mutate(
      Characteristic = label,
      Category = as.character(Category)
    ) %>%
    select(
      Characteristic,
      Category,
      Overall,
      Non_current,
      Current
    )
}

# Combine all sections
table1 <- bind_rows(

  tibble(
    Characteristic = "Sample size",
    Category = "N",
    Overall = as.character(nrow(table_data)),
    Non_current = as.character(nrow(non_current)),
    Current = as.character(nrow(current))
  ),

  tibble(
    Characteristic = "Age (years)",
    Category = "Mean (SD)",
    Overall = age_summary(table_data),
    Non_current = age_summary(non_current),
    Current = age_summary(current)
  ),

  make_section("sex", "Sex"),

  make_section("race", "Race/ethnicity"),

  make_section("income", "Household income"),

  make_section("fmd_group", "Frequent mental distress")
)

# Display table
print(table1, n = Inf)
```

Now formatting the table.

```{r}
table1_formatted <- table1 %>%
  gt(
    groupname_col = "Characteristic",
    rowname_col = "Category"
  ) %>%
  cols_label(
    Overall = "Overall",
    Non_current = "Non-current users",
    Current = "Current users"
  ) %>%
  tab_header(
    title = "Table 1. Study Population Characteristics",
    subtitle = "Adults aged 18–39, BRFSS 2025"
  ) %>%
  tab_source_note(
    source_note = paste(
      "Categorical variables: unweighted n",
      "(weighted %). Continuous variables:",
      "weighted mean (SD)."
    )
  )

table1_formatted
```

Next, estimate the overall weighted prevalence of vaping and frequent mental distress.

```{r}
overall_prevalence <- table_data %>%
  summarise(
    N = n(),

    Vaping_n = sum(vaping == 1),

    Vaping_prevalence = 100 * weighted.mean(
      vaping,
      survey_weight
    ),

    FMD_n = sum(fmd == 1),

    FMD_prevalence = 100 * weighted.mean(
      fmd,
      survey_weight
    )
  )

overall_prevalence

#Now, calculate 95% Confidence Intervals of these prevalence estimates
vaping_prev <- svyciprop(
  ~I(vaping == 1),
  design,
  method = "logit"
)

fmd_prev <- svyciprop(
  ~I(fmd == 1),
  design,
  method = "logit"
)

# Weighted prevalence and 95% CI
coef(vaping_prev) * 100
confint(vaping_prev) * 100

coef(fmd_prev) * 100
confint(fmd_prev) * 100

```

Next, I will calculate frequent mental distress prevalence by vaping status.

```{r}
prevalence <- table_data %>%
  group_by(vaping_group) %>%
  summarise(
    N = n(),

    FMD_n = sum(fmd == 1),

    FMD_prevalence = 100 * weighted.mean(
      fmd,
      survey_weight
    ),

    .groups = "drop"
  )

prevalence
```

Now, I will calculate the prevalence difference.

```{r}
prevalence_difference <-
  prevalence$FMD_prevalence[
    prevalence$vaping_group == "Current user"
  ] -
  prevalence$FMD_prevalence[
    prevalence$vaping_group == "Non-current user"
  ]

prevalence_difference
```

Now, calculate confidence intervals by vaping status.

```{r}
prevalence_ci <- svyby(
  ~fmd,
  ~vaping_group,
  design,
  svymean,
  vartype = "ci"
)

prevalence_ci


#Now convert the estimates as percentages:
prevalence_ci <- prevalence_ci %>%
  mutate(
    FMD_prevalence = fmd * 100,
    Lower_CI = ci_l * 100,
    Upper_CI = ci_u * 100
  )

prevalence_ci
```

Now, I will create a figure for these results.

```{r}
prevalence_plot <- ggplot(
  prevalence_ci,
  aes(
    x = vaping_group,
    y = FMD_prevalence,
    fill = vaping_group
  )
) +
  geom_col(width = 0.55) +

  geom_errorbar(
    aes(
      ymin = Lower_CI,
      ymax = Upper_CI
    ),
    width = 0.15
  ) +

  geom_text(
    aes(
      y = Upper_CI,
      label = sprintf("%.1f%%", FMD_prevalence)
    ),
    vjust = -0.7,
    size = 5
  ) +

  scale_fill_manual(
    values = c(
      "Non-current user" = "blue",
      "Current user" = "red"
    )
  ) +

  scale_y_continuous(
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0, 0.15))
  ) +

  labs(
    title = "Prevalence of Frequent Mental Distress",
    subtitle = "By current e-cigarette use among adults aged 18–39",
    x = "E-cigarette use status",
    y = "Survey-weighted prevalence",
    caption = "Source: 2025 BRFSS. Error bars represent 95% confidence intervals."
  ) +

  theme_minimal(base_size = 14) +

  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold")
  )

prevalence_plot
```

Now, I will examine contingency tables.

```{r}
table(
  table_data$vaping_group,
  table_data$fmd_group
)
```

I will also examine the uneweighted row percentages.

```{r}
prop.table(
  table(
    table_data$vaping_group,
    table_data$fmd_group
  ),
  margin = 1
) * 100
```

## Crude Logistic Regression

The next step is to run the crude model before any adjustments.

```{r}
#Crude Logisitc regression
model1 <- svyglm(
  fmd ~ vaping,
  design = design,
  family = quasibinomial()
)

summary(model1)


#Extract results
# Crude odds ratio
exp(coef(model1)["vaping"])

# 95% confidence interval
exp(confint(model1)["vaping", ])

# P-value
summary(model1)$coefficients["vaping", 4]
```

The crude survey-weighted logistic regression demonstrated a statistically significant association between current e-cigarette use and frequent mental distress. Among adults aged 18–39, current e-cigarette users had 2.29 times the odds of experiencing frequent mental distress compared with non-current users (OR = 2.29; 95% CI: 2.09–2.50; p \< 0.001). However, this model did not account for potential confounding variables. Therefore, a multivariable logistic regression model will be conducted to determine whether this association persists after adjusting for age, sex, race/ethnicity, and household income.

## Adjusted Logistic Regression

I will conduct a multivariable survey-weighted logistic regression to examine the association between current e-cigarette use and frequent mental distress after adjusting for age, sex, race/ethnicity, and household income. These potential confounders were selected a priori based on existing literature and their potential relationships with both the exposure and outcome.

```{r}
#Adjusted Logisitc regression
model2 <- svyglm(
  fmd ~ vaping + age + sex + race + income,
  design = design,
  family = quasibinomial()
)

summary(model2)
```

Now, I extract the adjusted ORs, CIs, and p-values.

```{r}
#Adjusted odds ratio
exp(coef(model2)["vaping"])

#95% confidence interval
exp(confint(model2)["vaping", ])

#P-value
summary(model2)$coefficients["vaping", 4]
```

The multivariable survey-weighted logistic regression demonstrated a statistically significant association between current e-cigarette use and frequent mental distress after adjusting for age, sex, race/ethnicity, and household income. Current e-cigarette users had 2.15 times the odds of experiencing frequent mental distress compared with non-current users (aOR = 2.15; 95% CI: 1.96–2.36; p \< 0.001). Although the association was slightly attenuated following adjustment, current e-cigarette use remained significantly associated with frequent mental distress.

Next, I will just verify model convergence and verify that both models use the same sample.

```{r}
#Model Convergence 
model1$converged

model2$converged


nobs(model1)

nobs(model2)

stopifnot(
  nobs(model1) == nobs(model2))
```

Since both the crude and adjusted models use the same sample, I will compare the crude and adjusted ORs to examine whether adjustment for potential confounders changes the estimated association.

```{r}
#Compare crude and adjusted ORs
crude_or <- exp(
  coef(model1)["vaping"]
)

adjusted_or <- exp(
  coef(model2)["vaping"]
)

percent_change <- 100 * (
  (adjusted_or - crude_or) / crude_or
)

comparison <- data.frame(
  Crude_OR = crude_or,
  Adjusted_OR = adjusted_or,
  Percent_change = percent_change
)

comparison
```

After adjusting for age, sex, race/ethnicity, and household income, the odds ratio decreased from 2.29 to 2.15, representing a 5.79% reduction. Although adjustment slightly attenuated the observed association, current e-cigarette use remained significantly associated with frequent mental distress. All four potential confounders were retained because they were selected a priori based on existing literature and their conceptual relationships with both the exposure and outcome. Changes between crude and adjusted odds ratios were interpreted cautiously because they may reflect both confounding and the noncollapsibility of odds ratios.

## Binary Logistic Regression

First, I need to verify the binary outcome and model convergence.

```{r}
#Model Convergence 
table(table_data$fmd, useNA = "always")

model1$converged
model2$converged

nobs(model1)
nobs(model2)
```

Both regression models successfully converged. Additionally, the crude and adjusted models were fitted using the same analytic sample of 61,106 respondents, allowing comparison of the estimates without differences in sample composition.

Now, I will check for sparse data and separation

```{r}
#Sparse Data and Separation
table(table_data$vaping, table_data$fmd)

table(table_data$sex, table_data$fmd)

table(table_data$race, table_data$fmd)

table(table_data$income, table_data$fmd)

coef(model2)

sqrt(diag(vcov(model2)))
```

The final analytic sample consisted of 61,106 respondents, of whom 12,405 reported frequent mental distress. All examined exposure–outcome and covariate–outcome combinations contained substantial numbers of observations, with no zero cell counts. The adjusted model successfully converged, and the regression coefficients and available standard errors did not indicate obvious estimation instability. Therefore, no categories were combined or excluded due to sparse data.

Now, assessing multicollinearity.

```{r}
#Multicollinearity
library(car)

vif_results <- vif(model2)

vif_results
```

Multicollinearity was assessed using generalized variance inflation factors (GVIFs). Adjusted GVIF values ranged from 1.022 to 1.064, with all values substantially below the suggested investigation threshold of 2.24. These findings indicated no evidence of substantial multicollinearity among the predictors. Therefore, all four prespecified potential confounders were retained in the adjusted model.

Assessing linearity on the logit scale.

```{r}
#Linearity on the logit scale
model_spline <- svyglm(
  fmd ~ vaping +
    splines::ns(age, df = 3) +
    sex + race + income,
  design = design,
  family = quasibinomial()
)

linearity_test <- anova(
  model2,
  model_spline,
  method = "Wald",
  force = TRUE
)

linearity_test
```

The linearity assumption was assessed by comparing the adjusted logistic regression model containing a linear age term with a model incorporating a natural spline for age. A design-adjusted Wald test indicated insufficient evidence of nonlinearity (F(2, 59,802) = 1.32, p = 0.268). Therefore, age was retained as a continuous linear predictor in the final adjusted model to maintain parsimony and interpretability.

```{r}
primary_model <- model2

summary(primary_model)
```

Based on the diagnostic assessments, the original multivariable survey-weighted logistic regression model was retained as the primary model. Age was modeled continuously, and sex, race/ethnicity, and household income were modeled categorically. There was no evidence of substantial multicollinearity, sparse data in the examined categories, or a nonlinear age specification being necessary.

Checking influential observations.

```{r}
#First fitting the diagnostic model 

diagnostic_data <- table_data %>%
  mutate(
    scaled_weight = survey_weight /
      mean(survey_weight)
  )

diagnostic_model <- glm(
  formula(primary_model),
  data = diagnostic_data,
  weights = scaled_weight,
  family = quasibinomial()
)

#Now, calculate Cook's Distance
cook <- cooks.distance(diagnostic_model)

summary(cook)

max(cook)


#Generate plot for Cook's Distance
plot(
  cook,
  type = "h",
  main = "Cook's Distance for Logistic Regression",
  xlab = "Observation",
  ylab = "Cook's distance"
)

abline(
  h = 4 / nrow(diagnostic_data),
  col = "red",
  lty = 2
)
```

Now, checking potentially influential observations.

```{r}
#Potentially influential observations 
cook_threshold <- 4 / nrow(diagnostic_data)

sum(cook > cook_threshold)

mean(cook > cook_threshold) * 100

sum(cook > 1)
```

Checking the top ten Cook's Distances.

```{r}
#Top 10 observations 
top_influential <- head(
  order(cook, decreasing = TRUE),
  10
)

diagnostic_data[top_influential, ] %>%
  select(
    age,
    sex,
    race,
    income,
    vaping,
    fmd,
    survey_weight
  ) %>%
  mutate(
    Cooks_distance = cook[top_influential]
  )
```

Potentially influential observations were assessed using Cook's distance from the weighted logistic regression model. The maximum Cook's distance was 0.0626, with no observations exceeding the conventional threshold of 1. Using the 4/n screening threshold, 5,006 observations (8.19%) were identified as potentially influential. Given the large sample size and resulting low screening threshold, exceeding this threshold alone was not considered sufficient justification for exclusion. No observations were excluded solely on the basis of Cook's distance. This assessment was exploratory because conventional Cook's distance does not fully account for the complex BRFSS sampling design.

## Effect Measure Modification

```{r}
#Next, I will assess whether sex modifies the association between current e-cigarette use and frequent mental distress by incorporating an interaction term between vaping and sex in the adjusted logistic regression model. A design-adjusted Wald test will be conducted to determine whether the association differs significantly by sex.


with(
  table_data,
  table(sex, vaping, fmd)
)


#Fitting the interaction model 
model3 <- svyglm(
  fmd ~ vaping * sex + age + race + income,
  design = design,
  family = quasibinomial()
)

summary(model3)

model3$converged

#Testing the interaction
interaction_test <- regTermTest(
  model3,
  ~vaping:sex,
  method = "Wald"
)

interaction_test

#95% Confidence Intervals
contrast_or <- function(model, terms) {

  L <- setNames(
    rep(0, length(coef(model))),
    names(coef(model))
  )

  stopifnot(
    all(terms %in% names(L))
  )

  L[terms] <- 1

  estimate <- sum(
    L * coef(model)
  )

  se <- sqrt(
    drop(t(L) %*% vcov(model) %*% L)
  )

  critical <- qt(
    0.975,
    df.residual(model)
  )

  c(
    OR = exp(estimate),

    Lower_CI = exp(
      estimate - critical * se
    ),

    Upper_CI = exp(
      estimate + critical * se
    )
  )
}
```

Effect modification by sex was assessed by incorporating an interaction term between current e-cigarette use and sex into the adjusted survey-weighted logistic regression model. The design-adjusted Wald test indicated that the interaction was not statistically significant (F(1, 59,803) = 1.26, p = 0.263). Therefore, there was insufficient evidence that the association between current e-cigarette use and frequent mental distress differed by sex on the odds ratio scale. The adjusted model without the interaction term was retained as the primary model.

Even though the interaction was not statistically signifcant, I will still calculate the sex-specific estimates to address my secondary research objective.

```{r}

#Now calculate the sex-specific estimates
male_result <- contrast_or(
  model3,
  "vaping"
)

female_result <- contrast_or(
  model3,
  c("vaping", "vaping:sexFemale")
)

interaction_results <- rbind(
  Male = male_result,
  Female = female_result
)

interaction_results

#Next, calculate the ratio of ORs
interaction_ratio <- contrast_or(
  model3,
  "vaping:sexFemale"
)

interaction_ratio

```

Sex-specific adjusted odds ratios were calculated using linear contrasts from the interaction model. After adjusting for age, race/ethnicity, and household income, male current e-cigarette users had 2.04 times the odds of frequent mental distress compared with male non-current users (aOR = 2.04; 95% CI: 1.81–2.31). Similarly, female current e-cigarette users had 2.27 times the odds of frequent mental distress compared with female non-current users (aOR = 2.27; 95% CI: 1.97–2.61). Although the estimated association was stronger among females, the ratio of odds ratios was not statistically significant (ratio of ORs = 1.11; 95% CI: 0.92–1.34; p = 0.263). These findings indicated insufficient evidence of effect modification by sex on the odds ratio scale. Therefore, the adjusted model without the interaction term was retained as the primary model.

## Sensitivity

A sensitivity analysis will be conducted to evaluate the potential impact of excluding respondents with missing household income information. Logistic regression models excluding household income as a covariate will be compared between the larger eligible sample and the complete-case analytic sample.

```{r}
#Create the larger survey subpopulation
design_sensitivity <- subset(
  design_full,
  state >= 1 &
  state <= 56 &
  age >= 18 &
  age <= 39 &
  !is.na(vaping) &
  !is.na(fmd) &
  !is.na(sex) &
  !is.na(race)
)

nrow(design_sensitivity$variables)

#Fit the model using this sample 
model_sensitivity <- svyglm(
  fmd ~ vaping + age + sex + race,
  design = design_sensitivity,
  family = quasibinomial()
)

summary(model_sensitivity)

#Now using complete-case sample
model_complete_no_income <- svyglm(
  fmd ~ vaping + age + sex + race,
  design = design,
  family = quasibinomial()
)

summary(model_complete_no_income)

#Now, comparing all three
sensitivity_results <- data.frame(

  Model = c(
    "Larger sample without income",
    "Complete-case sample without income",
    "Complete-case sample with income"
  ),

  N = c(
    nobs(model_sensitivity),
    nobs(model_complete_no_income),
    nobs(model2)
  ),

  OR = c(
    exp(coef(model_sensitivity)["vaping"]),
    exp(coef(model_complete_no_income)["vaping"]),
    exp(coef(model2)["vaping"])
  ),

  Lower_CI = c(
    exp(confint(model_sensitivity)["vaping", 1]),
    exp(confint(model_complete_no_income)["vaping", 1]),
    exp(confint(model2)["vaping", 1])
  ),

  Upper_CI = c(
    exp(confint(model_sensitivity)["vaping", 2]),
    exp(confint(model_complete_no_income)["vaping", 2]),
    exp(confint(model2)["vaping", 2])
  )
)

sensitivity_results
```

A sensitivity analysis was conducted to assess the potential impact of excluding respondents with missing household income information. The larger eligible sample included 72,731 respondents, of whom 11,625 (15.98%) were excluded from the primary analysis due to missing income information. When comparing models adjusted for age, sex, and race/ethnicity, restricting the analysis to respondents with complete income information reduced the odds ratio from 2.35 to 2.28, representing a 2.99% reduction. Further adjustment for household income in the complete-case sample reduced the odds ratio to 2.15. Across all three models, current e-cigarette use remained significantly associated with frequent mental distress. These findings suggest that the observed association was relatively robust to the exclusion of respondents with missing income information, although the possibility of selection bias cannot be ruled out.

```{r}
table4 <- sensitivity_results %>%

  mutate(
    CI = sprintf(
      "%.2f–%.2f",
      Lower_CI,
      Upper_CI
    ),

    OR = sprintf("%.2f", OR)
  ) %>%

  select(Model, N, OR, CI) %>%

  gt() %>%

  cols_label(
    Model = "Regression model",
    N = "Sample size",
    OR = "Adjusted OR",
    CI = "95% CI"
  ) %>%

  fmt_number(
    columns = N,
    decimals = 0,
    use_seps = TRUE
  ) %>%

  tab_header(
    title = "Table 4. Sensitivity Analysis for Missing Household Income"
  ) %>%

  tab_source_note(
    source_note = paste(
      "All models adjusted for age, sex,",
      "and race/ethnicity. The primary model",
      "additionally adjusted for household income.",
      "All models account for the BRFSS survey design."
    )
  )

table4
```

## Generating Remaining Tables and Figures

Generating table for Primary Regression

```{r}
#Table for Primary Regression results

extract_or <- function(model, term, label) {

  ci <- confint(model)[term, ]

  data.frame(
    Model = label,
    N = nobs(model),
    OR = unname(exp(coef(model)[term])),
    Lower_CI = exp(ci[1]),
    Upper_CI = exp(ci[2]),
    P_value = coef(summary(model))[term, 4]
  )
}

#The Results 
regression_results <- bind_rows(

  extract_or(
    model1,
    "vaping",
    "Crude model"
  ),

  extract_or(
    primary_model,
    "vaping",
    "Adjusted model"
  )
)

regression_results

#Formatting the Results
table2 <- regression_results %>%

  mutate(
    CI = sprintf("%.2f–%.2f", Lower_CI, Upper_CI),

    OR = sprintf("%.2f", OR),

    P_value = ifelse(
      P_value < 0.001,
      "<0.001",
      sprintf("%.3f", P_value)
    )
  ) %>%

  select(Model, N, OR, CI, P_value) %>%

  gt() %>%

  cols_label(
    Model = "Regression model",
    N = "Sample size",
    OR = "Odds ratio",
    CI = "95% CI",
    P_value = "P-value"
  ) %>%

  fmt_number(
    columns = N,
    decimals = 0,
    use_seps = TRUE
  ) %>%

  tab_header(
    title = "Table 2. Association Between Current E-Cigarette Use and Frequent Mental Distress"
  ) %>%

  tab_source_note(
    source_note = paste(
      "Reference group: non-current e-cigarette users.",
      "Adjusted model includes age, sex, race/ethnicity",
      "and household income.",
      "Both models account for the BRFSS survey design."
    )
  )

table2

```

Generating Table for Effect Modification by Sex

```{r}
#EMM Table 
table3_data <- rbind(
  interaction_results,
  "Ratio of ORs (female/male)" = interaction_ratio
) %>%
  as.data.frame() %>%
  tibble::rownames_to_column("Comparison")

#Formatting the Table
table3 <- table3_data %>%

  mutate(
    CI = sprintf("%.2f–%.2f", Lower_CI, Upper_CI),
    OR = sprintf("%.2f", OR)
  ) %>%

  select(Comparison, OR, CI) %>%

  gt() %>%

  cols_label(
    Comparison = "Comparison",
    OR = "Estimate",
    CI = "95% CI"
  ) %>%

  tab_header(
    title = "Table 3. Effect Modification by Sex"
  ) %>%

  tab_source_note(
    source_note = paste(
      "Adjusted for age, race/ethnicity,",
      "and household income.",
      "Reference group: non-current users within each sex."
    )
  ) %>%

  tab_source_note(
    source_note = paste(
      "P-value for interaction:",
      format.pval(
        interaction_test$p,
        digits = 3,
        eps = 0.001
      )
    )
  )

table3

```

Generating Figures for ORs

Crude VS Adjusted ORs

```{r}
#Crude VS Adjusted ORs
primary_plot <- regression_results %>%
  mutate(
    Model = factor(
      Model,
      levels = c("Crude model", "Adjusted model")
    )
  ) %>%
  ggplot(aes(x = Model, y = OR, fill = Model)) +

  geom_col(width = 0.55) +

  geom_errorbar(
    aes(ymin = Lower_CI, ymax = Upper_CI),
    width = 0.15
  ) +

  geom_text(
    aes(y = Upper_CI + 0.12,
        label = sprintf("%.2f", OR)),
    size = 5,
    fontface = "bold"
  ) +

  geom_hline(
    yintercept = 1,
    linetype = "dashed",
    color = "black"
  ) +

  scale_fill_manual(
    values = c("blue", "red")
  ) +

  scale_y_continuous(
    limits = c(0, 3),
    breaks = seq(0, 3, 0.5)
  ) +

  labs(
    title = "Current E-Cigarette Use and Frequent Mental Distress",
    subtitle = "Crude and adjusted survey-weighted logistic regression",
    x = NULL,
    y = "Odds Ratio (95% CI)",
    caption = "Adjusted for age, sex, race/ethnicity, and household income."
  ) +

  theme_minimal(base_size = 14) +

  theme(
    legend.position = "none",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  )

primary_plot



```

Sex-specific aORs

```{r}
#Sex-specific aORs Figure
sex_plot_data <- as.data.frame(interaction_results) %>%
  tibble::rownames_to_column("Sex") %>%
  mutate(
    Sex = factor(Sex, levels = c("Male", "Female"))
  )


sex_plot <- ggplot(
  sex_plot_data,
  aes(x = Sex, y = OR, fill = Sex)
) +

  geom_col(width = 0.55) +

  geom_errorbar(
    aes(ymin = Lower_CI, ymax = Upper_CI),
    width = 0.15
  ) +

  geom_text(
    aes(y = Upper_CI + 0.12,
        label = sprintf("%.2f", OR)),
    size = 5,
    fontface = "bold"
  ) +

  geom_hline(
    yintercept = 1,
    linetype = "dashed",
    color = "black"
  ) +

  scale_fill_manual(
    values = c("blue", "pink")
  ) +

  scale_y_continuous(
    limits = c(0, 3),
    breaks = seq(0, 3, 0.5)
  ) +

  labs(
    title = "E-Cigarette Use and Frequent Mental Distress by Sex",
    subtitle = paste(
      "P-value for interaction =",
      round(interaction_test$p, 3)
    ),
    x = NULL,
    y = "Adjusted Odds Ratio (95% CI)",
    caption = "Adjusted for age, race/ethnicity, and household income."
  ) +

  theme_minimal(base_size = 14) +

  theme(
    legend.position = "none",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  )

sex_plot
```

Sensitivity Analysis Figure

```{r}
#Sensitivity Figure

sensitivity_plot <- sensitivity_results %>%
  mutate(
    Model = factor(
      Model,
      levels = c(
        "Larger sample without income",
        "Complete-case sample without income",
        "Complete-case sample with income"
      ),
      labels = c(
        "Larger sample\nWithout income",
        "Complete cases\nWithout income",
        "Complete cases\nWith income"
      )
    )
  ) %>%

  ggplot(aes(x = Model, y = OR, group = 1)) +

  geom_line(
    color = "black",
    linewidth = 1
  ) +

  geom_point(
    color = "blue",
    size = 4
  ) +

  geom_errorbar(
    aes(ymin = Lower_CI, ymax = Upper_CI),
    width = 0.12,
    color = "blue"
  ) +

  geom_text(
    aes(y = Upper_CI + 0.12,
        label = sprintf("%.2f", OR)),
    size = 5,
    fontface = "bold"
  ) +

  geom_hline(
    yintercept = 1,
    linetype = "dashed",
    color = "green"
  ) +

  scale_y_continuous(
    limits = c(0.8, 3),
    breaks = seq(1, 3, 0.5)
  ) +

  labs(
    title = "Sensitivity Analysis for Missing Household Income",
    subtitle = "Impact of sample restriction and income adjustment",
    x = NULL,
    y = "Adjusted Odds Ratio (95% CI)",
    caption = "All models adjusted for age, sex, and race/ethnicity."
  ) +

  theme_minimal(base_size = 14) +

  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  )

sensitivity_plot
```

## Overall Conclusion
Among 61,106 adults aged 18–39, current e-cigarette use was significantly associated with frequent mental distress after adjusting for age, sex, race/ethnicity, and household income (aOR = 2.15; 95% CI: 1.96–2.36; p < 0.001). Model diagnostics supported retaining the original adjusted model, and there was insufficient evidence of effect modification by sex (p = 0.263). The sensitivity analysis further demonstrated that the association was relatively robust to the exclusion of respondents with missing household income information. Overall, these findings highlight the relationship between e-cigarette use and mental health among young adults and support the need for integrated tobacco prevention and mental health initiatives. However, given the cross-sectional study design, causal relationships and temporal ordering cannot be established.

