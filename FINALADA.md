ADA Final Project
================
Theresa Xuan Nguyen
2026-12-01

- [Associations between Frequent Mental Distress and E-Cigarette Use
  among Young Adults in the United States: A Cross-Sectional Analysis of
  the 2025 Behavioral Risk Factor Surveillance
  System](#associations-between-frequent-mental-distress-and-e-cigarette-use-among-young-adults-in-the-united-states-a-cross-sectional-analysis-of-the-2025-behavioral-risk-factor-surveillance-system)
- [Descriptives](#descriptives)
- [Crude Logistic Regression](#crude-logistic-regression)
- [Adjusted Logistic Regression](#adjusted-logistic-regression)
- [Binary Logistic Regression](#binary-logistic-regression)
- [Effect Measure Modification](#effect-measure-modification)
- [Sensitivity](#sensitivity)
- [Generating Remaining Tables and
  Figures](#generating-remaining-tables-and-figures)
- [Overall Conclusion](#overall-conclusion)

## Associations between Frequent Mental Distress and E-Cigarette Use among Young Adults in the United States: A Cross-Sectional Analysis of the 2025 Behavioral Risk Factor Surveillance System

#### Theresa Xuan Nguyen

The following contains all the necessary code to run the analysis for
this research project.

Loading packages and open the dataset:

``` r
#First, loading all necessary packages

library(haven) 
library(tidyverse)
```

    ## ── Attaching core tidyverse packages ──────────────────────── tidyverse 2.0.0 ──
    ## ✔ dplyr     1.2.1     ✔ readr     2.2.0
    ## ✔ forcats   1.0.1     ✔ stringr   1.6.0
    ## ✔ ggplot2   4.0.2     ✔ tibble    3.3.1
    ## ✔ lubridate 1.9.5     ✔ tidyr     1.3.2
    ## ✔ purrr     1.2.1     
    ## ── Conflicts ────────────────────────────────────────── tidyverse_conflicts() ──
    ## ✖ dplyr::filter() masks stats::filter()
    ## ✖ dplyr::lag()    masks stats::lag()
    ## ℹ Use the conflicted package (<http://conflicted.r-lib.org/>) to force all conflicts to become errors

``` r
library(readr)
library(dbplyr) 
```

    ## 
    ## Attaching package: 'dbplyr'
    ## 
    ## The following objects are masked from 'package:dplyr':
    ## 
    ##     ident, sql

``` r
library(openxlsx) 
library(pacman)
library(haven)
library(survey)
```

    ## Loading required package: grid
    ## Loading required package: Matrix
    ## 
    ## Attaching package: 'Matrix'
    ## 
    ## The following objects are masked from 'package:tidyr':
    ## 
    ##     expand, pack, unpack
    ## 
    ## Loading required package: survival
    ## 
    ## Attaching package: 'survey'
    ## 
    ## The following object is masked from 'package:graphics':
    ## 
    ##     dotchart

``` r
#then, opening the dataset
#The dataset is from the BRFSS 2025.
  
BRFSS2025 <- read_xpt("LLCP2025.XPT ")
```

After loading, the next step is to rename my variables.

``` r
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
```

    ## [1] 356158     10

``` r
head(brfss)
```

    ## # A tibble: 6 × 10
    ##   vaping_raw fmd_raw   age sex_raw race_raw income_raw weight strata        psu
    ##        <dbl>   <dbl> <dbl>   <dbl>    <dbl>      <dbl>  <dbl>  <dbl>      <dbl>
    ## 1          1       2    71       2        2          4   135.  11011 2025000001
    ## 2          1       1    80       2        1          9   190.  11011 2025000002
    ## 3          1       1    68       2        1          9   472.  11011 2025000003
    ## 4          1       1    80       1        1          9   474.  11011 2025000004
    ## 5          1       2    64       1        1          5   662.  11011 2025000005
    ## 6          1       1    80       1        1          7   309.  11011 2025000006
    ## # ℹ 1 more variable: state <dbl>

``` r
str(brfss)
```

    ## tibble [356,158 × 10] (S3: tbl_df/tbl/data.frame)
    ##  $ vaping_raw: num [1:356158] 1 1 1 1 1 1 1 1 1 1 ...
    ##   ..- attr(*, "label")= chr "CURRENT E-CIGARETTE USER CALCULATED VARI"
    ##  $ fmd_raw   : num [1:356158] 2 1 1 1 2 1 2 1 1 1 ...
    ##   ..- attr(*, "label")= chr "COMPUTED MENTAL HEALTH STATUS"
    ##  $ age       : num [1:356158] 71 80 68 80 64 80 80 73 61 80 ...
    ##   ..- attr(*, "label")= chr "IMPUTED AGE VALUE COLLAPSED ABOVE 80"
    ##  $ sex_raw   : num [1:356158] 2 2 2 1 1 1 2 1 1 2 ...
    ##   ..- attr(*, "label")= chr "SEX OF RESPONDENT"
    ##  $ race_raw  : num [1:356158] 2 1 1 1 1 1 1 1 1 1 ...
    ##   ..- attr(*, "label")= chr "COMPUTED FIVE LEVEL RACE/ETHNICITY CATEG"
    ##  $ income_raw: num [1:356158] 4 9 9 9 5 7 6 2 9 6 ...
    ##   ..- attr(*, "label")= chr "COMPUTED INCOME CATEGORIES"
    ##  $ weight    : num [1:356158] 135 190 472 474 662 ...
    ##   ..- attr(*, "label")= chr "FINAL WEIGHT: LAND-LINE AND CELL-PHONE D"
    ##  $ strata    : num [1:356158] 11011 11011 11011 11011 11011 ...
    ##   ..- attr(*, "label")= chr "SAMPLE DESIGN STRATIFICATION VARIABLE"
    ##  $ psu       : num [1:356158] 2.03e+09 2.03e+09 2.03e+09 2.03e+09 2.03e+09 ...
    ##   ..- attr(*, "label")= chr "PRIMARY SAMPLING UNIT"
    ##  $ state     : num [1:356158] 1 1 1 1 1 1 1 1 1 1 ...
    ##   ..- attr(*, "label")= chr "STATE FIPS CODE"

Now, I will recode the variables. This is to create cleaned analytical
variables while retaining the raw codes for verification.

``` r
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

``` r
table(brfss$vaping_raw, brfss$vaping,
      useNA = "always")
```

    ##       
    ##             0      1   <NA>
    ##   1    315328      0      0
    ##   2         0  19183      0
    ##   9         0      0  21647
    ##   <NA>      0      0      0

``` r
table(brfss$fmd_raw, brfss$fmd,
      useNA = "always")
```

    ##       
    ##             0      1   <NA>
    ##   1    208060      0      0
    ##   2     91402      0      0
    ##   3         0  50212      0
    ##   9         0      0   6484
    ##   <NA>      0      0      0

``` r
table(brfss$sex_raw, brfss$sex,
      useNA = "always")
```

    ##       
    ##          Male Female   <NA>
    ##   1    168462      0      0
    ##   2         0 187696      0
    ##   <NA>      0      0      0

``` r
table(brfss$race_raw, brfss$race,
      useNA = "always")
```

    ##       
    ##        Non-Hispanic White Non-Hispanic Black Non-Hispanic other single race
    ##   1                258095                  0                              0
    ##   2                     0              26043                              0
    ##   3                     0                  0                          19885
    ##   4                     0                  0                              0
    ##   5                     0                  0                              0
    ##   9                     0                  0                              0
    ##   <NA>                  0                  0                              0
    ##       
    ##        Non-Hispanic multiracial Hispanic   <NA>
    ##   1                           0        0      0
    ##   2                           0        0      0
    ##   3                           0        0      0
    ##   4                        8729        0      0
    ##   5                           0    35081      0
    ##   9                           0        0   8322
    ##   <NA>                        0        0      3

``` r
table(brfss$income_raw, brfss$income,
      useNA = "always")
```

    ##       
    ##        Under $15,000 $15,000-24,999 $25,000-34,999 $35,000-49,999
    ##   1            15694              0              0              0
    ##   2                0          25542              0              0
    ##   3                0              0          31691              0
    ##   4                0              0              0          37977
    ##   5                0              0              0              0
    ##   6                0              0              0              0
    ##   7                0              0              0              0
    ##   9                0              0              0              0
    ##   <NA>             0              0              0              0
    ##       
    ##        $50,000-99,999 $100,000-199,999 $200,000 or more  <NA>
    ##   1                 0                0                0     0
    ##   2                 0                0                0     0
    ##   3                 0                0                0     0
    ##   4                 0                0                0     0
    ##   5             86261                0                0     0
    ##   6                 0            64577                0     0
    ##   7                 0                0            23366     0
    ##   9                 0                0                0 71050
    ##   <NA>              0                0                0     0

Next step is to apply the inclusion/exclusion criteria. For this study,
I will only explore U.S. states, therefore, Guam and Puerto Rico will be
excluded. The age range for this project is 18-39 years of age, so I
will exclude ages outside of this range. Also, must exclude those with
missing exposure and outcome information as well as missing confounder
information.

``` r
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

Because the BRFSS uses complex survey sampling, the analyses needs to
account for thus. The next step is to ensures that every respondent in
the final analytic dataset has valid information for conducting
survey-weighted statistical analyses.

``` r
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

``` r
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

    ##                               Stage Remaining Excluded
    ## 1            Original BRFSS dataset    356158        0
    ## 2       Participating states and DC    350386     5772
    ## 3                 Adults aged 18-39     80551   269835
    ## 4          Valid vaping information     75149     5402
    ## 5 Valid mental distress information     74033     1116
    ## 6   Complete confounder information     61106    12927
    ## 7   Valid survey design information     61106        0

Next, I want to assess my missing data.

``` r
missing_summary <- sample2 %>%
  summarise(
    across(
      c(vaping, fmd, age, sex, race, income),
      ~ sum(is.na(.))
    )
  )

missing_summary
```

    ## # A tibble: 1 × 6
    ##   vaping   fmd   age   sex  race income
    ##    <int> <int> <int> <int> <int>  <int>
    ## 1   5402  1243     0     0  1590  15450

``` r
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

    ## # A tibble: 1 × 6
    ##   vaping   fmd   age   sex  race income
    ##    <dbl> <dbl> <dbl> <dbl> <dbl>  <dbl>
    ## 1   6.71  1.54     0     0  1.97   19.2

I can see the amount of missingness for each variable of interest.
Income particularly has a large amount of missing information.I will now
check the preliminary unweighted comparisons for evaluating missingness.

``` r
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

    ## # A tibble: 2 × 5
    ##   included     n mean_age vaping_percent fmd_percent
    ##   <lgl>    <int>    <dbl>          <dbl>       <dbl>
    ## 1 FALSE    12927     26.6           13.1        20.7
    ## 2 TRUE     61106     29.6           14.3        20.3

Now, creating the survey design.

BRFSS survey weights account for unequal selection probabilities and
adjust for population representation. Strata and primary sampling units
account for the complex sampling structure when estimating standard
errors and confidence intervals. The survey design was constructed using
the larger dataset before restricting it to the analytic subgroup to
preserve the sampling structure for domain analysis. Standard domain
variance estimation was used, with an adjustment for strata containing a
single primary sampling unit in the original survey design.

``` r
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

``` r
nrow(design$variables)
```

    ## [1] 61106

``` r
nrow(analytic_data)
```

    ## [1] 61106

``` r
degf(design)
```

    ## [1] 59817

``` r
stopifnot(
  nrow(design$variables) ==
  nrow(analytic_data)
)
```

Also load these packages:

``` r
library(gtsummary)
library(gt)
```

## Descriptives

Now, I will generate descriptive tables that will display unweighted
respondent counts and survey-weighted percentages, stratified by current
vaping status.

``` r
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

    ## # A tibble: 18 × 5
    ##    Characteristic           Category                 Overall Non_current Current
    ##    <chr>                    <chr>                    <chr>   <chr>       <chr>  
    ##  1 Sample size              N                        61106   52376       8730   
    ##  2 Age (years)              Mean (SD)                28.8 (… 29.0 (6.3)  27.8 (…
    ##  3 Sex                      Male                     32282 … 27213 (50.… 5069 (…
    ##  4 Sex                      Female                   28824 … 25163 (49.… 3661 (…
    ##  5 Race/ethnicity           Non-Hispanic White       37960 … 32117 (52.… 5843 (…
    ##  6 Race/ethnicity           Non-Hispanic Black       5085 (… 4525 (12.6… 560 (9…
    ##  7 Race/ethnicity           Non-Hispanic other sing… 4811 (… 4184 (9.3%) 627 (6…
    ##  8 Race/ethnicity           Non-Hispanic multiracial 2546 (… 2032 (3.8%) 514 (5…
    ##  9 Race/ethnicity           Hispanic                 10704 … 9518 (21.4… 1186 (…
    ## 10 Household income         Under $15,000            3381 (… 2879 (5.6%) 502 (5…
    ## 11 Household income         $15,000-24,999           4525 (… 3777 (7.7%) 748 (8…
    ## 12 Household income         $25,000-34,999           6410 (… 5240 (10.3… 1170 (…
    ## 13 Household income         $35,000-49,999           8175 (… 6640 (12.6… 1535 (…
    ## 14 Household income         $50,000-99,999           19034 … 16183 (30.… 2851 (…
    ## 15 Household income         $100,000-199,999         14770 … 13202 (24.… 1568 (…
    ## 16 Household income         $200,000 or more         4811 (… 4455 (9.0%) 356 (4…
    ## 17 Frequent mental distress No                       48701 … 42950 (81.… 5751 (…
    ## 18 Frequent mental distress Yes                      12405 … 9426 (18.4… 2979 (…

Now formatting the table.

``` r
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

<div id="gjyjcxhset" style="padding-left:0px;padding-right:0px;padding-top:10px;padding-bottom:10px;overflow-x:auto;overflow-y:auto;width:auto;height:auto;">
<style>#gjyjcxhset table {
  font-family: system-ui, 'Segoe UI', Roboto, Helvetica, Arial, sans-serif, 'Apple Color Emoji', 'Segoe UI Emoji', 'Segoe UI Symbol', 'Noto Color Emoji';
  -webkit-font-smoothing: antialiased;
  -moz-osx-font-smoothing: grayscale;
}
&#10;#gjyjcxhset thead, #gjyjcxhset tbody, #gjyjcxhset tfoot, #gjyjcxhset tr, #gjyjcxhset td, #gjyjcxhset th {
  border-style: none;
}
&#10;#gjyjcxhset p {
  margin: 0;
  padding: 0;
}
&#10;#gjyjcxhset .gt_table {
  display: table;
  border-collapse: collapse;
  line-height: normal;
  margin-left: auto;
  margin-right: auto;
  color: #333333;
  font-size: 16px;
  font-weight: normal;
  font-style: normal;
  background-color: #FFFFFF;
  width: auto;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #A8A8A8;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #A8A8A8;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
}
&#10;#gjyjcxhset .gt_caption {
  padding-top: 4px;
  padding-bottom: 4px;
}
&#10;#gjyjcxhset .gt_title {
  color: #333333;
  font-size: 125%;
  font-weight: initial;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-color: #FFFFFF;
  border-bottom-width: 0;
}
&#10;#gjyjcxhset .gt_subtitle {
  color: #333333;
  font-size: 85%;
  font-weight: initial;
  padding-top: 3px;
  padding-bottom: 5px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-color: #FFFFFF;
  border-top-width: 0;
}
&#10;#gjyjcxhset .gt_heading {
  background-color: #FFFFFF;
  text-align: center;
  border-bottom-color: #FFFFFF;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
}
&#10;#gjyjcxhset .gt_bottom_border {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#gjyjcxhset .gt_col_headings {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
}
&#10;#gjyjcxhset .gt_col_heading {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: normal;
  text-transform: inherit;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: bottom;
  padding-top: 5px;
  padding-bottom: 6px;
  padding-left: 5px;
  padding-right: 5px;
  overflow-x: hidden;
}
&#10;#gjyjcxhset .gt_column_spanner_outer {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: normal;
  text-transform: inherit;
  padding-top: 0;
  padding-bottom: 0;
  padding-left: 4px;
  padding-right: 4px;
}
&#10;#gjyjcxhset .gt_column_spanner_outer:first-child {
  padding-left: 0;
}
&#10;#gjyjcxhset .gt_column_spanner_outer:last-child {
  padding-right: 0;
}
&#10;#gjyjcxhset .gt_column_spanner {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  vertical-align: bottom;
  padding-top: 5px;
  padding-bottom: 5px;
  overflow-x: hidden;
  display: inline-block;
  width: 100%;
}
&#10;#gjyjcxhset .gt_spanner_row {
  border-bottom-style: hidden;
}
&#10;#gjyjcxhset .gt_group_heading {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: middle;
  text-align: left;
}
&#10;#gjyjcxhset .gt_empty_group_heading {
  padding: 0.5px;
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  vertical-align: middle;
}
&#10;#gjyjcxhset .gt_from_md > :first-child {
  margin-top: 0;
}
&#10;#gjyjcxhset .gt_from_md > :last-child {
  margin-bottom: 0;
}
&#10;#gjyjcxhset .gt_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  margin: 10px;
  border-top-style: solid;
  border-top-width: 1px;
  border-top-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: middle;
  overflow-x: hidden;
}
&#10;#gjyjcxhset .gt_stub {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-right-style: solid;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#gjyjcxhset .gt_stub_row_group {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-right-style: solid;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  padding-left: 5px;
  padding-right: 5px;
  vertical-align: top;
}
&#10;#gjyjcxhset .gt_row_group_first td {
  border-top-width: 2px;
}
&#10;#gjyjcxhset .gt_row_group_first th {
  border-top-width: 2px;
}
&#10;#gjyjcxhset .gt_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#gjyjcxhset .gt_first_summary_row {
  border-top-style: solid;
  border-top-color: #D3D3D3;
}
&#10;#gjyjcxhset .gt_first_summary_row.thick {
  border-top-width: 2px;
}
&#10;#gjyjcxhset .gt_last_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#gjyjcxhset .gt_grand_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#gjyjcxhset .gt_first_grand_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-style: double;
  border-top-width: 6px;
  border-top-color: #D3D3D3;
}
&#10;#gjyjcxhset .gt_last_grand_summary_row_top {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: double;
  border-bottom-width: 6px;
  border-bottom-color: #D3D3D3;
}
&#10;#gjyjcxhset .gt_striped {
  background-color: rgba(128, 128, 128, 0.05);
}
&#10;#gjyjcxhset .gt_table_body {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#gjyjcxhset .gt_footnotes {
  color: #333333;
  background-color: #FFFFFF;
  border-bottom-style: none;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
}
&#10;#gjyjcxhset .gt_footnote {
  margin: 0px;
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#gjyjcxhset .gt_sourcenotes {
  color: #333333;
  background-color: #FFFFFF;
  border-bottom-style: none;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
}
&#10;#gjyjcxhset .gt_sourcenote {
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#gjyjcxhset .gt_left {
  text-align: left;
}
&#10;#gjyjcxhset .gt_center {
  text-align: center;
}
&#10;#gjyjcxhset .gt_right {
  text-align: right;
  font-variant-numeric: tabular-nums;
}
&#10;#gjyjcxhset .gt_font_normal {
  font-weight: normal;
}
&#10;#gjyjcxhset .gt_font_bold {
  font-weight: bold;
}
&#10;#gjyjcxhset .gt_font_italic {
  font-style: italic;
}
&#10;#gjyjcxhset .gt_super {
  font-size: 65%;
}
&#10;#gjyjcxhset .gt_footnote_marks {
  font-size: 75%;
  vertical-align: 0.4em;
  position: initial;
}
&#10;#gjyjcxhset .gt_asterisk {
  font-size: 100%;
  vertical-align: 0;
}
&#10;#gjyjcxhset .gt_indent_1 {
  text-indent: 5px;
}
&#10;#gjyjcxhset .gt_indent_2 {
  text-indent: 10px;
}
&#10;#gjyjcxhset .gt_indent_3 {
  text-indent: 15px;
}
&#10;#gjyjcxhset .gt_indent_4 {
  text-indent: 20px;
}
&#10;#gjyjcxhset .gt_indent_5 {
  text-indent: 25px;
}
&#10;#gjyjcxhset .katex-display {
  display: inline-flex !important;
  margin-bottom: 0.75em !important;
}
&#10;#gjyjcxhset div.Reactable > div.rt-table > div.rt-thead > div.rt-tr.rt-tr-group-header > div.rt-th-group:after {
  height: 0px !important;
}
</style>
<table class="gt_table" data-quarto-disable-processing="false" data-quarto-bootstrap="false">
  <thead>
    <tr class="gt_heading">
      <td colspan="4" class="gt_heading gt_title gt_font_normal" style>Table 1. Study Population Characteristics</td>
    </tr>
    <tr class="gt_heading">
      <td colspan="4" class="gt_heading gt_subtitle gt_font_normal gt_bottom_border" style>Adults aged 18–39, BRFSS 2025</td>
    </tr>
    <tr class="gt_col_headings">
      <th class="gt_col_heading gt_columns_bottom_border gt_left" rowspan="1" colspan="1" scope="col" id="a::stub"></th>
      <th class="gt_col_heading gt_columns_bottom_border gt_right" rowspan="1" colspan="1" scope="col" id="Overall">Overall</th>
      <th class="gt_col_heading gt_columns_bottom_border gt_right" rowspan="1" colspan="1" scope="col" id="Non_current">Non-current users</th>
      <th class="gt_col_heading gt_columns_bottom_border gt_right" rowspan="1" colspan="1" scope="col" id="Current">Current users</th>
    </tr>
  </thead>
  <tbody class="gt_table_body">
    <tr class="gt_group_heading_row">
      <th colspan="4" class="gt_group_heading" scope="colgroup" id="Sample size">Sample size</th>
    </tr>
    <tr class="gt_row_group_first"><th id="stub_1_1" scope="row" class="gt_row gt_left gt_stub">N</th>
<td headers="Sample size stub_1_1 Overall" class="gt_row gt_right">61106</td>
<td headers="Sample size stub_1_1 Non_current" class="gt_row gt_right">52376</td>
<td headers="Sample size stub_1_1 Current" class="gt_row gt_right">8730</td></tr>
    <tr class="gt_group_heading_row">
      <th colspan="4" class="gt_group_heading" scope="colgroup" id="Age (years)">Age (years)</th>
    </tr>
    <tr class="gt_row_group_first"><th id="stub_1_2" scope="row" class="gt_row gt_left gt_stub">Mean (SD)</th>
<td headers="Age (years) stub_1_2 Overall" class="gt_row gt_right">28.8 (6.3)</td>
<td headers="Age (years) stub_1_2 Non_current" class="gt_row gt_right">29.0 (6.3)</td>
<td headers="Age (years) stub_1_2 Current" class="gt_row gt_right">27.8 (6.2)</td></tr>
    <tr class="gt_group_heading_row">
      <th colspan="4" class="gt_group_heading" scope="colgroup" id="Sex">Sex</th>
    </tr>
    <tr class="gt_row_group_first"><th id="stub_1_3" scope="row" class="gt_row gt_left gt_stub">Male</th>
<td headers="Sex stub_1_3 Overall" class="gt_row gt_right">32282 (51.2%)</td>
<td headers="Sex stub_1_3 Non_current" class="gt_row gt_right">27213 (50.5%)</td>
<td headers="Sex stub_1_3 Current" class="gt_row gt_right">5069 (55.6%)</td></tr>
    <tr><th id="stub_1_4" scope="row" class="gt_row gt_left gt_stub">Female</th>
<td headers="Sex stub_1_4 Overall" class="gt_row gt_right">28824 (48.8%)</td>
<td headers="Sex stub_1_4 Non_current" class="gt_row gt_right">25163 (49.5%)</td>
<td headers="Sex stub_1_4 Current" class="gt_row gt_right">3661 (44.4%)</td></tr>
    <tr class="gt_group_heading_row">
      <th colspan="4" class="gt_group_heading" scope="colgroup" id="Race/ethnicity">Race/ethnicity</th>
    </tr>
    <tr class="gt_row_group_first"><th id="stub_1_5" scope="row" class="gt_row gt_left gt_stub">Non-Hispanic White</th>
<td headers="Race/ethnicity stub_1_5 Overall" class="gt_row gt_right">37960 (54.3%)</td>
<td headers="Race/ethnicity stub_1_5 Non_current" class="gt_row gt_right">32117 (52.9%)</td>
<td headers="Race/ethnicity stub_1_5 Current" class="gt_row gt_right">5843 (62.7%)</td></tr>
    <tr><th id="stub_1_6" scope="row" class="gt_row gt_left gt_stub">Non-Hispanic Black</th>
<td headers="Race/ethnicity stub_1_6 Overall" class="gt_row gt_right">5085 (12.1%)</td>
<td headers="Race/ethnicity stub_1_6 Non_current" class="gt_row gt_right">4525 (12.6%)</td>
<td headers="Race/ethnicity stub_1_6 Current" class="gt_row gt_right">560 (9.2%)</td></tr>
    <tr><th id="stub_1_7" scope="row" class="gt_row gt_left gt_stub">Non-Hispanic other single race</th>
<td headers="Race/ethnicity stub_1_7 Overall" class="gt_row gt_right">4811 (8.9%)</td>
<td headers="Race/ethnicity stub_1_7 Non_current" class="gt_row gt_right">4184 (9.3%)</td>
<td headers="Race/ethnicity stub_1_7 Current" class="gt_row gt_right">627 (6.3%)</td></tr>
    <tr><th id="stub_1_8" scope="row" class="gt_row gt_left gt_stub">Non-Hispanic multiracial</th>
<td headers="Race/ethnicity stub_1_8 Overall" class="gt_row gt_right">2546 (4.1%)</td>
<td headers="Race/ethnicity stub_1_8 Non_current" class="gt_row gt_right">2032 (3.8%)</td>
<td headers="Race/ethnicity stub_1_8 Current" class="gt_row gt_right">514 (5.4%)</td></tr>
    <tr><th id="stub_1_9" scope="row" class="gt_row gt_left gt_stub">Hispanic</th>
<td headers="Race/ethnicity stub_1_9 Overall" class="gt_row gt_right">10704 (20.7%)</td>
<td headers="Race/ethnicity stub_1_9 Non_current" class="gt_row gt_right">9518 (21.4%)</td>
<td headers="Race/ethnicity stub_1_9 Current" class="gt_row gt_right">1186 (16.4%)</td></tr>
    <tr class="gt_group_heading_row">
      <th colspan="4" class="gt_group_heading" scope="colgroup" id="Household income">Household income</th>
    </tr>
    <tr class="gt_row_group_first"><th id="stub_1_10" scope="row" class="gt_row gt_left gt_stub">Under $15,000</th>
<td headers="Household income stub_1_10 Overall" class="gt_row gt_right">3381 (5.6%)</td>
<td headers="Household income stub_1_10 Non_current" class="gt_row gt_right">2879 (5.6%)</td>
<td headers="Household income stub_1_10 Current" class="gt_row gt_right">502 (5.6%)</td></tr>
    <tr><th id="stub_1_11" scope="row" class="gt_row gt_left gt_stub">$15,000-24,999</th>
<td headers="Household income stub_1_11 Overall" class="gt_row gt_right">4525 (7.8%)</td>
<td headers="Household income stub_1_11 Non_current" class="gt_row gt_right">3777 (7.7%)</td>
<td headers="Household income stub_1_11 Current" class="gt_row gt_right">748 (8.5%)</td></tr>
    <tr><th id="stub_1_12" scope="row" class="gt_row gt_left gt_stub">$25,000-34,999</th>
<td headers="Household income stub_1_12 Overall" class="gt_row gt_right">6410 (10.7%)</td>
<td headers="Household income stub_1_12 Non_current" class="gt_row gt_right">5240 (10.3%)</td>
<td headers="Household income stub_1_12 Current" class="gt_row gt_right">1170 (12.9%)</td></tr>
    <tr><th id="stub_1_13" scope="row" class="gt_row gt_left gt_stub">$35,000-49,999</th>
<td headers="Household income stub_1_13 Overall" class="gt_row gt_right">8175 (13.2%)</td>
<td headers="Household income stub_1_13 Non_current" class="gt_row gt_right">6640 (12.6%)</td>
<td headers="Household income stub_1_13 Current" class="gt_row gt_right">1535 (17.1%)</td></tr>
    <tr><th id="stub_1_14" scope="row" class="gt_row gt_left gt_stub">$50,000-99,999</th>
<td headers="Household income stub_1_14 Overall" class="gt_row gt_right">19034 (30.4%)</td>
<td headers="Household income stub_1_14 Non_current" class="gt_row gt_right">16183 (30.1%)</td>
<td headers="Household income stub_1_14 Current" class="gt_row gt_right">2851 (32.5%)</td></tr>
    <tr><th id="stub_1_15" scope="row" class="gt_row gt_left gt_stub">$100,000-199,999</th>
<td headers="Household income stub_1_15 Overall" class="gt_row gt_right">14770 (23.9%)</td>
<td headers="Household income stub_1_15 Non_current" class="gt_row gt_right">13202 (24.8%)</td>
<td headers="Household income stub_1_15 Current" class="gt_row gt_right">1568 (18.7%)</td></tr>
    <tr><th id="stub_1_16" scope="row" class="gt_row gt_left gt_stub">$200,000 or more</th>
<td headers="Household income stub_1_16 Overall" class="gt_row gt_right">4811 (8.4%)</td>
<td headers="Household income stub_1_16 Non_current" class="gt_row gt_right">4455 (9.0%)</td>
<td headers="Household income stub_1_16 Current" class="gt_row gt_right">356 (4.7%)</td></tr>
    <tr class="gt_group_heading_row">
      <th colspan="4" class="gt_group_heading" scope="colgroup" id="Frequent mental distress">Frequent mental distress</th>
    </tr>
    <tr class="gt_row_group_first"><th id="stub_1_17" scope="row" class="gt_row gt_left gt_stub">No</th>
<td headers="Frequent mental distress stub_1_17 Overall" class="gt_row gt_right">48701 (79.4%)</td>
<td headers="Frequent mental distress stub_1_17 Non_current" class="gt_row gt_right">42950 (81.6%)</td>
<td headers="Frequent mental distress stub_1_17 Current" class="gt_row gt_right">5751 (66.1%)</td></tr>
    <tr><th id="stub_1_18" scope="row" class="gt_row gt_left gt_stub">Yes</th>
<td headers="Frequent mental distress stub_1_18 Overall" class="gt_row gt_right">12405 (20.6%)</td>
<td headers="Frequent mental distress stub_1_18 Non_current" class="gt_row gt_right">9426 (18.4%)</td>
<td headers="Frequent mental distress stub_1_18 Current" class="gt_row gt_right">2979 (33.9%)</td></tr>
  </tbody>
  <tfoot>
    <tr class="gt_sourcenotes">
      <td class="gt_sourcenote" colspan="4">Categorical variables: unweighted n (weighted %). Continuous variables: weighted mean (SD).</td>
    </tr>
  </tfoot>
</table>
</div>

Next, estimate the overall weighted prevalence of vaping and frequent
mental distress.

``` r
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
```

    ##       N Vaping_n Vaping_prevalence FMD_n FMD_prevalence
    ## 1 61106     8730          14.56444 12405       20.62812

``` r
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
```

    ##                         2.5%  97.5%
    ## I(vaping == 1) 14.564  0.141  0.151

``` r
confint(vaping_prev) * 100
```

    ##                    2.5%    97.5%
    ## I(vaping == 1) 14.06334 15.08027

``` r
coef(fmd_prev) * 100
```

    ##                      2.5%  97.5%
    ## I(fmd == 1) 20.628  0.201  0.212

``` r
confint(fmd_prev) * 100
```

    ##                 2.5%    97.5%
    ## I(fmd == 1) 20.05165 21.21675

Next, I will calculate frequent mental distress prevalence by vaping
status.

``` r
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

    ## # A tibble: 2 × 4
    ##   vaping_group         N FMD_n FMD_prevalence
    ##   <fct>            <int> <int>          <dbl>
    ## 1 Non-current user 52376  9426           18.4
    ## 2 Current user      8730  2979           33.9

Now, I will calculate the prevalence difference.

``` r
prevalence_difference <-
  prevalence$FMD_prevalence[
    prevalence$vaping_group == "Current user"
  ] -
  prevalence$FMD_prevalence[
    prevalence$vaping_group == "Non-current user"
  ]

prevalence_difference
```

    ## [1] 15.58437

Now, calculate confidence intervals by vaping status.

``` r
prevalence_ci <- svyby(
  ~fmd,
  ~vaping_group,
  design,
  svymean,
  vartype = "ci"
)

prevalence_ci
```

    ##                      vaping_group       fmd      ci_l      ci_u
    ## Non-current user Non-current user 0.1835834 0.1775579 0.1896089
    ## Current user         Current user 0.3394271 0.3214618 0.3573924

``` r
#Now convert the estimates as percentages:
prevalence_ci <- prevalence_ci %>%
  mutate(
    FMD_prevalence = fmd * 100,
    Lower_CI = ci_l * 100,
    Upper_CI = ci_u * 100
  )

prevalence_ci
```

    ##                      vaping_group       fmd      ci_l      ci_u FMD_prevalence
    ## Non-current user Non-current user 0.1835834 0.1775579 0.1896089       18.35834
    ## Current user         Current user 0.3394271 0.3214618 0.3573924       33.94271
    ##                  Lower_CI Upper_CI
    ## Non-current user 17.75579 18.96089
    ## Current user     32.14618 35.73924

Now, I will create a figure for these results.

``` r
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

![](FINALADA_files/figure-gfm/unnamed-chunk-19-1.png)<!-- -->

Now, I will examine contingency tables.

``` r
table(
  table_data$vaping_group,
  table_data$fmd_group
)
```

    ##                   
    ##                       No   Yes
    ##   Non-current user 42950  9426
    ##   Current user      5751  2979

I will also examine the uneweighted row percentages.

``` r
prop.table(
  table(
    table_data$vaping_group,
    table_data$fmd_group
  ),
  margin = 1
) * 100
```

    ##                   
    ##                          No      Yes
    ##   Non-current user 82.00321 17.99679
    ##   Current user     65.87629 34.12371

## Crude Logistic Regression

The next step is to run the crude model before any adjustments.

``` r
#Crude Logisitc regression
model1 <- svyglm(
  fmd ~ vaping,
  design = design,
  family = quasibinomial()
)

summary(model1)
```

    ## 
    ## Call:
    ## svyglm(formula = fmd ~ vaping, design = design, family = quasibinomial())
    ## 
    ## Survey design:
    ## subset(design_full, state >= 1 & state <= 56 & age >= 18 & age <= 
    ##     39 & !is.na(vaping) & !is.na(fmd) & !is.na(sex) & !is.na(race) & 
    ##     !is.na(income))
    ## 
    ## Coefficients:
    ##             Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept) -1.49226    0.02051  -72.75   <2e-16 ***
    ## vaping       0.82641    0.04575   18.06   <2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## (Dispersion parameter for quasibinomial family taken to be 1.000016)
    ## 
    ## Number of Fisher Scoring iterations: 4

``` r
#Extract results
# Crude odds ratio
exp(coef(model1)["vaping"])
```

    ##   vaping 
    ## 2.285095

``` r
# 95% confidence interval
exp(confint(model1)["vaping", ])
```

    ##    2.5 %   97.5 % 
    ## 2.089116 2.499459

``` r
# P-value
summary(model1)$coefficients["vaping", 4]
```

    ## [1] 9.520855e-73

The crude survey-weighted logistic regression demonstrated a
statistically significant association between current e-cigarette use
and frequent mental distress. Among adults aged 18–39, current
e-cigarette users had 2.29 times the odds of experiencing frequent
mental distress compared with non-current users (OR = 2.29; 95% CI:
2.09–2.50; p \< 0.001). However, this model did not account for
potential confounding variables. Therefore, a multivariable logistic
regression model will be conducted to determine whether this association
persists after adjusting for age, sex, race/ethnicity, and household
income.

## Adjusted Logistic Regression

I will conduct a multivariable survey-weighted logistic regression to
examine the association between current e-cigarette use and frequent
mental distress after adjusting for age, sex, race/ethnicity, and
household income. These potential confounders were selected a priori
based on existing literature and their potential relationships with both
the exposure and outcome.

``` r
#Adjusted Logisitc regression
model2 <- svyglm(
  fmd ~ vaping + age + sex + race + income,
  design = design,
  family = quasibinomial()
)

summary(model2)
```

    ## 
    ## Call:
    ## svyglm(formula = fmd ~ vaping + age + sex + race + income, design = design, 
    ##     family = quasibinomial())
    ## 
    ## Survey design:
    ## subset(design_full, state >= 1 & state <= 56 & age >= 18 & age <= 
    ##     39 & !is.na(vaping) & !is.na(fmd) & !is.na(sex) & !is.na(race) & 
    ##     !is.na(income))
    ## 
    ## Coefficients:
    ##                                     Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)                        -1.116685   0.112785  -9.901  < 2e-16 ***
    ## vaping                              0.766782   0.047831  16.031  < 2e-16 ***
    ## age                                -0.002433   0.003224  -0.755 0.450465    
    ## sexFemale                           0.411146   0.037972  10.828  < 2e-16 ***
    ## raceNon-Hispanic Black             -0.156202   0.063478  -2.461 0.013869 *  
    ## raceNon-Hispanic other single race -0.400992   0.081138  -4.942 7.75e-07 ***
    ## raceNon-Hispanic multiracial        0.254052   0.088129   2.883 0.003944 ** 
    ## raceHispanic                       -0.396177   0.057853  -6.848 7.56e-12 ***
    ## income$15,000-24,999                0.016490   0.093470   0.176 0.859963    
    ## income$25,000-34,999               -0.069007   0.087306  -0.790 0.429298    
    ## income$35,000-49,999               -0.287477   0.083472  -3.444 0.000574 ***
    ## income$50,000-99,999               -0.413624   0.078326  -5.281 1.29e-07 ***
    ## income$100,000-199,999             -0.685297   0.087104  -7.868 3.68e-15 ***
    ## income$200,000 or more             -0.986182   0.103459  -9.532  < 2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## (Dispersion parameter for quasibinomial family taken to be 1.002585)
    ## 
    ## Number of Fisher Scoring iterations: 4

Now, I extract the adjusted ORs, CIs, and p-values.

``` r
#Adjusted odds ratio
exp(coef(model2)["vaping"])
```

    ##   vaping 
    ## 2.152827

``` r
#95% confidence interval
exp(confint(model2)["vaping", ])
```

    ##    2.5 %   97.5 % 
    ## 1.960175 2.364414

``` r
#P-value
summary(model2)$coefficients["vaping", 4]
```

    ## [1] 1.021508e-57

The multivariable survey-weighted logistic regression demonstrated a
statistically significant association between current e-cigarette use
and frequent mental distress after adjusting for age, sex,
race/ethnicity, and household income. Current e-cigarette users had 2.15
times the odds of experiencing frequent mental distress compared with
non-current users (aOR = 2.15; 95% CI: 1.96–2.36; p \< 0.001). Although
the association was slightly attenuated following adjustment, current
e-cigarette use remained significantly associated with frequent mental
distress.

Next, I will just verify model convergence and verify that both models
use the same sample.

``` r
#Model Convergence 
model1$converged
```

    ## [1] TRUE

``` r
model2$converged
```

    ## [1] TRUE

``` r
nobs(model1)
```

    ## [1] 61106

``` r
nobs(model2)
```

    ## [1] 61106

``` r
stopifnot(
  nobs(model1) == nobs(model2))
```

Since both the crude and adjusted models use the same sample, I will
compare the crude and adjusted ORs to examine whether adjustment for
potential confounders changes the estimated association.

``` r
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

    ##        Crude_OR Adjusted_OR Percent_change
    ## vaping 2.285095    2.152827      -5.788275

After adjusting for age, sex, race/ethnicity, and household income, the
odds ratio decreased from 2.29 to 2.15, representing a 5.79% reduction.
Although adjustment slightly attenuated the observed association,
current e-cigarette use remained significantly associated with frequent
mental distress. All four potential confounders were retained because
they were selected a priori based on existing literature and their
conceptual relationships with both the exposure and outcome. Changes
between crude and adjusted odds ratios were interpreted cautiously
because they may reflect both confounding and the noncollapsibility of
odds ratios.

## Binary Logistic Regression

First, I need to verify the binary outcome and model convergence.

``` r
#Model Convergence 
table(table_data$fmd, useNA = "always")
```

    ## 
    ##     0     1  <NA> 
    ## 48701 12405     0

``` r
model1$converged
```

    ## [1] TRUE

``` r
model2$converged
```

    ## [1] TRUE

``` r
nobs(model1)
```

    ## [1] 61106

``` r
nobs(model2)
```

    ## [1] 61106

Both regression models successfully converged. Additionally, the crude
and adjusted models were fitted using the same analytic sample of 61,106
respondents, allowing comparison of the estimates without differences in
sample composition.

Now, I will check for sparse data and separation

``` r
#Sparse Data and Separation
table(table_data$vaping, table_data$fmd)
```

    ##    
    ##         0     1
    ##   0 42950  9426
    ##   1  5751  2979

``` r
table(table_data$sex, table_data$fmd)
```

    ##         
    ##              0     1
    ##   Male   26762  5520
    ##   Female 21939  6885

``` r
table(table_data$race, table_data$fmd)
```

    ##                                 
    ##                                      0     1
    ##   Non-Hispanic White             29914  8046
    ##   Non-Hispanic Black              4036  1049
    ##   Non-Hispanic other single race  4072   739
    ##   Non-Hispanic multiracial        1865   681
    ##   Hispanic                        8814  1890

``` r
table(table_data$income, table_data$fmd)
```

    ##                   
    ##                        0     1
    ##   Under $15,000     2425   956
    ##   $15,000-24,999    3264  1261
    ##   $25,000-34,999    4675  1735
    ##   $35,000-49,999    6248  1927
    ##   $50,000-99,999   15253  3781
    ##   $100,000-199,999 12560  2210
    ##   $200,000 or more  4276   535

``` r
coef(model2)
```

    ##                        (Intercept)                             vaping 
    ##                       -1.116685394                        0.766781917 
    ##                                age                          sexFemale 
    ##                       -0.002433147                        0.411145787 
    ##             raceNon-Hispanic Black raceNon-Hispanic other single race 
    ##                       -0.156202234                       -0.400992224 
    ##       raceNon-Hispanic multiracial                       raceHispanic 
    ##                        0.254051785                       -0.396177183 
    ##               income$15,000-24,999               income$25,000-34,999 
    ##                        0.016490207                       -0.069006871 
    ##               income$35,000-49,999               income$50,000-99,999 
    ##                       -0.287476665                       -0.413623598 
    ##             income$100,000-199,999             income$200,000 or more 
    ##                       -0.685296740                       -0.986182056

``` r
sqrt(diag(vcov(model2)))
```

    ##                        (Intercept)                             vaping 
    ##                        0.112784863                        0.047830664 
    ##                                age                          sexFemale 
    ##                        0.003224228                        0.037971684 
    ##             raceNon-Hispanic Black raceNon-Hispanic other single race 
    ##                        0.063478292                        0.081137910 
    ##       raceNon-Hispanic multiracial                       raceHispanic 
    ##                        0.088128793                        0.057852678 
    ##               income$15,000-24,999               income$25,000-34,999 
    ##                        0.093470068                        0.087306385 
    ##               income$35,000-49,999               income$50,000-99,999 
    ##                        0.083472064                        0.078326061 
    ##             income$100,000-199,999             income$200,000 or more 
    ##                        0.087104169                        0.103458777

The final analytic sample consisted of 61,106 respondents, of whom
12,405 reported frequent mental distress. All examined exposure–outcome
and covariate–outcome combinations contained substantial numbers of
observations, with no zero cell counts. The adjusted model successfully
converged, and the regression coefficients and available standard errors
did not indicate obvious estimation instability. Therefore, no
categories were combined or excluded due to sparse data.

Now, assessing multicollinearity.

``` r
#Multicollinearity
library(car)
```

    ## Loading required package: carData

    ## 
    ## Attaching package: 'car'

    ## The following object is masked from 'package:dplyr':
    ## 
    ##     recode

    ## The following object is masked from 'package:purrr':
    ## 
    ##     some

``` r
vif_results <- vif(model2)

vif_results
```

    ##            GVIF Df GVIF^(1/(2*Df))
    ## vaping 1.073029  1        1.035871
    ## age    1.132078  1        1.063991
    ## sex    1.102691  1        1.050091
    ## race   1.194412  4        1.022455
    ## income 1.321107  6        1.023477

Multicollinearity was assessed using generalized variance inflation
factors (GVIFs). Adjusted GVIF values ranged from 1.022 to 1.064, with
all values substantially below the suggested investigation threshold of
2.24. These findings indicated no evidence of substantial
multicollinearity among the predictors. Therefore, all four prespecified
potential confounders were retained in the adjusted model.

Assessing linearity on the logit scale.

``` r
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

    ## Wald test for splines::ns(age, df = 3) - age
    ##  in svyglm(formula = fmd ~ vaping + splines::ns(age, df = 3) + sex + 
    ##     race + income, design = design, family = quasibinomial())
    ## F =  1.316255  on  2  and  59802  df: p= 0.26815

The linearity assumption was assessed by comparing the adjusted logistic
regression model containing a linear age term with a model incorporating
a natural spline for age. A design-adjusted Wald test indicated
insufficient evidence of nonlinearity (F(2, 59,802) = 1.32, p = 0.268).
Therefore, age was retained as a continuous linear predictor in the
final adjusted model to maintain parsimony and interpretability.

``` r
primary_model <- model2

summary(primary_model)
```

    ## 
    ## Call:
    ## svyglm(formula = fmd ~ vaping + age + sex + race + income, design = design, 
    ##     family = quasibinomial())
    ## 
    ## Survey design:
    ## subset(design_full, state >= 1 & state <= 56 & age >= 18 & age <= 
    ##     39 & !is.na(vaping) & !is.na(fmd) & !is.na(sex) & !is.na(race) & 
    ##     !is.na(income))
    ## 
    ## Coefficients:
    ##                                     Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)                        -1.116685   0.112785  -9.901  < 2e-16 ***
    ## vaping                              0.766782   0.047831  16.031  < 2e-16 ***
    ## age                                -0.002433   0.003224  -0.755 0.450465    
    ## sexFemale                           0.411146   0.037972  10.828  < 2e-16 ***
    ## raceNon-Hispanic Black             -0.156202   0.063478  -2.461 0.013869 *  
    ## raceNon-Hispanic other single race -0.400992   0.081138  -4.942 7.75e-07 ***
    ## raceNon-Hispanic multiracial        0.254052   0.088129   2.883 0.003944 ** 
    ## raceHispanic                       -0.396177   0.057853  -6.848 7.56e-12 ***
    ## income$15,000-24,999                0.016490   0.093470   0.176 0.859963    
    ## income$25,000-34,999               -0.069007   0.087306  -0.790 0.429298    
    ## income$35,000-49,999               -0.287477   0.083472  -3.444 0.000574 ***
    ## income$50,000-99,999               -0.413624   0.078326  -5.281 1.29e-07 ***
    ## income$100,000-199,999             -0.685297   0.087104  -7.868 3.68e-15 ***
    ## income$200,000 or more             -0.986182   0.103459  -9.532  < 2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## (Dispersion parameter for quasibinomial family taken to be 1.002585)
    ## 
    ## Number of Fisher Scoring iterations: 4

Based on the diagnostic assessments, the original multivariable
survey-weighted logistic regression model was retained as the primary
model. Age was modeled continuously, and sex, race/ethnicity, and
household income were modeled categorically. There was no evidence of
substantial multicollinearity, sparse data in the examined categories,
or a nonlinear age specification being necessary.

Checking influential observations.

``` r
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
```

    ##      Min.   1st Qu.    Median      Mean   3rd Qu.      Max. 
    ## 0.000e+00 2.800e-07 1.524e-06 5.734e-05 9.294e-06 6.255e-02

``` r
max(cook)
```

    ## [1] 0.06255073

``` r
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

![](FINALADA_files/figure-gfm/unnamed-chunk-32-1.png)<!-- -->

Now, checking potentially influential observations.

``` r
#Potentially influential observations 
cook_threshold <- 4 / nrow(diagnostic_data)

sum(cook > cook_threshold)
```

    ## [1] 5006

``` r
mean(cook > cook_threshold) * 100
```

    ## [1] 8.192322

``` r
sum(cook > 1)
```

    ## [1] 0

Checking the top ten Cook’s Distances.

``` r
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

    ##        age    sex                           race           income vaping fmd
    ## 287634  23 Female                       Hispanic $100,000-199,999      1   1
    ## 260501  18 Female Non-Hispanic other single race $100,000-199,999      0   1
    ## 56729   21 Female       Non-Hispanic multiracial   $50,000-99,999      0   1
    ## 285801  32   Male       Non-Hispanic multiracial $100,000-199,999      0   1
    ## 283290  37   Male Non-Hispanic other single race $100,000-199,999      0   1
    ## 261929  18 Female             Non-Hispanic Black $100,000-199,999      0   1
    ## 261645  18 Female             Non-Hispanic White $100,000-199,999      0   1
    ## 283258  22   Male                       Hispanic   $15,000-24,999      0   1
    ## 285334  24 Female                       Hispanic    Under $15,000      0   1
    ## 286130  26 Female             Non-Hispanic Black   $25,000-34,999      0   1
    ##        survey_weight Cooks_distance
    ## 287634      29259.36     0.06255073
    ## 260501      22146.49     0.05988861
    ## 56729       21947.52     0.04416216
    ## 285801      16681.34     0.03603568
    ## 283290      17106.45     0.03551135
    ## 261929      19794.93     0.03484323
    ## 261645      25618.26     0.03216449
    ## 283258      19811.64     0.03079721
    ## 285334      19003.95     0.02907161
    ## 286130      21556.45     0.02717172

Potentially influential observations were assessed using Cook’s distance
from the weighted logistic regression model. The maximum Cook’s distance
was 0.0626, with no observations exceeding the conventional threshold
of 1. Using the 4/n screening threshold, 5,006 observations (8.19%) were
identified as potentially influential. Given the large sample size and
resulting low screening threshold, exceeding this threshold alone was
not considered sufficient justification for exclusion. No observations
were excluded solely on the basis of Cook’s distance. This assessment
was exploratory because conventional Cook’s distance does not fully
account for the complex BRFSS sampling design.

## Effect Measure Modification

``` r
#Next, I will assess whether sex modifies the association between current e-cigarette use and frequent mental distress by incorporating an interaction term between vaping and sex in the adjusted logistic regression model. A design-adjusted Wald test will be conducted to determine whether the association differs significantly by sex.


with(
  table_data,
  table(sex, vaping, fmd)
)
```

    ## , , fmd = 0
    ## 
    ##         vaping
    ## sex          0     1
    ##   Male   23114  3648
    ##   Female 19836  2103
    ## 
    ## , , fmd = 1
    ## 
    ##         vaping
    ## sex          0     1
    ##   Male    4099  1421
    ##   Female  5327  1558

``` r
#Fitting the interaction model 
model3 <- svyglm(
  fmd ~ vaping * sex + age + race + income,
  design = design,
  family = quasibinomial()
)

summary(model3)
```

    ## 
    ## Call:
    ## svyglm(formula = fmd ~ vaping * sex + age + race + income, design = design, 
    ##     family = quasibinomial())
    ## 
    ## Survey design:
    ## subset(design_full, state >= 1 & state <= 56 & age >= 18 & age <= 
    ##     39 & !is.na(vaping) & !is.na(fmd) & !is.na(sex) & !is.na(race) & 
    ##     !is.na(income))
    ## 
    ## Coefficients:
    ##                                     Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)                        -1.107319   0.112746  -9.821  < 2e-16 ***
    ## vaping                              0.714187   0.061876  11.542  < 2e-16 ***
    ## sexFemale                           0.389743   0.042003   9.279  < 2e-16 ***
    ## age                                -0.002377   0.003227  -0.737 0.461388    
    ## raceNon-Hispanic Black             -0.153942   0.063502  -2.424 0.015344 *  
    ## raceNon-Hispanic other single race -0.399372   0.081178  -4.920 8.69e-07 ***
    ## raceNon-Hispanic multiracial        0.254827   0.088210   2.889 0.003868 ** 
    ## raceHispanic                       -0.395075   0.057941  -6.819 9.29e-12 ***
    ## income$15,000-24,999                0.016457   0.093468   0.176 0.860238    
    ## income$25,000-34,999               -0.069681   0.087339  -0.798 0.424978    
    ## income$35,000-49,999               -0.287616   0.083495  -3.445 0.000572 ***
    ## income$50,000-99,999               -0.412913   0.078378  -5.268 1.38e-07 ***
    ## income$100,000-199,999             -0.684205   0.087137  -7.852 4.16e-15 ***
    ## income$200,000 or more             -0.984587   0.103494  -9.513  < 2e-16 ***
    ## vaping:sexFemale                    0.105438   0.094114   1.120 0.262582    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## (Dispersion parameter for quasibinomial family taken to be 1.001901)
    ## 
    ## Number of Fisher Scoring iterations: 4

``` r
model3$converged
```

    ## [1] TRUE

``` r
#Testing the interaction
interaction_test <- regTermTest(
  model3,
  ~vaping:sex,
  method = "Wald"
)

interaction_test
```

    ## Wald test for vaping:sex
    ##  in svyglm(formula = fmd ~ vaping * sex + age + race + income, design = design, 
    ##     family = quasibinomial())
    ## F =  1.255119  on  1  and  59803  df: p= 0.26258

``` r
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

Effect modification by sex was assessed by incorporating an interaction
term between current e-cigarette use and sex into the adjusted
survey-weighted logistic regression model. The design-adjusted Wald test
indicated that the interaction was not statistically significant (F(1,
59,803) = 1.26, p = 0.263). Therefore, there was insufficient evidence
that the association between current e-cigarette use and frequent mental
distress differed by sex on the odds ratio scale. The adjusted model
without the interaction term was retained as the primary model.

Even though the interaction was not statistically signifcant, I will
still calculate the sex-specific estimates to address my secondary
research objective.

``` r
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
```

    ##              OR Lower_CI Upper_CI
    ## Male   2.042525 1.809245 2.305883
    ## Female 2.269648 1.970804 2.613806

``` r
#Next, calculate the ratio of ORs
interaction_ratio <- contrast_or(
  model3,
  "vaping:sexFemale"
)

interaction_ratio
```

    ##        OR  Lower_CI  Upper_CI 
    ## 1.1111972 0.9240159 1.3362966

Sex-specific adjusted odds ratios were calculated using linear contrasts
from the interaction model. After adjusting for age, race/ethnicity, and
household income, male current e-cigarette users had 2.04 times the odds
of frequent mental distress compared with male non-current users (aOR =
2.04; 95% CI: 1.81–2.31). Similarly, female current e-cigarette users
had 2.27 times the odds of frequent mental distress compared with female
non-current users (aOR = 2.27; 95% CI: 1.97–2.61). Although the
estimated association was stronger among females, the ratio of odds
ratios was not statistically significant (ratio of ORs = 1.11; 95% CI:
0.92–1.34; p = 0.263). These findings indicated insufficient evidence of
effect modification by sex on the odds ratio scale. Therefore, the
adjusted model without the interaction term was retained as the primary
model.

## Sensitivity

A sensitivity analysis will be conducted to evaluate the potential
impact of excluding respondents with missing household income
information. Logistic regression models excluding household income as a
covariate will be compared between the larger eligible sample and the
complete-case analytic sample.

``` r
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
```

    ## [1] 72731

``` r
#Fit the model using this sample 
model_sensitivity <- svyglm(
  fmd ~ vaping + age + sex + race,
  design = design_sensitivity,
  family = quasibinomial()
)

summary(model_sensitivity)
```

    ## 
    ## Call:
    ## svyglm(formula = fmd ~ vaping + age + sex + race, design = design_sensitivity, 
    ##     family = quasibinomial())
    ## 
    ## Survey design:
    ## subset(design_full, state >= 1 & state <= 56 & age >= 18 & age <= 
    ##     39 & !is.na(vaping) & !is.na(fmd) & !is.na(sex) & !is.na(race))
    ## 
    ## Coefficients:
    ##                                     Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)                        -1.466875   0.082314 -17.820  < 2e-16 ***
    ## vaping                              0.856206   0.043102  19.865  < 2e-16 ***
    ## age                                -0.006442   0.002729  -2.360  0.01826 *  
    ## sexFemale                           0.457327   0.033988  13.455  < 2e-16 ***
    ## raceNon-Hispanic Black             -0.034443   0.056830  -0.606  0.54447    
    ## raceNon-Hispanic other single race -0.444760   0.073605  -6.043 1.52e-09 ***
    ## raceNon-Hispanic multiracial        0.245517   0.079241   3.098  0.00195 ** 
    ## raceHispanic                       -0.298433   0.049175  -6.069 1.30e-09 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## (Dispersion parameter for quasibinomial family taken to be 1.001729)
    ## 
    ## Number of Fisher Scoring iterations: 4

``` r
#Now using complete-case sample
model_complete_no_income <- svyglm(
  fmd ~ vaping + age + sex + race,
  design = design,
  family = quasibinomial()
)

summary(model_complete_no_income)
```

    ## 
    ## Call:
    ## svyglm(formula = fmd ~ vaping + age + sex + race, design = design, 
    ##     family = quasibinomial())
    ## 
    ## Survey design:
    ## subset(design_full, state >= 1 & state <= 56 & age >= 18 & age <= 
    ##     39 & !is.na(vaping) & !is.na(fmd) & !is.na(sex) & !is.na(race) & 
    ##     !is.na(income))
    ## 
    ## Coefficients:
    ##                                     Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)                        -1.456221   0.093395 -15.592  < 2e-16 ***
    ## vaping                              0.825869   0.046620  17.715  < 2e-16 ***
    ## age                                -0.007611   0.003078  -2.473 0.013417 *  
    ## sexFemale                           0.471182   0.036981  12.741  < 2e-16 ***
    ## raceNon-Hispanic Black             -0.020500   0.061533  -0.333 0.739020    
    ## raceNon-Hispanic other single race -0.376654   0.079758  -4.722 2.34e-06 ***
    ## raceNon-Hispanic multiracial        0.303523   0.087183   3.481 0.000499 ***
    ## raceHispanic                       -0.222530   0.054613  -4.075 4.61e-05 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## (Dispersion parameter for quasibinomial family taken to be 1.002155)
    ## 
    ## Number of Fisher Scoring iterations: 4

``` r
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

    ##                                 Model     N       OR Lower_CI Upper_CI
    ## 1        Larger sample without income 72731 2.354212 2.163500 2.561736
    ## 2 Complete-case sample without income 61106 2.283864 2.084424 2.502386
    ## 3    Complete-case sample with income 61106 2.152827 1.960175 2.364414

A sensitivity analysis was conducted to assess the potential impact of
excluding respondents with missing household income information. The
larger eligible sample included 72,731 respondents, of whom 11,625
(15.98%) were excluded from the primary analysis due to missing income
information. When comparing models adjusted for age, sex, and
race/ethnicity, restricting the analysis to respondents with complete
income information reduced the odds ratio from 2.35 to 2.28,
representing a 2.99% reduction. Further adjustment for household income
in the complete-case sample reduced the odds ratio to 2.15. Across all
three models, current e-cigarette use remained significantly associated
with frequent mental distress. These findings suggest that the observed
association was relatively robust to the exclusion of respondents with
missing income information, although the possibility of selection bias
cannot be ruled out.

``` r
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

<div id="kibwhzdycl" style="padding-left:0px;padding-right:0px;padding-top:10px;padding-bottom:10px;overflow-x:auto;overflow-y:auto;width:auto;height:auto;">
<style>#kibwhzdycl table {
  font-family: system-ui, 'Segoe UI', Roboto, Helvetica, Arial, sans-serif, 'Apple Color Emoji', 'Segoe UI Emoji', 'Segoe UI Symbol', 'Noto Color Emoji';
  -webkit-font-smoothing: antialiased;
  -moz-osx-font-smoothing: grayscale;
}
&#10;#kibwhzdycl thead, #kibwhzdycl tbody, #kibwhzdycl tfoot, #kibwhzdycl tr, #kibwhzdycl td, #kibwhzdycl th {
  border-style: none;
}
&#10;#kibwhzdycl p {
  margin: 0;
  padding: 0;
}
&#10;#kibwhzdycl .gt_table {
  display: table;
  border-collapse: collapse;
  line-height: normal;
  margin-left: auto;
  margin-right: auto;
  color: #333333;
  font-size: 16px;
  font-weight: normal;
  font-style: normal;
  background-color: #FFFFFF;
  width: auto;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #A8A8A8;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #A8A8A8;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
}
&#10;#kibwhzdycl .gt_caption {
  padding-top: 4px;
  padding-bottom: 4px;
}
&#10;#kibwhzdycl .gt_title {
  color: #333333;
  font-size: 125%;
  font-weight: initial;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-color: #FFFFFF;
  border-bottom-width: 0;
}
&#10;#kibwhzdycl .gt_subtitle {
  color: #333333;
  font-size: 85%;
  font-weight: initial;
  padding-top: 3px;
  padding-bottom: 5px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-color: #FFFFFF;
  border-top-width: 0;
}
&#10;#kibwhzdycl .gt_heading {
  background-color: #FFFFFF;
  text-align: center;
  border-bottom-color: #FFFFFF;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
}
&#10;#kibwhzdycl .gt_bottom_border {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#kibwhzdycl .gt_col_headings {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
}
&#10;#kibwhzdycl .gt_col_heading {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: normal;
  text-transform: inherit;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: bottom;
  padding-top: 5px;
  padding-bottom: 6px;
  padding-left: 5px;
  padding-right: 5px;
  overflow-x: hidden;
}
&#10;#kibwhzdycl .gt_column_spanner_outer {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: normal;
  text-transform: inherit;
  padding-top: 0;
  padding-bottom: 0;
  padding-left: 4px;
  padding-right: 4px;
}
&#10;#kibwhzdycl .gt_column_spanner_outer:first-child {
  padding-left: 0;
}
&#10;#kibwhzdycl .gt_column_spanner_outer:last-child {
  padding-right: 0;
}
&#10;#kibwhzdycl .gt_column_spanner {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  vertical-align: bottom;
  padding-top: 5px;
  padding-bottom: 5px;
  overflow-x: hidden;
  display: inline-block;
  width: 100%;
}
&#10;#kibwhzdycl .gt_spanner_row {
  border-bottom-style: hidden;
}
&#10;#kibwhzdycl .gt_group_heading {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: middle;
  text-align: left;
}
&#10;#kibwhzdycl .gt_empty_group_heading {
  padding: 0.5px;
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  vertical-align: middle;
}
&#10;#kibwhzdycl .gt_from_md > :first-child {
  margin-top: 0;
}
&#10;#kibwhzdycl .gt_from_md > :last-child {
  margin-bottom: 0;
}
&#10;#kibwhzdycl .gt_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  margin: 10px;
  border-top-style: solid;
  border-top-width: 1px;
  border-top-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: middle;
  overflow-x: hidden;
}
&#10;#kibwhzdycl .gt_stub {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-right-style: solid;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#kibwhzdycl .gt_stub_row_group {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-right-style: solid;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  padding-left: 5px;
  padding-right: 5px;
  vertical-align: top;
}
&#10;#kibwhzdycl .gt_row_group_first td {
  border-top-width: 2px;
}
&#10;#kibwhzdycl .gt_row_group_first th {
  border-top-width: 2px;
}
&#10;#kibwhzdycl .gt_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#kibwhzdycl .gt_first_summary_row {
  border-top-style: solid;
  border-top-color: #D3D3D3;
}
&#10;#kibwhzdycl .gt_first_summary_row.thick {
  border-top-width: 2px;
}
&#10;#kibwhzdycl .gt_last_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#kibwhzdycl .gt_grand_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#kibwhzdycl .gt_first_grand_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-style: double;
  border-top-width: 6px;
  border-top-color: #D3D3D3;
}
&#10;#kibwhzdycl .gt_last_grand_summary_row_top {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: double;
  border-bottom-width: 6px;
  border-bottom-color: #D3D3D3;
}
&#10;#kibwhzdycl .gt_striped {
  background-color: rgba(128, 128, 128, 0.05);
}
&#10;#kibwhzdycl .gt_table_body {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#kibwhzdycl .gt_footnotes {
  color: #333333;
  background-color: #FFFFFF;
  border-bottom-style: none;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
}
&#10;#kibwhzdycl .gt_footnote {
  margin: 0px;
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#kibwhzdycl .gt_sourcenotes {
  color: #333333;
  background-color: #FFFFFF;
  border-bottom-style: none;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
}
&#10;#kibwhzdycl .gt_sourcenote {
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#kibwhzdycl .gt_left {
  text-align: left;
}
&#10;#kibwhzdycl .gt_center {
  text-align: center;
}
&#10;#kibwhzdycl .gt_right {
  text-align: right;
  font-variant-numeric: tabular-nums;
}
&#10;#kibwhzdycl .gt_font_normal {
  font-weight: normal;
}
&#10;#kibwhzdycl .gt_font_bold {
  font-weight: bold;
}
&#10;#kibwhzdycl .gt_font_italic {
  font-style: italic;
}
&#10;#kibwhzdycl .gt_super {
  font-size: 65%;
}
&#10;#kibwhzdycl .gt_footnote_marks {
  font-size: 75%;
  vertical-align: 0.4em;
  position: initial;
}
&#10;#kibwhzdycl .gt_asterisk {
  font-size: 100%;
  vertical-align: 0;
}
&#10;#kibwhzdycl .gt_indent_1 {
  text-indent: 5px;
}
&#10;#kibwhzdycl .gt_indent_2 {
  text-indent: 10px;
}
&#10;#kibwhzdycl .gt_indent_3 {
  text-indent: 15px;
}
&#10;#kibwhzdycl .gt_indent_4 {
  text-indent: 20px;
}
&#10;#kibwhzdycl .gt_indent_5 {
  text-indent: 25px;
}
&#10;#kibwhzdycl .katex-display {
  display: inline-flex !important;
  margin-bottom: 0.75em !important;
}
&#10;#kibwhzdycl div.Reactable > div.rt-table > div.rt-thead > div.rt-tr.rt-tr-group-header > div.rt-th-group:after {
  height: 0px !important;
}
</style>
<table class="gt_table" data-quarto-disable-processing="false" data-quarto-bootstrap="false">
  <thead>
    <tr class="gt_heading">
      <td colspan="4" class="gt_heading gt_title gt_font_normal gt_bottom_border" style>Table 4. Sensitivity Analysis for Missing Household Income</td>
    </tr>
    &#10;    <tr class="gt_col_headings">
      <th class="gt_col_heading gt_columns_bottom_border gt_left" rowspan="1" colspan="1" scope="col" id="Model">Regression model</th>
      <th class="gt_col_heading gt_columns_bottom_border gt_right" rowspan="1" colspan="1" scope="col" id="N">Sample size</th>
      <th class="gt_col_heading gt_columns_bottom_border gt_right" rowspan="1" colspan="1" scope="col" id="OR">Adjusted OR</th>
      <th class="gt_col_heading gt_columns_bottom_border gt_left" rowspan="1" colspan="1" scope="col" id="CI">95% CI</th>
    </tr>
  </thead>
  <tbody class="gt_table_body">
    <tr><td headers="Model" class="gt_row gt_left">Larger sample without income</td>
<td headers="N" class="gt_row gt_right">72,731</td>
<td headers="OR" class="gt_row gt_right">2.35</td>
<td headers="CI" class="gt_row gt_left">2.16–2.56</td></tr>
    <tr><td headers="Model" class="gt_row gt_left">Complete-case sample without income</td>
<td headers="N" class="gt_row gt_right">61,106</td>
<td headers="OR" class="gt_row gt_right">2.28</td>
<td headers="CI" class="gt_row gt_left">2.08–2.50</td></tr>
    <tr><td headers="Model" class="gt_row gt_left">Complete-case sample with income</td>
<td headers="N" class="gt_row gt_right">61,106</td>
<td headers="OR" class="gt_row gt_right">2.15</td>
<td headers="CI" class="gt_row gt_left">1.96–2.36</td></tr>
  </tbody>
  <tfoot>
    <tr class="gt_sourcenotes">
      <td class="gt_sourcenote" colspan="4">All models adjusted for age, sex, and race/ethnicity. The primary model additionally adjusted for household income. All models account for the BRFSS survey design.</td>
    </tr>
  </tfoot>
</table>
</div>

## Generating Remaining Tables and Figures

Generating table for Primary Regression

``` r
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
```

    ##                    Model     N       OR Lower_CI Upper_CI      P_value
    ## 2.5 %...1    Crude model 61106 2.285095 2.089116 2.499459 9.520855e-73
    ## 2.5 %...2 Adjusted model 61106 2.152827 1.960175 2.364414 1.021508e-57

``` r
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

<div id="fhcygvsfba" style="padding-left:0px;padding-right:0px;padding-top:10px;padding-bottom:10px;overflow-x:auto;overflow-y:auto;width:auto;height:auto;">
<style>#fhcygvsfba table {
  font-family: system-ui, 'Segoe UI', Roboto, Helvetica, Arial, sans-serif, 'Apple Color Emoji', 'Segoe UI Emoji', 'Segoe UI Symbol', 'Noto Color Emoji';
  -webkit-font-smoothing: antialiased;
  -moz-osx-font-smoothing: grayscale;
}
&#10;#fhcygvsfba thead, #fhcygvsfba tbody, #fhcygvsfba tfoot, #fhcygvsfba tr, #fhcygvsfba td, #fhcygvsfba th {
  border-style: none;
}
&#10;#fhcygvsfba p {
  margin: 0;
  padding: 0;
}
&#10;#fhcygvsfba .gt_table {
  display: table;
  border-collapse: collapse;
  line-height: normal;
  margin-left: auto;
  margin-right: auto;
  color: #333333;
  font-size: 16px;
  font-weight: normal;
  font-style: normal;
  background-color: #FFFFFF;
  width: auto;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #A8A8A8;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #A8A8A8;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
}
&#10;#fhcygvsfba .gt_caption {
  padding-top: 4px;
  padding-bottom: 4px;
}
&#10;#fhcygvsfba .gt_title {
  color: #333333;
  font-size: 125%;
  font-weight: initial;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-color: #FFFFFF;
  border-bottom-width: 0;
}
&#10;#fhcygvsfba .gt_subtitle {
  color: #333333;
  font-size: 85%;
  font-weight: initial;
  padding-top: 3px;
  padding-bottom: 5px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-color: #FFFFFF;
  border-top-width: 0;
}
&#10;#fhcygvsfba .gt_heading {
  background-color: #FFFFFF;
  text-align: center;
  border-bottom-color: #FFFFFF;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
}
&#10;#fhcygvsfba .gt_bottom_border {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#fhcygvsfba .gt_col_headings {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
}
&#10;#fhcygvsfba .gt_col_heading {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: normal;
  text-transform: inherit;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: bottom;
  padding-top: 5px;
  padding-bottom: 6px;
  padding-left: 5px;
  padding-right: 5px;
  overflow-x: hidden;
}
&#10;#fhcygvsfba .gt_column_spanner_outer {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: normal;
  text-transform: inherit;
  padding-top: 0;
  padding-bottom: 0;
  padding-left: 4px;
  padding-right: 4px;
}
&#10;#fhcygvsfba .gt_column_spanner_outer:first-child {
  padding-left: 0;
}
&#10;#fhcygvsfba .gt_column_spanner_outer:last-child {
  padding-right: 0;
}
&#10;#fhcygvsfba .gt_column_spanner {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  vertical-align: bottom;
  padding-top: 5px;
  padding-bottom: 5px;
  overflow-x: hidden;
  display: inline-block;
  width: 100%;
}
&#10;#fhcygvsfba .gt_spanner_row {
  border-bottom-style: hidden;
}
&#10;#fhcygvsfba .gt_group_heading {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: middle;
  text-align: left;
}
&#10;#fhcygvsfba .gt_empty_group_heading {
  padding: 0.5px;
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  vertical-align: middle;
}
&#10;#fhcygvsfba .gt_from_md > :first-child {
  margin-top: 0;
}
&#10;#fhcygvsfba .gt_from_md > :last-child {
  margin-bottom: 0;
}
&#10;#fhcygvsfba .gt_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  margin: 10px;
  border-top-style: solid;
  border-top-width: 1px;
  border-top-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: middle;
  overflow-x: hidden;
}
&#10;#fhcygvsfba .gt_stub {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-right-style: solid;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#fhcygvsfba .gt_stub_row_group {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-right-style: solid;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  padding-left: 5px;
  padding-right: 5px;
  vertical-align: top;
}
&#10;#fhcygvsfba .gt_row_group_first td {
  border-top-width: 2px;
}
&#10;#fhcygvsfba .gt_row_group_first th {
  border-top-width: 2px;
}
&#10;#fhcygvsfba .gt_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#fhcygvsfba .gt_first_summary_row {
  border-top-style: solid;
  border-top-color: #D3D3D3;
}
&#10;#fhcygvsfba .gt_first_summary_row.thick {
  border-top-width: 2px;
}
&#10;#fhcygvsfba .gt_last_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#fhcygvsfba .gt_grand_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#fhcygvsfba .gt_first_grand_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-style: double;
  border-top-width: 6px;
  border-top-color: #D3D3D3;
}
&#10;#fhcygvsfba .gt_last_grand_summary_row_top {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: double;
  border-bottom-width: 6px;
  border-bottom-color: #D3D3D3;
}
&#10;#fhcygvsfba .gt_striped {
  background-color: rgba(128, 128, 128, 0.05);
}
&#10;#fhcygvsfba .gt_table_body {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#fhcygvsfba .gt_footnotes {
  color: #333333;
  background-color: #FFFFFF;
  border-bottom-style: none;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
}
&#10;#fhcygvsfba .gt_footnote {
  margin: 0px;
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#fhcygvsfba .gt_sourcenotes {
  color: #333333;
  background-color: #FFFFFF;
  border-bottom-style: none;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
}
&#10;#fhcygvsfba .gt_sourcenote {
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#fhcygvsfba .gt_left {
  text-align: left;
}
&#10;#fhcygvsfba .gt_center {
  text-align: center;
}
&#10;#fhcygvsfba .gt_right {
  text-align: right;
  font-variant-numeric: tabular-nums;
}
&#10;#fhcygvsfba .gt_font_normal {
  font-weight: normal;
}
&#10;#fhcygvsfba .gt_font_bold {
  font-weight: bold;
}
&#10;#fhcygvsfba .gt_font_italic {
  font-style: italic;
}
&#10;#fhcygvsfba .gt_super {
  font-size: 65%;
}
&#10;#fhcygvsfba .gt_footnote_marks {
  font-size: 75%;
  vertical-align: 0.4em;
  position: initial;
}
&#10;#fhcygvsfba .gt_asterisk {
  font-size: 100%;
  vertical-align: 0;
}
&#10;#fhcygvsfba .gt_indent_1 {
  text-indent: 5px;
}
&#10;#fhcygvsfba .gt_indent_2 {
  text-indent: 10px;
}
&#10;#fhcygvsfba .gt_indent_3 {
  text-indent: 15px;
}
&#10;#fhcygvsfba .gt_indent_4 {
  text-indent: 20px;
}
&#10;#fhcygvsfba .gt_indent_5 {
  text-indent: 25px;
}
&#10;#fhcygvsfba .katex-display {
  display: inline-flex !important;
  margin-bottom: 0.75em !important;
}
&#10;#fhcygvsfba div.Reactable > div.rt-table > div.rt-thead > div.rt-tr.rt-tr-group-header > div.rt-th-group:after {
  height: 0px !important;
}
</style>
<table class="gt_table" data-quarto-disable-processing="false" data-quarto-bootstrap="false">
  <thead>
    <tr class="gt_heading">
      <td colspan="5" class="gt_heading gt_title gt_font_normal gt_bottom_border" style>Table 2. Association Between Current E-Cigarette Use and Frequent Mental Distress</td>
    </tr>
    &#10;    <tr class="gt_col_headings">
      <th class="gt_col_heading gt_columns_bottom_border gt_left" rowspan="1" colspan="1" scope="col" id="Model">Regression model</th>
      <th class="gt_col_heading gt_columns_bottom_border gt_right" rowspan="1" colspan="1" scope="col" id="N">Sample size</th>
      <th class="gt_col_heading gt_columns_bottom_border gt_right" rowspan="1" colspan="1" scope="col" id="OR">Odds ratio</th>
      <th class="gt_col_heading gt_columns_bottom_border gt_left" rowspan="1" colspan="1" scope="col" id="CI">95% CI</th>
      <th class="gt_col_heading gt_columns_bottom_border gt_left" rowspan="1" colspan="1" scope="col" id="P_value">P-value</th>
    </tr>
  </thead>
  <tbody class="gt_table_body">
    <tr><td headers="Model" class="gt_row gt_left">Crude model</td>
<td headers="N" class="gt_row gt_right">61,106</td>
<td headers="OR" class="gt_row gt_right">2.29</td>
<td headers="CI" class="gt_row gt_left">2.09–2.50</td>
<td headers="P_value" class="gt_row gt_left">&lt;0.001</td></tr>
    <tr><td headers="Model" class="gt_row gt_left">Adjusted model</td>
<td headers="N" class="gt_row gt_right">61,106</td>
<td headers="OR" class="gt_row gt_right">2.15</td>
<td headers="CI" class="gt_row gt_left">1.96–2.36</td>
<td headers="P_value" class="gt_row gt_left">&lt;0.001</td></tr>
  </tbody>
  <tfoot>
    <tr class="gt_sourcenotes">
      <td class="gt_sourcenote" colspan="5">Reference group: non-current e-cigarette users. Adjusted model includes age, sex, race/ethnicity and household income. Both models account for the BRFSS survey design.</td>
    </tr>
  </tfoot>
</table>
</div>

Generating Table for Effect Modification by Sex

``` r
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

<div id="tjkkhpkand" style="padding-left:0px;padding-right:0px;padding-top:10px;padding-bottom:10px;overflow-x:auto;overflow-y:auto;width:auto;height:auto;">
<style>#tjkkhpkand table {
  font-family: system-ui, 'Segoe UI', Roboto, Helvetica, Arial, sans-serif, 'Apple Color Emoji', 'Segoe UI Emoji', 'Segoe UI Symbol', 'Noto Color Emoji';
  -webkit-font-smoothing: antialiased;
  -moz-osx-font-smoothing: grayscale;
}
&#10;#tjkkhpkand thead, #tjkkhpkand tbody, #tjkkhpkand tfoot, #tjkkhpkand tr, #tjkkhpkand td, #tjkkhpkand th {
  border-style: none;
}
&#10;#tjkkhpkand p {
  margin: 0;
  padding: 0;
}
&#10;#tjkkhpkand .gt_table {
  display: table;
  border-collapse: collapse;
  line-height: normal;
  margin-left: auto;
  margin-right: auto;
  color: #333333;
  font-size: 16px;
  font-weight: normal;
  font-style: normal;
  background-color: #FFFFFF;
  width: auto;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #A8A8A8;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #A8A8A8;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
}
&#10;#tjkkhpkand .gt_caption {
  padding-top: 4px;
  padding-bottom: 4px;
}
&#10;#tjkkhpkand .gt_title {
  color: #333333;
  font-size: 125%;
  font-weight: initial;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-color: #FFFFFF;
  border-bottom-width: 0;
}
&#10;#tjkkhpkand .gt_subtitle {
  color: #333333;
  font-size: 85%;
  font-weight: initial;
  padding-top: 3px;
  padding-bottom: 5px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-color: #FFFFFF;
  border-top-width: 0;
}
&#10;#tjkkhpkand .gt_heading {
  background-color: #FFFFFF;
  text-align: center;
  border-bottom-color: #FFFFFF;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
}
&#10;#tjkkhpkand .gt_bottom_border {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#tjkkhpkand .gt_col_headings {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
}
&#10;#tjkkhpkand .gt_col_heading {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: normal;
  text-transform: inherit;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: bottom;
  padding-top: 5px;
  padding-bottom: 6px;
  padding-left: 5px;
  padding-right: 5px;
  overflow-x: hidden;
}
&#10;#tjkkhpkand .gt_column_spanner_outer {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: normal;
  text-transform: inherit;
  padding-top: 0;
  padding-bottom: 0;
  padding-left: 4px;
  padding-right: 4px;
}
&#10;#tjkkhpkand .gt_column_spanner_outer:first-child {
  padding-left: 0;
}
&#10;#tjkkhpkand .gt_column_spanner_outer:last-child {
  padding-right: 0;
}
&#10;#tjkkhpkand .gt_column_spanner {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  vertical-align: bottom;
  padding-top: 5px;
  padding-bottom: 5px;
  overflow-x: hidden;
  display: inline-block;
  width: 100%;
}
&#10;#tjkkhpkand .gt_spanner_row {
  border-bottom-style: hidden;
}
&#10;#tjkkhpkand .gt_group_heading {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: middle;
  text-align: left;
}
&#10;#tjkkhpkand .gt_empty_group_heading {
  padding: 0.5px;
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  vertical-align: middle;
}
&#10;#tjkkhpkand .gt_from_md > :first-child {
  margin-top: 0;
}
&#10;#tjkkhpkand .gt_from_md > :last-child {
  margin-bottom: 0;
}
&#10;#tjkkhpkand .gt_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  margin: 10px;
  border-top-style: solid;
  border-top-width: 1px;
  border-top-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: middle;
  overflow-x: hidden;
}
&#10;#tjkkhpkand .gt_stub {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-right-style: solid;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#tjkkhpkand .gt_stub_row_group {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-right-style: solid;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  padding-left: 5px;
  padding-right: 5px;
  vertical-align: top;
}
&#10;#tjkkhpkand .gt_row_group_first td {
  border-top-width: 2px;
}
&#10;#tjkkhpkand .gt_row_group_first th {
  border-top-width: 2px;
}
&#10;#tjkkhpkand .gt_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#tjkkhpkand .gt_first_summary_row {
  border-top-style: solid;
  border-top-color: #D3D3D3;
}
&#10;#tjkkhpkand .gt_first_summary_row.thick {
  border-top-width: 2px;
}
&#10;#tjkkhpkand .gt_last_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#tjkkhpkand .gt_grand_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#tjkkhpkand .gt_first_grand_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-style: double;
  border-top-width: 6px;
  border-top-color: #D3D3D3;
}
&#10;#tjkkhpkand .gt_last_grand_summary_row_top {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: double;
  border-bottom-width: 6px;
  border-bottom-color: #D3D3D3;
}
&#10;#tjkkhpkand .gt_striped {
  background-color: rgba(128, 128, 128, 0.05);
}
&#10;#tjkkhpkand .gt_table_body {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#tjkkhpkand .gt_footnotes {
  color: #333333;
  background-color: #FFFFFF;
  border-bottom-style: none;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
}
&#10;#tjkkhpkand .gt_footnote {
  margin: 0px;
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#tjkkhpkand .gt_sourcenotes {
  color: #333333;
  background-color: #FFFFFF;
  border-bottom-style: none;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
}
&#10;#tjkkhpkand .gt_sourcenote {
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#tjkkhpkand .gt_left {
  text-align: left;
}
&#10;#tjkkhpkand .gt_center {
  text-align: center;
}
&#10;#tjkkhpkand .gt_right {
  text-align: right;
  font-variant-numeric: tabular-nums;
}
&#10;#tjkkhpkand .gt_font_normal {
  font-weight: normal;
}
&#10;#tjkkhpkand .gt_font_bold {
  font-weight: bold;
}
&#10;#tjkkhpkand .gt_font_italic {
  font-style: italic;
}
&#10;#tjkkhpkand .gt_super {
  font-size: 65%;
}
&#10;#tjkkhpkand .gt_footnote_marks {
  font-size: 75%;
  vertical-align: 0.4em;
  position: initial;
}
&#10;#tjkkhpkand .gt_asterisk {
  font-size: 100%;
  vertical-align: 0;
}
&#10;#tjkkhpkand .gt_indent_1 {
  text-indent: 5px;
}
&#10;#tjkkhpkand .gt_indent_2 {
  text-indent: 10px;
}
&#10;#tjkkhpkand .gt_indent_3 {
  text-indent: 15px;
}
&#10;#tjkkhpkand .gt_indent_4 {
  text-indent: 20px;
}
&#10;#tjkkhpkand .gt_indent_5 {
  text-indent: 25px;
}
&#10;#tjkkhpkand .katex-display {
  display: inline-flex !important;
  margin-bottom: 0.75em !important;
}
&#10;#tjkkhpkand div.Reactable > div.rt-table > div.rt-thead > div.rt-tr.rt-tr-group-header > div.rt-th-group:after {
  height: 0px !important;
}
</style>
<table class="gt_table" data-quarto-disable-processing="false" data-quarto-bootstrap="false">
  <thead>
    <tr class="gt_heading">
      <td colspan="3" class="gt_heading gt_title gt_font_normal gt_bottom_border" style>Table 3. Effect Modification by Sex</td>
    </tr>
    &#10;    <tr class="gt_col_headings">
      <th class="gt_col_heading gt_columns_bottom_border gt_left" rowspan="1" colspan="1" scope="col" id="Comparison">Comparison</th>
      <th class="gt_col_heading gt_columns_bottom_border gt_right" rowspan="1" colspan="1" scope="col" id="OR">Estimate</th>
      <th class="gt_col_heading gt_columns_bottom_border gt_left" rowspan="1" colspan="1" scope="col" id="CI">95% CI</th>
    </tr>
  </thead>
  <tbody class="gt_table_body">
    <tr><td headers="Comparison" class="gt_row gt_left">Male</td>
<td headers="OR" class="gt_row gt_right">2.04</td>
<td headers="CI" class="gt_row gt_left">1.81–2.31</td></tr>
    <tr><td headers="Comparison" class="gt_row gt_left">Female</td>
<td headers="OR" class="gt_row gt_right">2.27</td>
<td headers="CI" class="gt_row gt_left">1.97–2.61</td></tr>
    <tr><td headers="Comparison" class="gt_row gt_left">Ratio of ORs (female/male)</td>
<td headers="OR" class="gt_row gt_right">1.11</td>
<td headers="CI" class="gt_row gt_left">0.92–1.34</td></tr>
  </tbody>
  <tfoot>
    <tr class="gt_sourcenotes">
      <td class="gt_sourcenote" colspan="3">Adjusted for age, race/ethnicity, and household income. Reference group: non-current users within each sex.</td>
    </tr>
    <tr class="gt_sourcenotes">
      <td class="gt_sourcenote" colspan="3">P-value for interaction: 0.263</td>
    </tr>
  </tfoot>
</table>
</div>

Generating Figures for ORs

Crude VS Adjusted ORs

``` r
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

![](FINALADA_files/figure-gfm/unnamed-chunk-41-1.png)<!-- -->

Sex-specific aORs

``` r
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

![](FINALADA_files/figure-gfm/unnamed-chunk-42-1.png)<!-- -->

Sensitivity Analysis Figure

``` r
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

![](FINALADA_files/figure-gfm/unnamed-chunk-43-1.png)<!-- -->

## Overall Conclusion

Among 61,106 adults aged 18–39, current e-cigarette use was
significantly associated with frequent mental distress after adjusting
for age, sex, race/ethnicity, and household income (aOR = 2.15; 95% CI:
1.96–2.36; p \< 0.001). Model diagnostics supported retaining the
original adjusted model, and there was insufficient evidence of effect
modification by sex (p = 0.263). The sensitivity analysis further
demonstrated that the association was relatively robust to the exclusion
of respondents with missing household income information. Overall, these
findings highlight the relationship between e-cigarette use and mental
health among young adults and support the need for integrated tobacco
prevention and mental health initiatives. However, given the
cross-sectional study design, causal relationships and temporal ordering
cannot be established.
