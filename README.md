# ADA Final Project: Associations Between Frequent Mental Distress and E-Cigarette Use Among Young Adults in the United States

## Project Description

This project examines whether current e-cigarette use is associated with frequent mental distress among U.S. adults aged 18–39 using data from the 2025 Behavioral Risk Factor Surveillance System (BRFSS). Frequent mental distress is defined as experiencing 14 or more days of poor mental health within the past 30 days. While previous research has primarily examined the relationship between e-cigarette use and specific mental health outcomes, such as depression and anxiety, this project examines frequent mental distress as a broader measure of poor mental health.

The analysis addresses the following objectives:

1. Estimate the association between current e-cigarette use and frequent mental distress among adults aged 18–39.
2. Examine whether this association remains statistically significant after adjusting for age, sex, race/ethnicity, and household income.
3. Assess whether sex modifies the association between current e-cigarette use and frequent mental distress.

An additional sensitivity analysis examines the potential impact of excluding respondents with missing household income information.

This study uses an observational, cross-sectional study design. All regression models account for the BRFSS complex survey design, including sampling weights, strata, and primary sampling units (PSUs). The primary analysis uses a complete-case approach, resulting in a final analytic sample of 61,106 respondents.

## Files Included

| File | Description |
|---|---|
| `FINALPROJECTADA.Rmd` | Complete analytical code, including data preparation, variable recoding, sample selection, descriptive statistics, logistic regression, assumption testing, effect modification, and sensitivity analysis |
| `FINALPROJECTADA.md` | Knitted Markdown report containing the analytical code, statistical outputs, tables, figures, and interpretations |
| `FINALPROJECTADA_files/` | Supporting figures generated during the knitting process |
| `output/` | Exported tables, figures, sample selection counts, and statistical results |
| `README.md` | Project description, data documentation, analytical workflow, and reproducibility instructions |

The original BRFSS public-use dataset (`LLCP2025.XPT`) can be downloaded directly from the CDC. The original dataset remains unchanged throughout the analysis, with all data cleaning and variable recoding performed within R.

## Data Source

Behavioral Risk Factor Surveillance System (BRFSS), 2025, from the Centers for Disease Control and Prevention (CDC):

https://www.cdc.gov/brfss/annual_data/annual_2025.html

BRFSS is a national telephone-based health surveillance system established in 1984 that collects information on health-related risk behaviors, chronic health conditions, overall health, and the use of preventive services among adults in the United States.

The 2025 BRFSS dataset contains 356,158 records from 47 states, the District of Columbia, Guam, and Puerto Rico. This analysis is restricted to adults aged 18–39 residing in participating U.S. states and the District of Columbia.

One public-use SAS transport file (`LLCP2025.XPT`) is used for the entire analysis. No external datasets are merged.

### Variables Used

| BRFSS Variable | Analytical Variable | Description |
|---|---|---|
| `_CURECI3` | `vaping` | Current e-cigarette use: current user (1) or non-current user (0) |
| `_MENT14D` | `fmd` | Frequent mental distress: 14–30 days (1) or 0–13 days (0) of poor mental health |
| `_AGE80` | `age` | Age in years, restricted to adults aged 18–39 |
| `SEXVAR` | `sex` | Respondent sex: male or female |
| `_RACEGR3` | `race` | Race/ethnicity, categorized into five groups |
| `_INCOMG1` | `income` | Annual household income, categorized into seven groups |
| `_LLCPWT` | `weight` | Final BRFSS sampling weight |
| `_STSTR` | `strata` | Sampling strata |
| `_PSU` | `psu` | Primary sampling unit |
| `_STATE` | `state` | State or territory of residence |

Age, sex, race/ethnicity, and household income were selected as potential confounders based on existing literature and their conceptual relationships with both e-cigarette use and mental health rather than statistical significance alone. Household income was included as a measure of socioeconomic status. Sex was additionally examined as a potential effect modifier.

## What the Code Does

### `FINALPROJECTADA.Rmd`

Sections run in the following order:

1. **Load packages.** Load the R packages necessary for importing data, data manipulation, survey-weighted analyses, regression diagnostics, and generating tables and figures.

2. **Import and prepare data.** Import the 2025 BRFSS SAS transport file using `haven::read_xpt()`. Select the ten variables of interest, rename variables, and create cleaned analytical variables while retaining the original codes for verification.

3. **Variable recoding.** Create the binary exposure and outcome variables and categorical covariates:
   - Current e-cigarette use: current user (1) and non-current user (0).
   - Frequent mental distress: 14–30 days (1) and 0–13 days (0) of poor mental health within the past 30 days.
   - Age: continuous.
   - Sex: male and female.
   - Race/ethnicity: non-Hispanic White, non-Hispanic Black, non-Hispanic other single race, non-Hispanic multiracial, and Hispanic.
   - Household income: seven categories, ranging from under $15,000 to $200,000 or more.

4. **Inclusion and exclusion criteria.** Apply the following eligibility criteria:
   - Residence in a participating U.S. state or the District of Columbia.
   - Age between 18 and 39 years.
   - Valid information on current e-cigarette use.
   - Valid information on frequent mental distress.
   - Complete information on all selected potential confounders.
   - Valid, positive sampling weights and non-missing survey design variables.

   Calculate the number of respondents remaining and excluded at each stage. The final complete-case analytic sample consists of 61,106 respondents.

5. **Missing data assessment.** Calculate the frequency and percentage of missing observations for the exposure, outcome, and selected covariates. Conduct preliminary unweighted comparisons between respondents included in and excluded from the complete-case analysis.

6. **Construct the complex survey design.** Use `survey::svydesign()` to incorporate the BRFSS sampling weights, strata, and primary sampling units. Construct the survey design using the larger dataset with valid survey design information before restricting it to the eligible analytic population through domain analysis. Specify an adjustment for singleton PSUs in the original survey design.

7. **Descriptive statistics and Table 1.** Generate demographic and sample characteristics for the overall analytic population and by current e-cigarette use status.
   - Categorical variables are summarized using unweighted counts and survey-weighted percentages.
   - Continuous age is summarized using weighted means and standard deviations.
   - Estimate the overall weighted prevalence of current e-cigarette use and frequent mental distress.
   - Estimate the weighted prevalence of frequent mental distress by e-cigarette use status with 95% confidence intervals.
   - Generate Figure 1 to visualize differences in frequent mental distress prevalence between current and non-current e-cigarette users.

8. **Binary logistic regression (primary analysis).** Fit survey-weighted binary logistic regression models using `survey::svyglm()` with a quasibinomial family:
   - Model 1: crude association between current e-cigarette use and frequent mental distress.
   - Model 2: association adjusted for age, sex, race/ethnicity, and household income.

   Extract crude and adjusted odds ratios, 95% confidence intervals, and p-values. Compare the crude and adjusted odds ratios to examine the change in the estimated association following adjustment. Generate Table 2 and Figure 2.

9. **Regression assumption testing and model diagnostics.** Assess the following:
   - Successful model convergence and consistency of analytic sample sizes.
   - Binary outcome coding.
   - Sparse data and potential separation through contingency tables, regression coefficients, and standard errors.
   - Multicollinearity using generalized variance inflation factors (GVIFs).
   - Linearity of age on the logit scale by comparing the original adjusted model with a natural spline model using a design-adjusted Wald test.
   - Potentially influential observations using Cook's distance from an auxiliary weighted logistic regression model.

   Adjusted GVIF values ranged from 1.022 to 1.064, indicating minimal multicollinearity. The linearity assessment provided insufficient evidence of nonlinearity (p = 0.268). The maximum Cook's distance was 0.0626, with no observations exceeding the conventional threshold of 1. Based on these diagnostic assessments, the original adjusted model was retained as the primary model. Cook's distance was interpreted as an exploratory diagnostic because it does not fully account for the complex survey design.

10. **Effect modification by sex.** Fit an additional survey-weighted logistic regression model containing an interaction term between current e-cigarette use and sex. Conduct a design-adjusted Wald test to assess effect modification. Calculate sex-specific adjusted odds ratios and corresponding 95% confidence intervals using linear contrasts and the model covariance matrix. Calculate the ratio of odds ratios to compare the associations among males and females.

    The interaction was not statistically significant (p = 0.263), providing insufficient evidence of effect modification by sex on the odds ratio scale. Generate Table 3 and Figure 3.

11. **Sensitivity analysis for missing household income.** Assess the potential impact of excluding respondents with missing household income information by comparing three survey-weighted logistic regression models:
    - Larger eligible sample without household income adjustment (N = 72,731).
    - Complete-case sample without household income adjustment (N = 61,106).
    - Complete-case sample with household income adjustment (N = 61,106).

    All three models adjust for age, sex, and race/ethnicity. Comparing the first two models examines the impact of restricting the analytic population, while comparing the second and third models examines the impact of additional adjustment for household income.

    The association remained statistically significant across all three models, suggesting relative robustness to the exclusion of respondents with missing household income information. Generate Table 4 and Figure 4.

12. **Final tables, figures, and interpretations.** Generate formatted statistical tables using `gt` and separate figures using `ggplot2`. Provide written interpretations of the descriptive results, regression findings, diagnostic assessments, effect modification, and sensitivity analysis.

Statistical significance is assessed at α = 0.05 throughout the analysis.

## Outputs

The analysis generates the following tables and figures:

| Output | Content |
|---|---|
| Table 1 | Study population characteristics overall and by current e-cigarette use status |
| Table 2 | Crude and adjusted logistic regression results |
| Table 3 | Sex-specific adjusted odds ratios, ratio of odds ratios, and interaction test |
| Table 4 | Sensitivity analysis for missing household income |
| Figure 1 | Survey-weighted prevalence of frequent mental distress by current e-cigarette use status |
| Figure 2 | Crude and adjusted odds ratios with 95% confidence intervals |
| Figure 3 | Sex-specific adjusted odds ratios with 95% confidence intervals |
| Figure 4 | Sensitivity analysis illustrating the impact of sample restriction and income adjustment |
| Cook's distance plot | Exploratory assessment of potentially influential observations |
| Sample selection results | Number of observations remaining and excluded at each eligibility stage |
| Missing data results | Frequency and percentage of missing observations for each analytical variable |
| Regression diagnostics | Model convergence, sparse data assessment, GVIFs, linearity testing, and influential observation screening |

The knitted Markdown report contains the analytical code, statistical outputs, figures, and corresponding interpretations.

## Summary of Findings

The final analytic sample included 61,106 adults aged 18–39, of whom 8,730 reported current e-cigarette use and 12,405 reported frequent mental distress. These counts are unweighted.

### Primary Regression Results

| Model | Odds Ratio | 95% Confidence Interval | P-value |
|---|---:|---|---|
| Crude | 2.29 | 2.09–2.50 | <0.001 |
| Adjusted | 2.15 | 1.96–2.36 | <0.001 |

After adjusting for age, sex, race/ethnicity, and household income, current e-cigarette users had 2.15 times the odds of experiencing frequent mental distress compared with non-current users. Adjustment reduced the estimated odds ratio by approximately 5.79%, but the association remained statistically significant.

### Effect Modification by Sex

| Comparison | Estimate | 95% Confidence Interval |
|---|---:|---|
| Male adjusted OR | 2.04 | 1.81–2.31 |
| Female adjusted OR | 2.27 | 1.97–2.61 |
| Ratio of ORs (female/male) | 1.11 | 0.92–1.34 |

Although the estimated association was numerically stronger among females, there was insufficient evidence that sex modified the association between current e-cigarette use and frequent mental distress (p = 0.263).

### Sensitivity Analysis

| Model | Sample Size | Adjusted OR | 95% Confidence Interval |
|---|---:|---:|---|
| Larger sample without income | 72,731 | 2.35 | 2.16–2.56 |
| Complete-case sample without income | 61,106 | 2.28 | 2.08–2.50 |
| Complete-case sample with income | 61,106 | 2.15 | 1.96–2.36 |

Approximately 15.98% of otherwise eligible respondents were excluded due to missing household income information. Restricting the sample to respondents with complete income information reduced the estimated odds ratio by approximately 2.99%.

The association remained statistically significant across all three model specifications, suggesting that the findings were relatively robust to the exclusion of respondents with missing household income information. However, the possibility of selection bias cannot be ruled out.

Overall, the findings demonstrate a significant association between current e-cigarette use and frequent mental distress among young adults. However, because the exposure and outcome were measured during the same survey period, causal relationships and temporal ordering cannot be established.

## How to Run

1. Clone or download this GitHub repository.

2. Download the 2025 BRFSS public-use dataset from the CDC website:

   https://www.cdc.gov/brfss/annual_data/annual_2025.html

3. Extract the SAS transport file (`LLCP2025.XPT`) and place it in the same directory as the R Markdown file.

4. Install the required R packages if they are not already installed:

   `install.packages(c("haven", "tidyverse", "survey", "gt", "car", "rmarkdown", "knitr"))`

   If the original package-loading section is retained, also install `dbplyr`, `openxlsx`, `pacman`, and `gtsummary`.

5. Open `FINALPROJECTADA.Rmd` in RStudio.

6. Verify that the dataset import path corresponds to the location of the downloaded BRFSS dataset. If the dataset and R Markdown file are stored in the same directory, the import path can be written as:

   `BRFSS2025 <- read_xpt("LLCP2025.XPT")`

7. Click **Knit to GitHub Document** to execute the analysis and generate the Markdown report (`FINALPROJECTADA.md`).

8. If working interactively, execute all code chunks sequentially because later sections depend on objects created in earlier sections, including the cleaned analytical dataset, survey design object, and fitted regression models.

9. Review the generated Markdown report to verify that all tables, figures, statistical results, and interpretations display correctly.

Keep the generated supporting figures directory in the same relative location as the Markdown report to ensure that figures display properly on GitHub.

## Reproducibility

All data cleaning, variable recoding, statistical analyses, and figure generation are documented using R Markdown. The original BRFSS dataset remains unchanged. The analytical code integrates statistical methods, numerical outputs, and written interpretations within a single document.

GitHub is used to make the analytical code, results, and supporting documentation accessible and to support version control. The R Markdown source file allows the analysis to be reproduced using the original public-use dataset, while the knitted Markdown report allows readers to review the results without independently executing the code.

The R version, operating system, and package versions used for the final analysis can be documented using `sessionInfo()`.

## Author

**Theresa Xuan Nguyen**
Advanced Data Analysis (ADA) Final Project  
Fall 2026
