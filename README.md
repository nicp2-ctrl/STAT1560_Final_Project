------------------------------------------------------------------------

# STAT1560_Final_Project

## Introduction

The prevalence of substance use disorders (SUDs) is on the rise as shifting legislation affects the availability, ease of obtainment, and stigma around use. Seeking treatment can be an incredibly effective way to mitigate negative effects of SUDs through methods like prescribing medications to reduce cravings, individual therapy to teach coping mechanisms, and providing safe spaces post-relapse. As helpful as treatment can be, there are many reasons people with SUDs do not seek treatment. The most common reasons cited for not seeking treatment include prohibitive cost, lack of availability, stigma around substance use, and lack of knowledge about the available resources.

The purpose of this project is to examine which factors might act as predictors for a person with an SUD deciding to not seek treatment. Identifying these risk factors is vital in developing interventions that allow for easier treatment initiation for those who would greatly benefit, but are currently underserved.

Our goal is to use 2025 public-use file of the National Survey on Drug Use and Health (NSDUH) which is administered by the Substance Abuse and Mental Health Services Administration (SAMHSA) to examine the factors which are least associated with treatment initiation via hierarchical multiple regression.

### Research Questions

We had two primary points of inquiry going into this project:

Research Question 1: How do certain characteristics (i.e. demographic factors) or experiences (i.e. other treatments) affect the likelihood of someone with substance use disorder getting treatment?

Research Question 2: Can targeted interventions meant to further support vulnerable populations with SUDs potentially result in a notable increase in treatment initiation overall?

In order to answer these questions, we implemented a data analysis pipeline that made use of custom functions. These, as well as the broader research design are described below.

## Repository Structure

This repository contains quite a few files and folders, we describe the structure below:

- `README.md` : This file, gives basic project information as well as information about the repository and findings.

- `.gitignore` : Tells GitHub to ignore certain files, like our data

- `proj_functions.R` : Contains all the necessary custom functions for this project. Runs no code, just provides the functions. These functions are as follows, and they will be discussed in further detail within this README:

  - Functions within `proj_functions.R` : `mult_regress()`, `extract_prob()`, `gen_data()`, and `sum_prob_res()`

- `data_cleaning.R` : Contains the necessary data cleaning to the NSDUH 2025 file.

- `Tests` folder: Contains tests and checks for all functions included in the repository.

  - `extract_prob_tests.R` : Includes input and stopping checks for function, also imports sample data and cleaning from `data_cleaning.R` to ensure accuracy when compared to the manual way of getting conditional probabilities.

  - `gen_data_tests.R` : Includes input and stopping checks for function, also imports sample data and cleaning from `data_cleaning.R` to perform a small data generation example with 100 rows. The output is checked for unusual columns and unlikely results like all 0 columns. A small intervention dataset is also generated to ensure this functionality did not break anything.

  - `sum_prob_res_tests.R` : Includes input and stopping checks for function as well as a toy dataframe with correct structure and known proportions to ensure output accuracy.

- `data_analysis.R` : Contains the full data analysis pipeline for answering our two research questions.

- `Analysis and Results` folder: Contains all tables and figures resulting from the analysis.

  - These include a clean sample characteristics table (for the NSDUH data) as well as ones for the generated data (control and intervention) for the purposes of comparison between groups.

  - It also includes RQ1 figures and tables outputted from `mult_regress()`

  - Finally, it includes RQ2 results figures and tables outputted from `sum_prob_res()`

## Functions:

This project contains 4 custom functions, one relating to RQ 1 and three relating to RQ 2. The roxygen documentation and general structure for these functions can be found below.

They will be explained in basic terms here:

1.  `mult_regress()` - Given data, independent variables, dependent variables, and demographics, calculates multiple hierarchical regressions and outputs figures for each model. No dependencies.

    1.  Input: Cleaned NSDUH dataset, selected independent variables, demographics, and dependent variables.

    2.  Output: Combined regression table with one row per model and a list of figures for each model.

2.  `extract_prob()` - Allows for the quick extraction of binary probabilities, has arguments for if you want the outcome and conditional variable to be T/F. Is used within the gen_data function. No dependencies.

    1.  Input: A dataset, a binary outcome variable, any conditional variables to account for. This is meant for cleaned NSDUH data, but it could work independent of this as long as variable conditions are meant.

    2.  Output: A single number indicating probability (if 'given' variables are binary) or a table of probabilities (if 'given' variables were categorical) based on argument input.

3.  `gen_data()` - Takes in the clean NSDUH dataset and uses the `extract_prob()` function to extract conditional probabilities that were used in `sample()` or `rbinom()` as weighted coin-flips and dice-rolls. Needs `extract_prob()` function and very specific column names to work. Includes an argument for an intervention based on Morgenstern et al. (2006) that reported the effects of an intervention on treatment-seeking for women with SUD enrolled in a social support program.

    1.  Input: The cleaned NSDUH dataset, the number of rows to generate, and an argument on if our intervention should be accounted for. Errors will be thrown if data requirements are not met

    2.  Output: A random dataframe of n rows generated using the probabilities extracted from the cleaned NSDUH dataset.

4.  `sum_prob_res()` - Takes a control dataframe and a treatment dataframe generated by `gen_data()` and summarizes the results in a table and accompanying graph. Treatment dataframe in this context is one where `gen_data(intervention == TRUE)`. Dependent on `gen_data()` output

    1.  Input: gen_data() output with specific columns relating to the intervention.

    2.  Output: Summary table of the percentage of people in each affected group who inititated treatment that performs a prop.test to signal statistically significant differences between proportions. Includes a graph showing these proportions as percentages.

```{r}
#####################
# RQ 1 FUNCTIONS
######################

# 1. APPLYING HIERARCHAL MULTIPLE REGRESSION


#' Applying Hierarchical Multiple Regression and Creating Tables + Figures
#' 
#' @description Given data, independent variables, dependent variables, and demographics,
#' calculate multiple regressions and output figures.
#' 
#' @param data A dataframe containing the variables of interest.
#' @param outcomes one or multiple numeric columns within data to be used as the independent
#' variable. If specifying multiple outcome variables, regressions will be run
#' independently per each independent variable.
#' @param demos one or multiple numeric columns within data to be used as demographics.
#' @param deps one or multiple numeric columns within data to be used as dependent variables.
#' 
#' @return regression table and a list of figures for each specified independent variable.

mult_regress <- function(data, outcomes, demos, deps)

#########################
# RQ 2 FUNCTIONS
#########################

# 2. EXTRACTING PROBABILITIES OF BINARY VARIABLES GIVEN CERTAIN CONDITIONS


#' Extracting Conditional Probabilities of Binary Outcome Variables
#' 
#' @description This function extracts the probability that an event 
#' will occur "given" certain conditions takes in a dataframe ("data"), 
#' a binary outcome variable ("cond"), and, optionally one or more 
#' variables on which the odds of the outcome variable will be 
#' predicated on ("given"). It will return either a single probability 
#' or a dataframe containing probabilities if the given variable(s) 
#' are categorical rather than binary.
#' 
#' @param data A dataframe containing the variables of interest.
#' @param cond The outcome of interest. Must be a binary variable,
#' e.g. all values must be 0 or 1 (or TRUE or FALSE).
#' @param given Optional argument designating the conditional 
#' variables that are taken into account when finding the 
#' probability of `cond`. Ideally, these are binary variables 
#' so that a direct probability of interest can be extracted, 
#' but they can be categorical. However, in that case, 
#' `categorical` must == TRUE
#' @param categorical Argument indicating if `given` is a 
#' categorical variable. Default value is FALSE. If this is set
#' to TRUE, a dataframe will be returned rather than a single 
#' proportion. If the `given` argument is unused when 
#' `categorical == TRUE` or if `given` is categorical and 
#' `categorical == FALSE`, errors will be thrown.
#' @param cond_true Indicates if we are looking for the probability
#' of `cond` being TRUE, corresponds to 1 in a binary var. 
#' Default is TRUE. If `cond_true == FALSE` the probability of
#' `cond == 0` will be calculated.
#' @param given_true Indicates if we are looking for the prob
#' of `cond` given that `given` is TRUE. Default is TRUE. If 
#' `given` is multiple variables, the probability extracted will 
#' be based on if all of them are TRUE. `given_true == FALSE` 
#' would find the probability of `cond` given every single 
#' conditional variable is NOT true.
#' @param check Default TRUE, argument specifies if all the checks
#' should be done on the input data. If FALSE, these checks are not
#' done, meant as a time-saving metric.
#' 
#' @return Either a single number probability of `cond` given any 
#' conditional variables (if `categorical == FALSE`, the default) 
#' or a dataframe of probabilities (if `categorical == TRUE`).
extract_prob <- function(data, 
                         cond, 
                         given = NULL, 
                         categorical = FALSE,
                         cond_true = TRUE,
                         given_true = TRUE,
                         check = TRUE)
                         
#' Generate Data Based on NSDUH Sample Data
#' 
#' @description This function generates and returns a random dataset of `n` 
#' rows based on the sample characteristics of the NSDUH sample dataset. 
#' It utilizes conditional probabilites extracted from the dataset using the 
#' `extract_prob` function included in this file. It also accounts for 
#' an intervention described in Morgenstern et al. (2006). See `intervention`
#' argument for more. Function can take time to run, typically about a 
#' minute per 100 rows.
#' 
#' @param n An integer indicating how many rows/observations should be 
#' generated with this function.
#' @param data A dataframe containing cleaned NSDUH data with 
#' particular column names. This function will not work, or be limited
#' in its accuracy wihtout these factors.
#' @param intervention Logical, default FALSE. Impliments the results
#' of a paper by Morgenstern et al. (2006) that found
#' that women with SUDs who were in the Temporary Assistance for 
#' Needy Families (TANF) program and recieved Intensive Case Management (ICM)
#' while in the program were 16.11% more likely to initiate treatment 
#' for SUDs than women in the control group (usual care). If TRUE and
#' the observations were women below the poverty level, their odds of 
#' initiating treatment will increase by 0.1611.
#' 
#' @return A dataframe containing 19 variables. Includes observation 
#' demographics, location, insurance status, age of first drink,
#' SUDs (specific and total number), and whether they initiated treatment
#' for SUDs. 
gen_data <- function(n = 100, data, intervention = FALSE)


# 4. SUMMARIZING RESULTS FROM CONTROL AND TREATMENT GROUP FROM GEN_DATA

#' Summarize Results of Control and Intervention Data Generation
#' 
#' @description Takes in a `control` and a `treatment` dataframe 
#' generated using `gen_data` (presumably control is where 
#' `gen_data(intervention == FALSE)` and treatment is where 
#' `gen_data(intervention == TRUE`), and creates a visualization of the
#' percentage of people in dataset overall as well as affected groups who
#' initiated treatment. Groups are 'Overall', 'Women', 'People Living in 
#' Poverty' and 'Women Living in Poverty' It also creates a summary 
#' table of these differences that performs a prop.test to determine 
#' if there was a statically significant difference between the control 
#' and treatment groups. Saves both of these objects within function.
#' 
#' @param control The control dataframe, presumably the output of
#' `gen_data(intervention == FALSE)`. Requires columns 'any treat', 'female',
#' and 'pov_level' as these are the groups directly affected by the 
#' intervention.
#' @param treatment The treatment dataframe, presumably the output of
#' `gen_data(intervention == TRUE)`. Requires columns 'any treat', 'female',
#' and 'pov_level' as these are the groups directly affected by the 
#' intervention.
#' 
#' @return A list containing `graph` - a bar graph of the percentage 
#' of people in each designated group that got treatment and `tab` - 
#' a summary table containing the number and percentage of each group
#' that initiated treatment as well as the p-value of the prop.test 
#' performed on the two groups.
sum_prob_res <- function(control, treatment)

```

### Packages

This analysis is dependent on several packages, we recommend loading them in, or installing them if you have not.

```{r}
# LOADING IN NECESSARY PACKAGES
library(ggplot2)
library(gt)
library(gtsummary)
library(gtable)
library(tidyverse)
library(dplyr)
library(broom)
library(broom.helpers)
library(testthat)
library(psych)
library(magrittr)
```

## Results of Analysis

Tables and figures may be alluded to in this section, these are stored in the `analysis_and_results` folder in the repository.

### Research Question 1

### Research Question 2

In comparing the intervention sample with our control sample, we can see that there was very little change in the percentage of the overall sample that initiated treatment between the two groups. This is a similar story for women, with no increase in treatment initiation for women in the treatment group. However, we see a significant increase in the percentage of those that are below the poverty line (from 16%-24%), and especially women living below the poverty line (from 15%-27%), who initiated SUD treatment. These differences were found to be statistically significant at the p\<0.05 level, indicating that the implementation of the intervention did result in a significant increase in the treatment-seeking behaviors of some affected, vulnerable populations within our sample.

While this targeted intervention might not have increased the overall treatment initiation behaviors of our simulated sample, it did significantly increase the odds of people, especially women, living in poverty seeking treatment. This shows the potential benefits of these targeted interventions, especially ones that are built into existing social support services. This model also shows the potential benefits to utilizing a simulated treatment model for gauging the effectiveness of an intervention on a larger scale. We recommend future research be done with multiple targeted interventions performed in separate simulations as well as in an overall model to see what combination of targeted treatments might result in the most notable overall increase in treatment-seeking behaviors.

## Sources

[**Intervention study**]{.underline}:

Morgenstern, J., Blanchard, K. A., McCrady, B. S., McVeigh, K. H., Morgan, T. J., & Pandina, R. J. (2006). Effectiveness of Intensive Case Management for Substance-Dependent Women Receiving Temporary Assistance for Needy Families. *American Journal of Public Health*, *96*(11), 1899–2079.

[**Dataset:**]{.underline}

"U.S. Department of Health and Human Services, Substance Abuse and Mental Health Services Administration, Center for Behavioral Health Statistics and Quality. (2026). National Survey on Drug Use and Health 2025 (puf2025_102326). Retrieved from <https://www.samhsa.gov/data/data-we-collect/nsduh-national-survey-drug-use-and-health/datafiles/2025#data_users_guide>
