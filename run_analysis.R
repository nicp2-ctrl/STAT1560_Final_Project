
################################################################################
# RUNNING PROJECT ANALYSIS
################################################################################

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

# SOURCING FUNCTIONS FROM FUNCTIONS REPO
source("https://raw.githubusercontent.com/nicp2-ctrl/STAT1560_Final_Project/refs/heads/main/proj_functions.R")

# IMPORTING DATA 
################################################################################
# load in data (just change the directory!)
load("~/Downloads/Brown 26-27/STAT1560/final_proj/NSDUH_2025.Rdata")

# set seed for data generation !
set.seed(1560)


# This file contains the code for running an analysis of this project

# Steps are broken down by research question (RQ)
# For all
# 1. Importing and cleaning dataset (pulled from data_cleaning.R)
# 2. Visualizing sample characteristics 
# RESEARCH QUESTION 1:
  # 3. Regression analysis on both datasets using mult_regress
# RESEARCH QUESTION 2: 
  # 4. Additional data cleaning
  # 5. Generating 2 sample dataframes using gen_data, 
    # A. NO INTERVENTION dataset and 
    # B. INTERVENTION dataset
      # * Please allow 30 minutes for the generation of both datasets with the 
      # given sample size. 
      # If the size of the sample is changed, this time will change
# 6. Creating visualizations of proportion results


# * DATA GENERATION WILL TAKE 20 MINUTES AT THE GIVEN SAMPLE SIZE
# * FOR A QUICK RUN THROUGH, CONSIDER A SMALLER SAMPLE SIZE

################################################################################

# 1. CLEANING AND PREPPING DATA FOR REGRESSION ANALYSIS (from data_cleaning.R)


# load in data (just change the directory!)
load("~/Downloads/Brown 26-27/STAT1560/final_proj/NSDUH_2025.Rdata")

# 1. CLEANING DATA

# renaming dataset from default
nsduh <- NSDUH_2025

# filtering data before to make the next steps potentially faster 
nsduh <- nsduh %>%
  # filtering for only respondents who had a SUD in past year (PY)
  # 8,931 people, aligns with codebook
  filter(UD5ILALANY == 1)

nsduh <- nsduh %>%
  # selecting vars of interest
  select(UD5ILALANY , UD5ILLANY,  IRPYUD5ALC, UD5OPIANY2, UD5CNSANY , 
         UD5TRQSDANY, UD5PSYANY, IRPYUD5MRJ, SUTRTOSVPY3, INCOME, POVERTY3 ,
         IRSEX, NEWRACE2, COUTYP6 , IRINSUR4 , IRALCAGE , 
         FUALC18 , CATAG6 ) %>%
  # not many missing values, and most are coded as such 
  na.omit()

# renaming variables 
nsduh <- nsduh %>%
  rename("anySUD" = UD5ILALANY,
         "drugSUD" = UD5ILLANY,
         "alcSUD" = IRPYUD5ALC,
         "opiSUD" = UD5OPIANY2,
         "psySUD" = UD5PSYANY,
         "sed_trq_SUD" = UD5TRQSDANY,
         "stimSUD" = UD5CNSANY,
         "marjSUD" = IRPYUD5MRJ,
         "any_treat" = SUTRTOSVPY3,
         "inc_lvl" = INCOME,
         "pov_lvl" = POVERTY3,
         "female" = IRSEX,
         "race_eth" = NEWRACE2,
         "metro_lvl" = COUTYP6,
         "any_ins" = IRINSUR4,
         "alc_age" = IRALCAGE,
         "alc_b4_18" = FUALC18,
         "age_cat" = CATAG6)

# labeling values in data
nsduh <- nsduh %>%
  # labeling income values
  mutate(inc_lvl = case_when(inc_lvl == 1 ~ "Less than $20,000",
                             inc_lvl == 2 ~ "$20,000 - $49,999",
                             inc_lvl == 3 ~ "$50,000 - $74,999",
                             inc_lvl == 4 ~ "$75,000 or More")) %>%
  # making poverty binary
  mutate(pov_lvl = ifelse(pov_lvl == 1, 1, 0)) %>%
  # making sex binary, w female as the category
  mutate(female = ifelse(female == 2, 1, 0)) %>%
  # coding insurance coverage binary rather than 1 and 2
  mutate(any_ins = ifelse(any_ins == 1, 1, 0)) %>%
  # making alc_b4_18 binary
  mutate(alc_b4_18 = ifelse(alc_b4_18 == 1, 1, 0)) %>%
  # labeling race/ eth
  mutate(race_eth = case_when(race_eth == 1 ~ "NH White",
                              race_eth == 2 ~ "NH Black",
                              race_eth == 3 ~ "NH Native Am",
                              race_eth == 4 ~ "NH Native HI or PI",
                              race_eth == 5 ~ "NH Asian",
                              race_eth == 6 ~ "NH Multi",
                              race_eth == 7 ~ "Hispanic")) %>%
  # labelling metro_lvl
  mutate(metro_lvl = case_when(metro_lvl == 1 ~ "Large Metro",
                               metro_lvl == 2 ~ "Small Metro",
                               metro_lvl == 3 ~ "Non-Metro")) %>%
  # labeling age 
  mutate(age_cat = case_when(age_cat == 1 ~ "12-17 Years Old",
                             age_cat == 2 ~ "18-25 Years Old",
                             age_cat == 3 ~ "26-34 Years Old",
                             age_cat == 4 ~ "35-49 Years Old",
                             age_cat == 5 ~ "50-64 Years Old",
                             age_cat == 6 ~ "65 or Older"))

# SAVING DATA UNDER DIFFERENT NAME FOR MR ANALYSIS
# and setting 991 values in first age of drinking to NA
nsduh_for_mr <- nsduh %>% mutate(alc_age = na_if(alc_age, 991))


################################################################################

# 2. VISUALIZING SAMPLE CHARACTERISTICS

# looking at sample statistics
nsduh_samp_stats<- tbl_summary(nsduh, 
            # sorting by treatment intiation
            by = "any_treat",
            # sorting categories by frequency rather than
            # alpha order
            sort = all_categorical(FALSE) ~ "frequency",
            # including only the original cols and the total_SUDS col
            include = c(2:18, 39),
            # making labels nicer looking
            label = list(drugSUD ~ "Any Drug SUD",
                         alcSUD ~ "Alcohol SUD",
                         opiSUD ~ "Opioid SUD",
                         psySUD ~ "Psychotheraputic SUD",
                         sed_trq_SUD ~ "Sedative/ Tranquilizer SUD",
                         stimSUD ~ "Stimulant SUD",
                         marjSUD ~ "Marijuana SUD",
                         inc_lvl ~ "Level of Income",
                         pov_lvl ~ "In Poverty",
                         female ~ "Female",
                         race_eth ~ "Race/ Ethnicity",
                         metro_lvl ~ "Urban Location",
                         any_ins ~ "Any Insurance Coverage",
                         alc_age ~ "Age at First Drink",
                         alc_b4_18 ~ "First Drink Before 18",
                         age_cat ~ "Respondent Age",
                         totalSUDs ~ "Number of Unique SUDs"),
            # Getting the mean, min and max for cont var instead of median
            statistic = list(all_continuous() ~ "{mean} ({min}, {max})")) %>%
  # save as gt object so it can be saved using gtsave
  as_gt()

#visualize output
nsduh_samp_stats

# save the summary table 
gtsave(nsduh_samp_stats, 
       filename = "nsduh_samp_stats.png")


#################################################################################
# RESEARCH QUESTION 1
#################################################################################

# 3. PERFORM REGRESSION ANALYSIS ON GENERATED DATAFRAMES AND GENERATE FIGURES

# REGRESSION ANALYSIS OF NSDUH DATAFRAME
mult_regress(data = nsduh_for_mr,
             outcomes = "any_treat",
             demos = c("race_eth", "age_cat", "female", "metro_lvl",
                       "inc_lvl", "pov_lvl"),
             deps = c("alc_age", "totalSUDs"))



################################################################################
# RESEARCH QUESTION 2
################################################################################

# 4. ADDITIONAL CLEANING AND PREPPING DATA FOR DATA GENERATION 
# (from data_cleaning.R) builds on preliminary cleaning from step 1

# making new vars within dataset
nsduh <- nsduh %>%
  # making binary vars of categorical vars
  
  # income levels
  mutate(inc_less_20k = ifelse(inc_lvl == 1, 1, 0)) %>%
  mutate(inc_20k_49k = ifelse(inc_lvl == 2, 1, 0)) %>%
  mutate(inc_50k_74k = ifelse(inc_lvl == 3, 1, 0)) %>%
  mutate(inc_75k_or_more = ifelse(inc_lvl == 4, 1, 0)) %>%
  
  # race and ethnicity
  mutate(white_nh = ifelse(race_eth == 1, 1, 0)) %>%
  mutate(black_nh = ifelse(race_eth == 2, 1, 0)) %>%
  mutate(native_nh = ifelse(race_eth == 3, 1, 0)) %>%
  mutate(nat_hipi_nh = ifelse(race_eth == 4, 1, 0)) %>%
  mutate(asian_nh = ifelse(race_eth == 5, 1, 0)) %>%
  mutate(multi_nh = ifelse(race_eth == 6, 1, 0)) %>%
  mutate(hisp_lat = ifelse(race_eth == 7, 1, 0)) %>%
  
  # metro_levels
  mutate(lg_metro = ifelse(metro_lvl == 1, 1, 0)) %>%
  mutate(sm_metro = ifelse(metro_lvl == 2, 1, 0)) %>%
  mutate(no_metro = ifelse(metro_lvl == 3, 1, 0)) %>%
  
  # age categories
  mutate(age12_17 = ifelse(age_cat == 1, 1, 0)) %>%
  mutate(age18_25 = ifelse(age_cat == 2, 1, 0)) %>%
  mutate(age26_34 = ifelse(age_cat == 3, 1, 0)) %>%
  mutate(age35_49 = ifelse(age_cat == 4, 1, 0)) %>%
  mutate(age50_64 = ifelse(age_cat == 5, 1, 0)) %>%
  mutate(age64plus = ifelse(age_cat == 6, 1, 0)) %>%
  
  # TOTAL NUMBER OF SUDS
  # using rowSums to add all ones for each respondent
  # in given columns, selected with pick()
  mutate(totalSUDs = rowSums(pick(alcSUD, opiSUD, sed_trq_SUD, 
                                  stimSUD, psySUD, marjSUD ))) %>%
  
  # filtering rows where the person has a total SUD numb of 0
  # this is only about 38 people in my exploration, 
  # but it might mess with the results that we cant identify 
  # the specific SUD,
  filter(totalSUDs != 0) %>%
  # setting 991 values in first age of drinking to NA
  mutate(alc_age = na_if(alc_age, 991))


# in order for extract prob to work effectively in 
# in gen_data, it needs a corresponding column for all characteristics

# for ex: even if 'female' is coded as binary, there needs to be a column that
# signals 'male' because the conditional probability function (extract_prob)
# needs ALL "given" conditions to be either TRUE or FALSE
# if the additional columns cause issues, this can be used to save a separate 
# 'data' version of nsduh, however, we recommend keeping track of this file
# because gen_data will not work without it! 


# reverse coding vars for use in extract_prob
nsduh <- nsduh %>%
  # making reverse of poverty
  mutate(no_pov = ifelse(pov_lvl == 1, 0, 1)) %>%
  # making male category
  mutate(male = ifelse(female == 1, 0, 1)) %>%
  # making reverse of insurance coverage
  mutate(no_ins = ifelse(any_ins == 1, 0, 1)) %>%
  # making reverse of alcohol age
  mutate(alc_aft_18 = ifelse(alc_b4_18 == 1, 0, 1)) %>%
  # making reverse SUD vars
  # rev all drug SUDs
  mutate(no_drugSUD = ifelse(drugSUD == 1, 0, 1)) %>%
  # rev alc SUD
  mutate(no_alcSUD = ifelse(alcSUD == 1, 0, 1)) %>%
  # rev opioid SUD
  mutate(no_opiSUD = ifelse(opiSUD == 1, 0, 1)) %>%
  # rev psychological SUD
  mutate(no_psySUD = ifelse(psySUD == 1, 0, 1)) %>%
  # rev sedation tranq SUD
  mutate(no_sed_trq_SUD = ifelse(sed_trq_SUD == 1, 0, 1)) %>%
  # rev stimulent SUD
  mutate(no_stimSUD = ifelse(stimSUD == 1, 0, 1)) %>%
  # rev marijuana SUD
  mutate(no_marjSUD = ifelse(marjSUD == 1, 0, 1))



###############################################################################

# 5. GENERATING SAMPLE DATAFRAMES USING GEN_DATA FUNCTION

# PLEASE ALLOW ABOUT 30 MINUTES FOR DATA GENERATION

# this function is slow, and takes about a minute to generate 100 rows,
# so generating 2 1000 observation datasets will take about 20 minutes
# the sample size can be changed below for the sake of brevity if need be

# Assigning n (sample size/ num of observations to be generated)
n <- 1000

#######################################################
# 5A. NO TREATMENT DATASET

# generating 1000 row NO INTERVENTION dataset
no_interv_df <- gen_data(n = n,
                        data = nsduh,
                        intervention = FALSE)

    # CHECK OUTPUT (from gen_data_tests.R)
    head(no_interv_df)
    
    
    # BOTH THE FOLLOWING SHOULD BE TRUE
    
    # checking number of rows is same as the imputed n
    # should return TRUE
    nrow(no_interv_df) == n
    
    # checking all columns prompted are within output df
    # should be TRUE
    all(c("race_eth", "age_cat", "female", "metro_lvl",
          "inc_lvl", "pov_lvl", "any_ins", "alc_b4_18",
          "alc_age", "alcSUD", "drugSUD", "marjSUD", 
          "opiSUD", "psySUD", "sed_trq_SUD", "stimSUD",
          "totalSUDs", "any_treat") 
        %in% names(no_interv_df))
    
    
    # BOTH OF THE FOLLOWING SHOULD RETURN FALSE VALUES
    
    # checking if ANY NA values got saved to the dataframe
    # SHOULD BE FALSE
    any(is.na(no_interv_df))
    
    # checking if ANY columns are ALL zeros, while this is possible,
    # it is unlikely with 1000 rows
    # SHOULD RETURN FALSE
    any(sapply(no_interv_df, function(col) all(col == 0))) 
    
# Generated sample characteristics
genControl_samp_stats <- tbl_summary(no_interv_df, 
                               # sorting by treatment initiation
                               by = "any_treat",
                               # sorting categories by frequency rather than
                               # alpha order
                              sort = all_categorical(FALSE) ~ "frequency",
                               # making labels nicer looking
                               label = list(drugSUD ~ "Any Drug SUD",
                                            alcSUD ~ "Alcohol SUD",
                                            opiSUD ~ "Opioid SUD",
                                            psySUD ~ "Psychotheraputic SUD",
                                            sed_trq_SUD ~ "Sedative/ Tranquilizer SUD",
                                            stimSUD ~ "Stimulant SUD",
                                            marjSUD ~ "Marijuana SUD",
                                            inc_lvl ~ "Level of Income",
                                            pov_lvl ~ "In Poverty",
                                            female ~ "Female",
                                            race_eth ~ "Race/ Ethnicity",
                                            metro_lvl ~ "Urban Location",
                                            any_ins ~ "Any Insurance Coverage",
                                            alc_age ~ "Age at First Drink",
                                            alc_b4_18 ~ "First Drink Before 18",
                                            age_cat ~ "Respondent Age",
                                            totalSUDs ~ "Number of Unique SUDs"),
                               # Getting the mean, min and max for cont var instead of median
                               statistic = list(all_continuous() ~ "{mean} ({min}, {max})")) %>%
  # save as gt object so it can be saved using gtsave
  as_gt()

#visualize output
genControl_samp_stats

# save the summary table 
gtsave(genControl_samp_stats, 
       filename = "genControl_samp_stats.png")
    

    
############################################################
# 5B. INTERVENTION DATASET

# generating 1000 row intervention dataset
interv_df <- gen_data(n = n,
                         data = nsduh,
                         intervention = FALSE)


  # CHECK OUTPUT (from gen_data_tests.R)
  head(interv_df)
  
  
  # BOTH THE FOLLOWING SHOULD BE TRUE
  
  # checking number of rows is same as the imputed n
  # should return TRUE
  nrow(interv_df) == n
  
  # checking all columns prompted are within output df
  # should be TRUE
  all(c("race_eth", "age_cat", "female", "metro_lvl",
        "inc_lvl", "pov_lvl", "any_ins", "alc_b4_18",
        "alc_age", "alcSUD", "drugSUD", "marjSUD", 
        "opiSUD", "psySUD", "sed_trq_SUD", "stimSUD",
        "totalSUDs", "any_treat") 
      %in% names(interv_df))
  
  
  # BOTH OF THE FOLLOWING SHOULD RETURN FALSE VALUES
  
  # checking if ANY NA values got saved to the dataframe
  # SHOULD BE FALSE
  any(is.na(interv_df))
  
  # checking if ANY columns are ALL zeros, while this is possible,
  # it is unlikely with 1000 rows
  # SHOULD RETURN FALSE
  any(sapply(interv_df, function(col) all(col == 0))) 
  
# INTERVENTION SAMPLE CHARACTERISTICS
# looking at sample statistics
genInt_samp_stats <- tbl_summary(interv_df, 
                                     # sorting by treatment initiation
                                     by = "any_treat",
                                     # sorting categories by frequency rather than
                                     # alpha order
                                     sort = all_categorical(FALSE) ~ "frequency",
                                     # making labels nicer looking
                                     label = list(drugSUD ~ "Any Drug SUD",
                                                  alcSUD ~ "Alcohol SUD",
                                                  opiSUD ~ "Opioid SUD",
                                                  psySUD ~ "Psychotheraputic SUD",
                                                  sed_trq_SUD ~ "Sedative/ Tranquilizer SUD",
                                                  stimSUD ~ "Stimulant SUD",
                                                  marjSUD ~ "Marijuana SUD",
                                                  inc_lvl ~ "Level of Income",
                                                  pov_lvl ~ "In Poverty",
                                                  female ~ "Female",
                                                  race_eth ~ "Race/ Ethnicity",
                                                  metro_lvl ~ "Urban Location",
                                                  any_ins ~ "Any Insurance Coverage",
                                                  alc_age ~ "Age at First Drink",
                                                  alc_b4_18 ~ "First Drink Before 18",
                                                  age_cat ~ "Respondent Age",
                                                  totalSUDs ~ "Number of Unique SUDs"),
                                     # Getting the mean, min and max for cont var instead of median
                                     statistic = list(all_continuous() ~ "{mean} ({min}, {max})")) %>%
  # save as gt object so it can be saved using gtsave
  as_gt()

#visualize output
genInt_samp_stats

# save the summary table 
gtsave(genInt_samp_stats, 
       filename = "genInt_samp_stats.png")

################################################################################

# 6. SUMMARIZING AND ANALYZING DIFFERENCES BETWEEN CONTROL AND TREATMENT GROUPS
  
  # ggplot and gt table are saved within this function they are titled
  # "treat_cntrl_grph.png" (graph)
  # and "treat_cntrl_tbl.png" (summary table with p-values)
  
  # using sum_prob_res() to do this
  # extracting resulting graph
  sum_prob_res(control = no_interv_df,
               treatment = interv_df)$graph
  
  # extracting resulting table
  sum_prob_res(control = no_interv_df,
               treatment = interv_df)$tab
  
  






