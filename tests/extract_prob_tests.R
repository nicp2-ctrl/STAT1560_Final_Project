
################################################################################
# TESTS FOR EXTRACT_PROB()
################################################################################

# SOURCING FUNCTIONS FROM FUNCTIONS REPO
source("https://raw.githubusercontent.com/nicp2-ctrl/STAT1560_Final_Project/refs/heads/main/proj_functions.R")

# IMPORTING AND CLEANING DATA TO RUN TESTS
################################################################################
# load in data (just change the directory!)
load("~/Downloads/Brown 26-27/STAT1560/final_proj/NSDUH_2025.Rdata")

# load in packages
library(tidyverse)
library(dplyr)
library(testthat)


# This file contains tests, it is in 2 main sections with a data importation 
# stage between the two
# 1. Stopping and checking tests
# 2. Importing and cleaning dataset (pulled from data_cleaning.R)
# 3. Testing that results from dataset using our function are the same as 
# a more manual calculation using a dplyr pipeline

# *tests should run without stopping or producing any output!*

################################################################################
# 1. TESTING STOPPING AND CHECKING CONDITIONS

# STOP AND WARNING CHECKS
# creating empty dataframe
toy_empty <- data.frame(var1 = as.character(),
                        var2 = as.character())

# creating a vector
toy_vect <- rep(c("a", "b", "c", "d"), 3)

# mixed dataframe
toy_df <- data.frame(var1 = rep(c("a", "b", "c", "d"), 3),
                     var2 = rep(c("1", "0", "1"), 4),
                     var3 = rep(c(1, 0, 1, 0), 3),
                     var4 = rep(c(TRUE, FALSE, FALSE), 4),
                     var5 = NA,
                     var6 = rep(c(1,2,3,4,5,6),2))

# testing DATA arguments
# testing that empty df throws an error
expect_error(extract_prob(data = toy_empty,
                          cond = var1), 
             "data must have at least one row")

# testing that non df entry throws an errors
expect_error(extract_prob(data = toy_vect,
                          cond = var1), 
             "data must be a dataframe")

# testing COND arguments
# testing binary is needed (col type)
expect_error(extract_prob(data = toy_df,
                          cond = var2), 
             "'cond' must be binary (0/1 or TRUE/FALSE)",
             # attempting to avoid an error w/ parentheses
             fixed = TRUE)

# testing no all NA cols
expect_error(extract_prob(data = toy_df,
                          cond = var5), 
             "'cond' columns must not be empty or all NA")

# testing GIVEN arguments (where categorical == FALSE)
# testing NA cols
expect_error(extract_prob(data = toy_df,
                          cond = var3,
                          given = var5), 
             "'given' columns must not be empty or all NA")

# testing for binary
expect_error(extract_prob(data = toy_df,
                          cond = var3,
                          given = var2), 
             "while categorical == FALSE, 'given' must be binary (0/1 or TRUE/FALSE)",
             # attempting to avoid an error w/ parentheses
             fixed = TRUE)

# testing for OTHER ARGS
# checking that 'categorical' needs 'given' to be used
expect_error(extract_prob(data = toy_df,
                          cond = var3,
                          categorical = TRUE),
             "categorical == TRUE needs 'given' columns")

# checking that a warning is thrown when 
# given_true is deliberately changed
expect_warning(extract_prob(data = toy_df,
                            cond = var3,
                            given = var4,
                            categorical = TRUE,
                            given_true = FALSE),
               "while categorical == TRUE, given_true will not change output")

################################################################################

# 2. IMPORTING AND CLEANING NSDUH DATA 
# (PARTIAL CLEANING, JUST ENOUGH TO CHECK THE FUNCTION)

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
         UD5TRQSDANY, UD5PSYANY, SUTRTOSVPY3, INCOME, POVERTY3, 
         IRSEX, NEWRACE2, COUTYP6 , IRINSUR4 , IRALCAGE , 
         FUALC18 , CATAG6 , IRPYUD5MRJ) %>%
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
  mutate(hisp_nh = ifelse(race_eth == 7, 1, 0)) %>%
  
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
  filter(totalSUDs != 0)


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

#END OF DATA CLEANING
################################################################################

# 3. TESTING FOR EQUAL RESULTS
# checking results of function

# testing most basic conditions
# manually
prob_trt <- nsduh %>%
  summarize(prob_treat = mean(any_treat)) %>%
  pull(prob_treat)


# comparing
expect_equal(prob_trt, extract_prob(data = nsduh,
                                    cond = any_treat))

# prob if cond == FALSE no given
prob_notrt <- nsduh %>%
  summarize(prob_treat = 1- (mean(any_treat))) %>%
  pull(prob_treat)


# comparing
expect_equal(prob_notrt, extract_prob(data = nsduh,
                                      cond = any_treat,
                                      cond_true = FALSE))

#testing with one given condition
prob_trt_alc <- nsduh %>%
  group_by(alcSUD) %>%
  summarize(prob_treat = mean(any_treat), .groups = "drop")  %>%
  filter(alcSUD == 1) %>%
  pull(prob_treat)


#checking 
expect_equal(prob_trt_alc, extract_prob(data = nsduh, 
                                        cond = any_treat, 
                                        given = c(alcSUD)))

# testing with one given condition where 
# given_true and cond_true both == FALSE
# manually 
prob_notrt_alc <- nsduh %>%
  group_by(alcSUD) %>%
  summarize(prob_treat = 1- (mean(any_treat)), 
            .groups = "drop")  %>%
  filter(alcSUD == 0) %>%
  pull(prob_treat)



#checking 
expect_equal(prob_notrt_alc, extract_prob(data = nsduh, 
                                          cond = any_treat, 
                                          given = c(alcSUD),
                                          given_true = FALSE,
                                          cond_true = FALSE))



# testing conditional probability methods
# prob based on two binary conditional vars
prob_trt_alcW <- nsduh %>%
  group_by(alcSUD, white_nh) %>%
  summarize(prob_treat = mean(any_treat), .groups = "drop")  %>%
  filter(alcSUD == 1, white_nh == 1) %>%
  pull(prob_treat)

# checking 
expect_equal(prob_trt_alcW, extract_prob(data = nsduh, 
                                          cond = any_treat, 
                                          given = c(alcSUD, white_nh),
                                          given_true = TRUE,
                                          cond_true = TRUE))


# prob if cond == FALSE no given
prob_notrt <- nsduh %>%
  summarize(prob_treat = 1- (mean(any_treat))) %>%
  pull(prob_treat)

# checking 
expect_equal(prob_notrt, extract_prob(data = nsduh, 
                                         cond = any_treat,
                                         given_true = TRUE,
                                         cond_true = FALSE))


# testing with a categorical conditional var 
prob_trt_race <- nsduh %>%
  group_by(race_eth) %>%
  summarize(prob = mean(any_treat), .groups = "drop")


#checking 
expect_equal(prob_trt_race, extract_prob(data = nsduh, 
                                         cond = any_treat, 
                                         given = race_eth,
                                         categorical = TRUE))



