
################################################################################
# TESTS FOR GEN_DATA()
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

# set seed for data generation !
set.seed(1560)


# This file contains tests, it is in 2 main sections with a data importation 
# stage between the two
# 1. Importing and cleaning dataset (pulled from data_cleaning.R)
# 2. Stopping and checking tests
# 3. Generating sample df with the function
# 4. Testing that the output is not strange in any way

# *tests should run without stopping! step 4 tests are more involved!
# * DATA GENERATION WILL TAKE A LITTLE TIME, IT MIGHT BE SLOW

################################################################################
# 1. TESTING STOPPING AND CHECKING CONDITIONS

# STOP AND WARNING CHECKS
# creating empty dataframe
toy_empty <- data.frame(var1 = as.character(),
                        var2 = as.character())

# creating a vector
toy_vect <- rep(c("a", "b", "c", "d"), 3)

# dataframe with wrong names
toy_wrong_name <- data.frame(var1 = rep(c("a", "b", "c", "d"), 3),
                     var2 = rep(c("1", "0", "1"), 4),
                     var3 = rep(c(1, 0, 1, 0), 3),
                     var4 = rep(c(TRUE, FALSE, FALSE), 4),
                     var5 = rep(c(TRUE, FALSE, FALSE), 4),
                     var6 = rep(c(1,2,3,4,5,6),2))

# zero df with correct names 
toy_right_names <- data.frame(race_eth = rep("0",5),
                       age_cat = 0, female = 0, metro_lvl = 0,
                       inc_lvl = 0, pov_lvl = 0, any_ins = 0, alc_b4_18 = 0,
                       alc_age = 0, alcSUD = 0, drugSUD = 0, marjSUD = 0, 
                       opiSUD = 0, psySUD = 0, sed_trq_SUD = 0, stimSUD = 0,
                       totalSUDs = 0, any_treat = 0, no_pov = 0, male = 0, 
                       no_ins = 0, alc_aft_18 = 0, no_drugSUD = 0,
                       no_alcSUD = 0, no_opiSUD = 0, no_psySUD = 0, 
                       no_sed_trq_SUD = 0, no_stimSUD = 0, no_marjSUD = 0)


# testing DATA arguments
# testing that empty df throws an error
expect_error(gen_data(data = toy_empty), 
             "data must have at least one row")

# testing that non df entry throws an errors
expect_error(gen_data(data = toy_vect), 
             "data must be a dataframe")

# testing that wrong col names will not work
expect_error(gen_data(data = toy_wrong_name),
             "data must contain cols all cols created in data_cleaning.R")

# testing that wrong n inputs wouldn't work
# non-numeric
expect_error(gen_data(data = toy_right_names,
                      n = "not number"),
             "n must be a positive integer")

# non whole number
expect_error(gen_data(data = toy_right_names,
                      n = 2.3),
             "n must be a positive integer")

# negative number
expect_error(gen_data(data = toy_right_names,
                      n = -2),
             "n must be a positive integer")
# multiple numbers
expect_error(gen_data(data = toy_right_names,
                      n = c(2, 3, 3)),
             "n must be a positive integer")

################################################################################

# 2. CLEANING NSDUH DATA 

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


# ADDITIONAL CLEANING FOR DATA GENERATION FUNCTIONS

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



################################################################################

# 3. GENERATE SAMPLE DF USING NSDUH DATA

## THIS WILL TAKE ABOUT A MINUTE OR A LITTLE MORE, THIS IS NORMAL

# designating n 
n <- 100

# generating 100 row df
test_gen <- gen_data(data = nsduh, n = n)

# generating 100 row intervention df
test_gen_int <- gen_data(data = nsduh, n = n,
                         intervention = TRUE)

################################################################################

# 4. TESTS ON OUTPUT OF NSDUH DATA
head(test_gen)


# BOTH THE FOLLOWING SHOULD BE TRUE

# checking number of rows is same as the imputed n
# should return TRUE
nrow(test_gen) == n

# checking all columns prompted are within output df
# should be TRUE
all(c("race_eth", "age_cat", "female", "metro_lvl",
      "inc_lvl", "pov_lvl", "any_ins", "alc_b4_18",
      "alc_age", "alcSUD", "drugSUD", "marjSUD", 
      "opiSUD", "psySUD", "sed_trq_SUD", "stimSUD",
      "totalSUDs", "any_treat") 
      %in% names(test_gen))


# ALL OF THE FOLLOWING SHOULD RETURN FALSE VALUES

# checking if ANY NA values got saved to the dataframe
# SHOULD BE FALSE
any(is.na(test_gen))

# checking if ANY columns are ALL zeros, while this is possible,
# it is unlikely with 100 rows
# SHOULD RETURN FALSE
any(sapply(test_gen, function(col) all(col == 0))) 

# checking if ANY rows are exact DUPLICATES
# not impossible, but not likely with 100 rows
# should return FALSE
any(duplicated(test_gen))

# if the above test returns TRUE, uncomment the following
# it will return a TRUE FALSE list so you can identify any rows
# if more than 5 TRUEs appear, might be worth inspecting 
# the dataset more thoroughly
# duplicated(test_gen)


# CHECK INTERVENTION DF
# BOTH THE FOLLOWING SHOULD BE TRUE

# checking number of rows is same as the imputed n
# should return TRUE
nrow(test_gen_int) == n

# checking all columns prompted are within output df
# should be TRUE
all(c("race_eth", "age_cat", "female", "metro_lvl",
      "inc_lvl", "pov_lvl", "any_ins", "alc_b4_18",
      "alc_age", "alcSUD", "drugSUD", "marjSUD", 
      "opiSUD", "psySUD", "sed_trq_SUD", "stimSUD",
      "totalSUDs", "any_treat") 
    %in% names(test_gen_int))


# ALL OF THE FOLLOWING SHOULD RETURN FALSE VALUES

# checking if ANY NA values got saved to the dataframe
# SHOULD BE FALSE
any(is.na(test_gen_int))

# checking if ANY columns are ALL zeros, while this is possible,
# it is unlikely with 100 rows
# SHOULD RETURN FALSE
any(sapply(test_gen_int, function(col) all(col == 0))) 

# checking if ANY rows are exact DUPLICATES
# not impossible, but not likely with 100 rows
# should return FALSE
any(duplicated(test_gen_int))

# if the above test returns TRUE, uncomment the following
# it will return a TRUE FALSE list so you can identify any rows
# if more than 5 TRUEs appear, might be worth inspecting 
# the dataset more thoroughly
# duplicated(test_gen_int)


# CHECKING INTERVENTION APPEARS TO BE WORKING
# looks at prob of woman in poverty getting treatment
# intervention df should have higher probability!
# should be TRUE, not impossible to be false in an edge case
extract_prob(data = test_gen,
             cond = any_treat,
             given = c(female, 
                       pov_lvl)) < extract_prob(data = test_gen_int,
                                                        cond = any_treat,
                                                        given = c(female, 
                                                                  pov_lvl))












