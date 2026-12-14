
################################################################################
# TESTS FOR SUM_PROB_RES() FUNCTION
################################################################################

# SOURCING FUNCTIONS FROM FUNCTIONS REPO
source("https://raw.githubusercontent.com/nicp2-ctrl/STAT1560_Final_Project/refs/heads/main/proj_functions.R")

################################################################################

# load in packages
library(tidyverse)
library(dplyr)
library(testthat)
library(ggplot2)
library(gt)
library(gtsummary)
library(gtable)
library(broom)
library(broom.helpers)

# this file contains tests for sum_prob_res and is structured as follows
# 1. Input check tests
# 2. Creation of basic sample DF to check outputs
# 3. Checking outputs look right!

################################################################################

# 1. INPUT CHECK TESTS
# these should run without stopping or output!

# STOP CHECKS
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
toy_right_names <- data.frame(female = rep(0,10), 
                              pov_lvl = 0, 
                              any_treat = 0)

# testing DATA arguments
# testing that empty df throws an error
expect_error(sum_prob_res(control = toy_empty,
                          treatment = toy_right_names), 
             "'control' and 'treatment' must have at least one row")

# testing that non df entry throws an errors
expect_error(sum_prob_res(control = toy_right_names,
                          treatment = toy_vect), 
             "'control' and 'treatment' must be a dataframes")

# testing that wrong col names will not work
expect_error(sum_prob_res(control = toy_right_names,
                          treatment = toy_wrong_name),
             "'control' and 'treatment' must contain cols 'female', 'pov_lvl', 'any_treat'")


################################################################################

# 2. CREATION OF BASIC DF TO TEST OUTPUT

# creating a control df with 50% overall treatment initiation
test_cntrl <- data.frame(female = rep(c(1,0,0,1,0), 4), 
                            pov_lvl = rep(c(1,0),10), 
                            any_treat = rep(c(0,1),10))

# creating a treatment df with 90% overall treatment initiation
test_treat <- data.frame(female = rep(c(0,1),10), 
                         pov_lvl = rep(c(1,0,0,1,0), 4), 
                         any_treat = c(rep(1,18), rep(0, 2)))


################################################################################

# 3. CHECKING OUTPUT USING TEST DFS

# should show 50% and 90% overall for both outputs!

# should have 3 of 4 values be significant in the table

sum_prob_res(control = test_cntrl,
             treatment = test_treat)$graph

sum_prob_res(control = test_cntrl,
             treatment = test_treat)$tab









