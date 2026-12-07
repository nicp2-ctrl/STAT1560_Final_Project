
################################################################################
# CREATING NECESSARY FUNCTIONS FOR PROJECT
################################################################################

# 1. EXTRACTING PROBABILITIES OF BINARY VARIABLES GIVEN CERTAIN CONDITIONS

## i need to add tests and stopping conditions to this, and i will soon!

#' Extracting Conditional Probabilites of Binary Outcome Variables
#' 
#' @description This function extracts the probabilty that an event 
#' will occur "given" certain conditions takes in a dataframe ("data"), 
#' a binary outcome variable ("cond"), and, optionally one or more 
#' variables on which the odds of the outcome variable will be 
#' predicated on ("given"). It will return either a single probabilty 
#' or a dataframe containing probabilties if the given variable(s) 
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
#' @param cond_true Indicates if we are looking for the probabilty
#' of `cond` being TRUE, corresponds to 1 in a binary var. 
#' Default is TRUE. If `cond_true == FALSE` the probabilty of
#' `cond == 0` will be calculated.
#' @param given_true Indicates if we are looking for the prob
#' of `cond` given that `given` is TRUE. Default is TRUE. If 
#' `given` is multiple variables, the probability extracted will 
#' be based on if all of them are TRUE. `given_true == FALSE` 
#' would find the probability of `cond` given every single 
#' conditional variable is NOT true.
#' 
#' @return Either a single number probabilty of `cond` given any 
#' conditional variables (if `categorical == FALSE`, the default) 
#' or a dataframe of probabilties (if `categorical == TRUE`).
# testing a potential function
extract_prob <- function(data, 
                         cond, 
                         given = NULL, 
                         categorical = FALSE,
                         cond_true = TRUE,
                         given_true = TRUE) {
  # if the "given" variables are not categorical, proceed
  if (categorical == FALSE) {
    # if there are no "given" variables assigned
    if (missing(given)) {
      # if we want to know the probability of the condition being TRUE
      if (cond_true == TRUE) {
        # assign result of pipeline to local prob object
        prob <- data %>%
          # get the mean of the binary condition, essentially
          # resulting in a proportion of times the outcome is TRUE
          # save this in a column called "prob"
          summarize(prob = mean({{ cond }}, na.rm = TRUE)) %>%
          # pull the probability we just generated
          pull(prob)
        # if we want to know the probability of the condition being FALSE
      } else if (cond_true == FALSE) {
        prob <- data %>%
          # get the mean of the binary condition, and subtract it from 1
          # essentially reversing the process we did prior and 
          # resulting in a proportion of times the outcome is FALSE
          # save this in a column called "prob"
          summarize(prob = 1- (mean({{ cond }}, na.rm = TRUE))) %>%
          # pull the prob column (should only be one value)
          pull(prob)
      }
    } 
    # if there ARE "given" variables assigned
    else if (!missing(given)) {
      # if we want to know the probability of the condition being TRUE
      if (cond_true == TRUE) {
        # if we want to know the probability of the 
        # "given" var(s) being TRUE
        if (given_true == TRUE) {
          # assign result of pipeline to local prob object
          prob <- data %>%
            # group by the given vars
            # {{ }} tells R to look at the var(s) assigned to given 
            # rather than for a column named given
            group_by(across({{ given }})) %>%
            # get the mean of the binary condition, essentially
            # resulting in a proportion of times the outcome is TRUE
            summarize(prob = mean({{ cond }}, na.rm = TRUE), 
                      .groups = "drop") %>%
            # filter all given var columns so that they only contain 1
            # thus only when all given vars are TRUE
            filter(if_all({{ given }}, function(x) x == 1)) %>%
            # pull the probability
            pull(prob)
          # if we want to know the probability of the 
          # "given" var(s) being FALSE
        } else if (given_true == FALSE) {
          # assign result of pipeline to local prob object
          prob <- data %>%
            # group by the given vars
            group_by(across({{ given }})) %>%
            # get the mean of the binary condition
            summarize(prob = mean({{ cond }}, na.rm = TRUE), 
                      .groups = "drop") %>%
            # filter all given var columns so that they only contain 0
            # thus only when all given vars are FALSE
            filter(if_all({{ given }}, function(x) x == 0)) %>%
            # pull the probability
            pull(prob)
          
        } 
        # if we want to know the probability of the condition being FALSE
      } else if (cond_true == FALSE) {
        # if we want to know the probability of the 
        # "given" var(s) being TRUE
        if (given_true == TRUE) {
          # assign result of pipeline to local prob object
          prob <- data %>%
            # group by the given vars
            group_by(across({{ given }})) %>%
            # get the mean of the binary condition, and subtract it from 1
            # resulting in a proportion of times the outcome is FALSE
            summarize(prob = 1- (mean({{ cond }}, na.rm = TRUE)), 
                      .groups = "drop") %>%
            # filter all given var columns so that they only contain 1
            # thus only when all given vars are TRUE
            filter(if_all({{ given }}, function(x) x == 1)) %>%
            # pull the probability
            pull(prob)
        } 
        # if we want to know the probability of the 
        # "given" var(s) being FALSE
        else if (given_true == FALSE) {
          # assign result of pipeline to local prob object
          prob <- data %>%
            # group by the given vars
            group_by(across({{ given }})) %>%
            # get the mean of the binary condition, and subtract it from 1
            # resulting in a proportion of times the outcome is FALSE
            summarize(prob = 1- (mean({{ cond }}, na.rm = TRUE)), 
                      .groups = "drop") %>%
            # filter all given var columns so that they only contain 0
            # thus only when all given vars are FALSE
            filter(if_all({{ given }}, function(x) x == 0)) %>%
            # pull the probability
            pull(prob)
        }
      }
    }
    # return the probability (single number) after any of 
    # the above operations so long as conditional == FALSE
    return(prob)
  }
  # if categorical == TRUE perform the following 
  # this will return a df of the probabilities rather than 
  # one single number, and given == TRUE will not be taken
  # into account bc a categorical given var would not have 
  # a TRUE option
  else if (categorical == TRUE) {
    # if given arg was used (should be, as the categorical arg 
    # only applies to the "given" conditions)
    if (!missing(given)) {
      # if we are interested in the prob of "cond" being TRUE
      if (cond_true == TRUE) {
        # assigns results of pipeline to a local prob_df obj
        prob_df <- data %>%
          # group by given var(s)
          group_by(across({{ given }})) %>%
          # get the mean of the binary condition
          summarize(prob = mean({{ cond }}, na.rm = TRUE), 
                    .groups = "drop")
      }
      # if we are interested in the prob of "cond" being FALSE
      else if (cond_true == FALSE) {
        # assigns results of pipeline to a local prob_df obj
        prob_df <- data %>%
          # group by given var(s)
          group_by(across({{ given }})) %>%
          # get the mean of the binary condition, and subtract it from 1
          # resulting in a proportion of times the outcome is FALSE
          summarize(prob = 1- (mean({{ cond }}, na.rm = TRUE)), 
                    .groups = "drop")
      }
    }
    return(prob_df)
  }
}