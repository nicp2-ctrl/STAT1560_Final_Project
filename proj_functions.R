
################################################################################
# CREATING NECESSARY FUNCTIONS FOR PROJECT
################################################################################

# 1. EXTRACTING PROBABILITIES OF BINARY VARIABLES GIVEN CERTAIN CONDITIONS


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
                         check = TRUE) {
  
  # CHECKING CHECK ARGUMENT 
  # for when this is used in our argument 
  # all these conditions dont have to be checked everytime
  if (check == TRUE) {
    # STOPPING CONDITIONS
    
    # DATA CHECKS
    # checking if data is dataframe
    if (!is.data.frame(data)) {
      stop("data must be a dataframe")
    }
    
    #checking data has at least 1 row
    if (nrow(data) < 1) {
      stop("data must have at least one row")
    }
    
    # COND CHECKS
    # assigning col to a local obj to check
    # bc character strings arent being passed, a few extra steps
    # have to be taken here
    
    cond_df <- data %>% pull({{ cond }})
    # also serves to check if cols are included in data
    
    # check that this isnt a character vect
    if(!(is.numeric(cond_df) || is.logical(cond_df))) {
      stop("'cond' must be binary (0/1 or TRUE/FALSE)")
    }
    
    # saving unique values to an object to do checks
    cond_vals <- na.omit(unique(cond_df))
    
    # check for all NA cols
    if (length(cond_vals) <= 0) {
      stop("'cond' columns must not be empty or all NA")
    }
    
    # check values
    if (any(!(cond_vals %in% c(0,1)))) {
      stop("'cond' must be binary (0/1 or TRUE/FALSE)")
    }
    
    # GIVEN CHECKS WHEN GIVEN IS PROVIDED
    
    if (!missing(given)) {
      # check that cols are in data and extract them
      given_df <- data %>% select({{ given }}) 
      
      # if categorical == FALSE
      if (categorical == FALSE) {
        # check that cols are binary and non character
        given_chk <- sapply(given_df, function(cols) {
          # create vector for all non-NA values 
          given_vals <- na.omit(unique(cols))
          # check that it is not an empty or all NA col
          if (length(given_vals) <= 0) {
            stop("'given' columns must not be empty or all NA")
          }
          # check if cols are numeric
          (is.numeric(cols) || is.logical(cols)) &&
            # check all values are 0 or 1
            all(given_vals %in% c(0,1))
        })
        
        
        # checks if everything is TRUE after sapply function
        if (!(all(given_chk))) {
          stop("while categorical == FALSE, 'given' must be binary (0/1 or TRUE/FALSE)")
        }
      }
    }
    
    
    # OTHER ARGUMENT CHECKS
    # preventing categorical from being called when there is no
    # 'given' vars
    if (missing(given) && categorical == TRUE) {
      stop("categorical == TRUE needs 'given' columns")
    }
    
    # warning that changing 'given_true' when using a categorical 
    # variable will not do anything 
    if (categorical == TRUE && given_true == FALSE) {
      warning("while categorical == TRUE, given_true will not change output")
    }
  }
  
  # MAIN BODY OF FUNCTION
  
  # CATEGORICAL == FALSE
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
          # select columns/ vars of interest
          given_cols <- data %>% select({{ given }})
          # pull all the values from the given column
          cond_col <- data %>% pull({{ cond }})
          
          # go row by row to check how many of the columns 
          # equal 1 in each obs and add them together, (i.e, if person x
          # had 1 for all 3 selected columns, it would return a
          # 3 for that row total, and if it is equal to the num
          # of colmuns we subsetted earier, it keeps them, meaning
          # the value for all vars of interest is 1)
          keep_rows <- rowSums(given_cols == 1, 
                               na.rm = TRUE) == ncol(given_cols)
          # get the mean of cond col when all conditions are TRUE
          # results in prob of cond when all given vars are TRUE &
          # assign result of pipeline to local prob object
          prob <- mean(cond_col[keep_rows], na.rm = TRUE)
          
          # if we want to know the probability of the 
          # "given" var(s) being FALSE
        } else if (given_true == FALSE) {
          # select columns/ vars of interest
          given_cols <- data %>% select({{ given }})
          # pull all the values from the given column
          cond_col <- data %>% pull({{ cond }})
          
          # go row by row to check how many of the columns 
          # equal 0 in each obs and add them together, (i.e, if person x
          # had 0 for all 3 selected columns, it would return a
          # 0 for that row total, and if it is equal to the num
          # of colmuns we subsetted earier, it keeps them, meaning
          # the value for all vars of interest is 0)
          # keeps rows where all givens are FALSE
          keep_rows <- rowSums(given_cols == 0, 
                               na.rm = TRUE) == ncol(given_cols)
          # get the mean of cond col when all conditions are FALSE
          # results in prob of cond when all given vars are FALSE
          # and assign result of pipeline to local prob object
          prob <- mean(cond_col[keep_rows], na.rm = TRUE)
          
        } 
        # if we want to know the probability of the condition being FALSE
      } else if (cond_true == FALSE) {
        # if we want to know the probability of the 
        # "given" var(s) being TRUE
        if (given_true == TRUE) {
          # select columns/ vars of interest
          given_cols <- data %>% select({{ given }})
          # pull all the values from the given column
          cond_col <- data %>% pull({{ cond }})
          
          # keeps rows where all givens are TRUE
          keep_rows <- rowSums(given_cols == 1, 
                               na.rm = TRUE) == ncol(given_cols)
          # get the mean of cond col when all conditions are TRUE
          # and subtract it from 1 to get inverse prob
          # results in prob of cond when all given vars are TRUE
          # assign result of pipeline to local prob object
          prob <- 1- mean(cond_col[keep_rows], na.rm = TRUE)
        } 
        # if we want to know the probability of the 
        # "given" var(s) being FALSE
        else if (given_true == FALSE) {
          # select columns/ vars of interest
          given_cols <- data %>% select({{ given }})
          # pull all the values from the given column
          cond_col <- data %>% pull({{ cond }})
          
          # keeps rows where all givens are FALSE
          keep_rows <- rowSums(given_cols == 0, 
                               na.rm = TRUE) == ncol(given_cols)
          # get the mean of cond col when all conditions are FALSE
          # and subtract it from 1 to get inverse prob
          # results in prob of no cond when all given vars are FALSE
          # assign result of pipeline to local prob object
          prob <- 1- mean(cond_col[keep_rows], na.rm = TRUE)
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


# 2. APPLYING HIERARCHAL MULTIPLE REGRESSION


#' Applying Hierarchical Multiple Regression and Creating Tables + Figures
#' 
#' @description Given 
#' 
#' @param data A dataframe containing the variables of interest.
#' @param outcomes one or multiple columns within data to be used as the independent
#' variable. If specifying multiple outcome variables, regressions will be run
#' independently per each independent variable.
#' @param demos one or multiple columns within data to be used as demographics.
#' @param deps one or multiple columns within data to be used as dependent variables.
#' 
#' @return regression table and a list of figures for each specified independent variable.

mult_regress <- function(data, outcomes, demos, deps){
  
  figs <- list()
  regtable <- data.frame()
  
  for(i in length(outcomes)){
    # Step 1: Baseline model with demographics only
    step1 <- lmCor(outcomes[i] ~ demos, data = data, std = TRUE)
    
    # Step 2: Full model adding the new predictor block
    step2 <- lmCor(outcomes[i] ~ demos + deps, data = data, std = TRUE)
    
    # View results (includes standardized betas, R2, and path diagrams)
    print(step1)
    print(step2)
    
    # Calculate change in R-squared
    r2_change <- step2$R2 - step1$R2
    print(r2_change)
  }
 
  
  return(regtable, figs)
}




