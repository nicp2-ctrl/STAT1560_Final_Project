
################################################################################
# CREATING NECESSARY FUNCTIONS FOR PROJECT
################################################################################

#####################
# RQ 1 FUNCTIONS- JAC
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

mult_regress <- function(data, outcomes, demos, deps) {
  
  #establish holding variables
  figs <- list()
  regtable <- data.frame()
  df <- data
  
  #collapse demographics into a single "demo1 + demo2 + demo 3 + ..." string
  demo_str <- paste(demos, collapse = " + ")
  
  #iterate through each independent and dependent variable to analyze each
  for (outcome in outcomes) {
    for (dep in deps) {
      
      #set up formulas to pass to models
      f1 <- as.formula(paste(outcome, "~", demo_str))
      f2 <- as.formula(paste(outcome, "~", demo_str, "+", dep))
      
      # Step 1: Baseline model with demographics only
      step1 <- do.call("lmCor", list(y = f1, data = quote(df), std = TRUE))
      
      # Step 2: Full model adding the new predictor
      step2 <- do.call("lmCor", list(y = f2, data = quote(df), std = TRUE))
      
      #extract stats for the added predictor
      r2_change <- step2$R2 - step1$R2
      beta   <- step2$coefficients[dep, outcome]
      se     <- step2$se[dep, outcome]
      t_val  <- step2$t[dep, outcome]
      p_val  <- step2$Probability[dep, outcome]
      
      #combine into one row
      row_res <- data.frame(
        Outcome = outcome,
        Predictor = dep,
        Beta = round(beta, 3),
        SE = round(se, 3),
        t_value = round(t_val, 3),
        p_value = round(p_val, 4),
        Step1_R2 = round(step1$R2[outcome], 3),
        Step2_R2 = round(step2$R2[outcome], 3),
        R2_Change = round(r2_change[outcome], 3),
        stringsAsFactors = FALSE
      )
      
      regtable <- rbind(regtable, row_res)
      
      
      figs[[length(figs) + 1]] <- ggplot(df, aes(x = .data[[dep]], y = .data[[outcome]])) +
        geom_smooth(method = "lm", formula = y ~ x, color = "#1f77b4", se = TRUE) +
        labs(title = paste0(outcome, " ~ ", dep, " (controlling for covariates)"),
             subtitle = paste0("Std. Beta = ", round(beta, 3), ", p = ", signif(p_val, 3),
                               ", Delta R2 = ", round(r2_change[outcome], 3)), x = paste0(dep),
             y = paste0(outcome)) + theme_minimal()
    }
  }
  
  return(list(regtable = regtable, figs = figs))
}

#################################################################################################

#########################
# RQ 2 FUNCTIONS- NICOLE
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
          # of columns we subsetted earlier, it keeps them, meaning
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
          # of columns we subsetted earlier, it keeps them, meaning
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

################################################################################

# 3. DATASET GENERATION

# I DO NOT RECOMMEND DOING MORE THAN 1000 ROWS, it is slow!
# try to do as few rows at a time as possible when possible, 
# 1000 rows take about 10 minutes to generate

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
gen_data <- function(n = 100, data, intervention = FALSE) {
  
  # ADD TEST FUNCTIONS
  
  # check that data is a dataframe
  if (!is.data.frame(data)) {
    stop("data must be a dataframe")
  }
  
  #checking input has at least 1 row
  if (nrow(data) < 1) {
    stop("data must have at least one row")
  }
  
  # checking correct columns are in data
  if (!all(c("race_eth", "age_cat", "female", "metro_lvl",
             "inc_lvl", "pov_lvl", "any_ins", "alc_b4_18",
             "alc_age", "alcSUD", "drugSUD", "marjSUD", 
             "opiSUD", "psySUD", "sed_trq_SUD", "stimSUD",
             "totalSUDs", "any_treat", "no_pov", "male", 
             "no_ins", "alc_aft_18", "no_drugSUD", "no_alcSUD",
             "no_opiSUD", "no_psySUD", "no_sed_trq_SUD", 
             "no_stimSUD", "no_marjSUD") 
           %in% names(data))) {
    stop("data must contain cols all cols created in data_cleaning.R")
  }
  
  # check that n is a single, positive whole number
  if (!is.numeric(n) || length(n) > 1 || (n %% 1 != 0)  
      || n <= 0) {
    stop("n must be a positive integer")
  }
  
  # name data nsduh to work inside exsisting extract_prob code
  nsduh <- data
  
  
  # SET UP EMPTY DF BASED ON N
  # USE SAME COL NAMES
  gen_data <- data.frame(race_eth = rep("0",n),
                         age_cat = "0",
                         female = 0,
                         metro_lvl = "0",
                         inc_lvl = "0",
                         pov_lvl = 0,
                         any_ins = 0,
                         alc_b4_18 = 0,
                         alc_age = 0,
                         alcSUD = 0,
                         drugSUD = 0,
                         marjSUD = 0,
                         opiSUD = 0,
                         psySUD = 0,
                         sed_trq_SUD = 0,
                         stimSUD = 0,
                         totalSUDs = 0,
                         any_treat = 0)
  
  
  # PRE-LOOP CALCULATIONS
  # RACE 
  # saving the names of the categories so they can 
  # be used for the outcome names of the dice roll
  race_cats <- names(prop.table(table(nsduh$race_eth)))
  # saving probabilities corresponding to each race/ ethnicity
  # to be used as the probability for each outcome
  race_probs <- as.numeric(prop.table(table(nsduh$race_eth)))
  
  # AGE
  # saving the names of the categories so they can 
  # be used for the outcome names of the dice roll
  age_cats <- names(prop.table(table(nsduh$age_cat)))
  # saving probabilities corresponding to each age group
  # to be used as the probability for each outcome
  age_probs <- as.numeric(prop.table(table(nsduh$age_cat)))
  
  # GENDER 
  # weighted coin flip for gender
  # extracting the probability of being female 
  # and saving it as obj
  prob_fem <- extract_prob(data = nsduh,
                           cond = female)
  
  # AGE AT FIRST DRiNK
  # generate age first drank alcohol
  # distribution looks normally shapped
  mean_alc_age<- mean(nsduh$alc_age, na.rm = TRUE)
  sd_alc_age <- sd(nsduh$alc_age, na.rm = TRUE)
  
  # PULLING OVERALL PROBS 
  # for cases when specific probability cannot be calculated using 
  # our original dataset
  over_sm_met_prob <- extract_prob(data = nsduh, check = FALSE,
                                   cond = sm_metro)
  over_lg_met_prob <- extract_prob(data = nsduh, check = FALSE,
                                   cond = lg_metro)
  over_no_met_prob <- extract_prob(data = nsduh, check = FALSE,
                                   cond = no_metro)
  over_pov_lvl_prob <- extract_prob(data = nsduh, check = FALSE,
                                    cond = pov_lvl)
  over_inc_lvl1_prob <- extract_prob(data = nsduh, check = FALSE,
                                     cond = inc_less_20k)
  over_inc_lvl2_prob <- extract_prob(data = nsduh, check = FALSE,
                                     cond = inc_20k_49k)
  over_inc_lvl3_prob <- extract_prob(data = nsduh, check = FALSE,
                                     cond = inc_50k_74k)
  over_inc_lvl4_prob <- extract_prob(data = nsduh, check = FALSE,
                                     cond = inc_75k_or_more)
  over_ins_prob <- extract_prob(data = nsduh, check = FALSE,
                                cond = any_ins)
  over_alcSUD_prob <- extract_prob(data = nsduh, check = FALSE,
                                   cond = alcSUD)
  over_drugSUD_prob <- extract_prob(data = nsduh, check = FALSE,
                                    cond = drugSUD)
  over_marjSUD_prob <- extract_prob(data = nsduh, check = FALSE,
                                    cond = marjSUD)
  over_opiSUD_prob <- extract_prob(data = nsduh, check = FALSE,
                                   cond = opiSUD) 
  over_stimSUD_prob <- extract_prob(data = nsduh, check = FALSE,
                                    cond = stimSUD)
  over_sed_trq_SUD_prob <- extract_prob(data = nsduh, check = FALSE,
                                        cond = sed_trq_SUD)
  over_psySUD_prob <- extract_prob(data = nsduh, check = FALSE,
                                   cond = psySUD)
  over_treat_prob <- extract_prob(data = nsduh, check = FALSE,
                                  cond = any_treat)
  
  # Treatment liklihood improvement assignment
  # based on Morgenstern et al. (2006)
  # treated group intitiated treatment 16.11% more often
  # than control group
  treat_imp_prob <- 0.1611
  
  
  
  for (i in 1:nrow(gen_data)) {
    
    # LAYER 1:
    # DEMOGRAPHICS
    # "weighted dice roll" for categorical demo vars
    
    # RACE
    
    # generating 1 random value based on probability distribution
    race_res <-  sample(race_cats, size = 1, replace = TRUE, prob = race_probs)
    
    # saving race_res to dataframe
    gen_data$race_eth[i] <- race_res
    
    # once we get this value, use case_when to change it into a col name
    # that can be easily extracted in extract_prob
    race <- case_when(race_res == "NH White" ~ "white_nh",
                      race_res == "NH Black" ~ "black_nh",
                      race_res == "NH Native Am" ~ "native_nh",
                      race_res == "NH Native HI or PI" ~ "nat_hipi_nh",
                      race_res == "NH Asian" ~ "asian_nh",
                      race_res == "NH Multi" ~ "multi_nh",
                      race_res == "Hispanic" ~ "hisp_lat")
    
    # AGE
    
    # generating 1 random value based on probability distribution
    age_res <- sample(age_cats, size = 1, replace = TRUE, prob = age_probs)
    
    # saving age_res to dataframe
    gen_data$age_cat[i] <- age_res
    
    # once we get this value, use case_when to change it into a col name
    # that can be easily extracted in extract_prob
    age <- case_when(age_res == "12-17 Years Old" ~ "age12_17",
                     age_res == "18-25 Years Old" ~ "age18_25",
                     age_res == "26-34 Years Old" ~ "age26_34",
                     age_res == "35-49 Years Old" ~ "age35_49",
                     age_res == "50-64 Years Old" ~ "age50_64",
                     age_res == "65 or Older" ~ "age64plus")
    
    # GENDER 
    # weighted coin flip for gender
    
    # random 0 or zero outcome based on the prob we put in
    fem_res <- rbinom(1, 1, prob_fem)
    
    # saving gender as col name for extract_prob
    gender <- ifelse(fem_res == 1, "female", "male")
    
    # save this as a result in df
    gen_data$female[i] <- fem_res
    
    
    ## LAYER 2: NOW CONDITIONAL PROBS
    
    # categorical probs again
    # LOCATION 
    # small metro
    sm_met_prob <- extract_prob(data = nsduh, check = FALSE,
                                cond = sm_metro,
                                given = c(.data[[race]],
                                          .data[[age]],
                                          .data[[gender]]))
    # contingency plan, overall prob
    if (length(sm_met_prob) == 0 ||is.na(sm_met_prob)) {
      sm_met_prob <- over_sm_met_prob
    }
    # large metro
    lg_met_prob <- extract_prob(data = nsduh, check = FALSE,
                                cond = lg_metro,
                                given = c(.data[[race]],
                                          .data[[age]],
                                          .data[[gender]]))
    # contingency plan, overall prob
    if (length(lg_met_prob) == 0 ||is.na(lg_met_prob)) {
      lg_met_prob <- over_lg_met_prob
    }
    # no metro
    no_met_prob <- extract_prob(data = nsduh, check = FALSE,
                                cond = no_metro,
                                given = c(.data[[race]],
                                          .data[[age]],
                                          .data[[gender]]))
    # contingency plan, overall prob
    if (length(no_met_prob) == 0 ||is.na(no_met_prob)) {
      no_met_prob <- over_no_met_prob
    }
    # combining probs
    met_size_names <- c("Small Metro", "Large Metro", "Non-Metro")
    met_size_prob <- c(sm_met_prob, lg_met_prob, no_met_prob)
    
    # generating 1 random value based on probability distribution
    met_size_res <- sample(met_size_names, size = 1, 
                           replace = TRUE, prob = met_size_prob)
    
    # saving met_size_res to dataframe
    gen_data$metro_lvl[i] <- met_size_res
    
    # saving current result to same value as data
    met_size <- case_when(met_size_res == "Large Metro" ~ "lg_metro",
                          met_size_res == "Small Metro" ~ "sm_metro",
                          met_size_res == "Non-Metro" ~ "no_metro")
    
    # POVERTY INDICATOR
    pov_lvl_prob <- extract_prob(data = nsduh, check = FALSE,
                                 cond = pov_lvl,
                                 given = c(.data[[race]],
                                           .data[[age]],
                                           .data[[gender]],
                                           .data[[met_size]]))
    # contingency plan, overall prob
    if (length(pov_lvl_prob) == 0 ||is.na(pov_lvl_prob)) {
      pov_lvl_prob <- over_pov_lvl_prob
    }
    
    # random 0 or zero outcome based on the prob we put in
    pov_res <- rbinom(1, 1, pov_lvl_prob)
    
    # saving result as column name
    poverty <- ifelse(pov_res == 1, "pov_lvl", "no_pov")
    
    # save this as a result in df
    gen_data$pov_lvl[i] <- pov_res
    
    # INCOME INDICATOR
    # getting probs for each individual level of income
    # to combine in one vector
    inc_lvl1_prob <- extract_prob(data = nsduh, check = FALSE,
                                  cond = inc_less_20k,
                                  given = c(.data[[race]],
                                            .data[[age]],
                                            .data[[gender]],
                                            .data[[met_size]],
                                            .data[[poverty]]))
    # contingency plan, overall prob
    if (length(inc_lvl1_prob) == 0 || is.na(inc_lvl1_prob)) {
      inc_lvl1_prob <- over_inc_lvl1_prob
    }
    
    inc_lvl2_prob <- extract_prob(data = nsduh, check = FALSE,
                                  cond = inc_20k_49k,
                                  given = c(.data[[race]],
                                            .data[[age]],
                                            .data[[gender]],
                                            .data[[met_size]],
                                            .data[[poverty]]))
    # contingency plan, overall prob
    if (length(inc_lvl2_prob) == 0 || is.na(inc_lvl2_prob)) {
      inc_lvl2_prob <- over_inc_lvl2_prob
    }
    
    inc_lvl3_prob <- extract_prob(data = nsduh, check = FALSE,
                                  cond = inc_50k_74k,
                                  given = c(.data[[race]],
                                            .data[[age]],
                                            .data[[gender]],
                                            .data[[met_size]],
                                            .data[[poverty]]))
    # contingency plan, overall prob
    if (length(inc_lvl3_prob) == 0 || is.na(inc_lvl3_prob)) {
      inc_lvl3_prob <- over_inc_lvl3_prob
    }
    
    inc_lvl4_prob <- extract_prob(data = nsduh, check = FALSE,
                                  cond = inc_75k_or_more,
                                  given = c(.data[[race]],
                                            .data[[age]],
                                            .data[[gender]],
                                            .data[[met_size]],
                                            .data[[poverty]]))
    # contingency plan, overall prob
    if (length(inc_lvl4_prob) == 0 || is.na(inc_lvl4_prob)) {
      inc_lvl4_prob <- over_inc_lvl4_prob
    }
    
    # combining all income levels
    # combining probs
    inc_lvl_names <- c("Less than $20,000", "$20,000 - $49,999", 
                       "$50,000 - $74,999", "$75,000 or More")
    inc_lvl_prob <- c(inc_lvl1_prob, inc_lvl2_prob, 
                      inc_lvl3_prob, inc_lvl4_prob)
    
    # generating 1 random value based on probability distribution
    inc_lvl_res <- sample(inc_lvl_names, size = 1, 
                          replace = TRUE, prob = inc_lvl_prob)
    
    # saving met_size_res to dataframe
    gen_data$inc_lvl[i] <- inc_lvl_res
    
    # saving current result to same value as data
    inc_cat <- case_when(inc_lvl_res == "Less than $20,000" ~ "inc_less_20k",
                         inc_lvl_res == "$20,000 - $49,999" ~ "inc_20k_49k",
                         inc_lvl_res == "$50,000 - $74,999" ~ "inc_50k_74k",
                         inc_lvl_res == "$75,000 or More" ~ "inc_75k_or_more")
    
    # INSURANCE STATUS
    ins_prob <- extract_prob(data = nsduh, check = FALSE,
                             cond = any_ins,
                             given = c(.data[[race]],
                                       .data[[age]],
                                       .data[[gender]],
                                       .data[[met_size]],
                                       .data[[poverty]],
                                       .data[[inc_cat]]))
    
    # contingency plan, first, demo subset, then overall prob
    if (length(ins_prob) == 0 || is.na(ins_prob)) {
      ins_prob <- extract_prob(data = nsduh, check = FALSE,
                               cond = any_ins,
                               given = c(.data[[race]],
                                         .data[[age]],
                                         .data[[gender]]))
      if (length(ins_prob) == 0 || is.na(ins_prob)) {
        ins_prob <- over_ins_prob
      }
    }
    # random 0 or zero outcome based on the prob we put in
    ins_res <- rbinom(1, 1, ins_prob)
    
    # saving result as column name
    insure <- ifelse(ins_res == 1, "any_ins", "no_ins")
    
    # save this as a result in df
    gen_data$any_ins[i] <- ins_res
    
    # AGE AT FIRST DRINK
    
    # generate a random number from a normal dist
    # round it
    first_alc_age <- round(rnorm(1, mean = mean_alc_age, 
                                 sd = sd_alc_age))
    
    # save this as a result in df
    gen_data$alc_age[i] <- first_alc_age
    
    # determine if this age was before or after 18
    alc_b4_18 <- ifelse(first_alc_age < 18, 1, 0)
    
    # save this in df
    gen_data$alc_b4_18[i] <- alc_b4_18
    
    # change names to col names
    alc_18 <- ifelse(alc_b4_18 == 1, "alc_b4_18", "alc_aft_18")
    
    
    
    ## LAYER 3: GENERATING SUDs 
    
    # determine if they have an ALC SUD
    alcSUD_prob <- extract_prob(data = nsduh,
                                cond = alcSUD, check = FALSE,
                                given = c(.data[[race]],
                                          .data[[age]],
                                          .data[[gender]],
                                          .data[[met_size]],
                                          .data[[poverty]],
                                          .data[[inc_cat]],
                                          .data[[alc_18]]))
    
    # contingency plan, first, demo subset, then overall prob
    if (length(alcSUD_prob) == 0 || is.na(alcSUD_prob)) {
      alcSUD_prob <- extract_prob(data = nsduh, check = FALSE,
                                  cond = alcSUD,
                                  given = c(.data[[race]],
                                            .data[[age]],
                                            .data[[gender]]))
      if (length(alcSUD_prob) == 0 ||is.na(alcSUD_prob)) {
        alcSUD_prob <- over_alcSUD_prob
      }
    }
    
    # random 0 or zero outcome based on the prob we put in
    alcSUD_res <- rbinom(1, 1, alcSUD_prob)
    
    # saving result as column name
    alcSUD <- ifelse(alcSUD_res == 1, "alcSUD", "no_alcSUD")
    
    # save this as a result in df
    gen_data$alcSUD[i] <- alcSUD_res
    
    # DRUG SUD
    # determine if they have any drug SUD
    drugSUD_prob <- extract_prob(data = nsduh, check = FALSE,
                                 cond = drugSUD,
                                 given = c(.data[[race]],
                                           .data[[age]],
                                           .data[[gender]],
                                           .data[[met_size]],
                                           .data[[poverty]],
                                           .data[[inc_cat]],
                                           .data[[alc_18]],
                                           .data[[alcSUD]]))
    
    # contingency plan, first, demo subset, then overall prob
    if (length(drugSUD_prob) == 0 || is.na(drugSUD_prob)) {
      drugSUD_prob <- extract_prob(data = nsduh, check = FALSE,
                                   cond = drugSUD,
                                   given = c(.data[[race]],
                                             .data[[age]],
                                             .data[[gender]]))
      if (length(drugSUD_prob) == 0 || is.na(drugSUD_prob)) {
        drugSUD_prob <- over_drugSUD_prob
      }
    }
    
    # random 0 or zero outcome based on the prob we put in
    drugSUD_res <- rbinom(1, 1, drugSUD_prob)
    
    # saving result as column name
    drugSUD <- ifelse(drugSUD_res == 1, "drugSUD", "no_drugSUD")
    
    # save this as a result in df
    gen_data$drugSUD[i] <- drugSUD_res
    
    # MARIJUANA SUD
    # determine if they have any drug SUD
    marjSUD_prob <- extract_prob(data = nsduh, check = FALSE,
                                 cond = marjSUD,
                                 given = c(.data[[race]],
                                           .data[[age]],
                                           .data[[gender]],
                                           .data[[met_size]],
                                           .data[[poverty]],
                                           .data[[inc_cat]],
                                           .data[[alc_18]],
                                           .data[[alcSUD]],
                                           .data[[drugSUD]]))
    
    # contingency plan, first, demo subset, then overall prob
    if (length(marjSUD_prob) == 0 || is.na(marjSUD_prob)) {
      marjSUD_prob <- extract_prob(data = nsduh, check = FALSE,
                                   cond = marjSUD,
                                   given = c(.data[[race]],
                                             .data[[age]],
                                             .data[[gender]]))
      if (length(marjSUD_prob) == 0 || is.na(marjSUD_prob)) {
        marjSUD_prob <- over_marjSUD_prob
      }
    }
    
    # random 0 or zero outcome based on the prob we put in
    marjSUD_res <- rbinom(1, 1, marjSUD_prob)
    
    # saving result as column name
    marjSUD <- ifelse(marjSUD_res == 1, "marjSUD", "no_marjSUD")
    
    # save this as a result in df
    gen_data$marjSUD[i] <- marjSUD_res
    
    # OPIOID SUD
    # determine if they have any drug SUD
    opiSUD_prob <- extract_prob(data = nsduh, check = FALSE,
                                cond = opiSUD,
                                given = c(.data[[race]],
                                          .data[[age]],
                                          .data[[gender]],
                                          .data[[met_size]],
                                          .data[[poverty]],
                                          .data[[inc_cat]],
                                          .data[[alc_18]],
                                          .data[[alcSUD]],
                                          .data[[drugSUD]],
                                          .data[[marjSUD]]))
    
    # contingency plan, first, demo subset, then overall prob
    if (length(opiSUD_prob) == 0 || is.na(opiSUD_prob)) {
      opiSUD_prob <- extract_prob(data = nsduh, check = FALSE,
                                  cond = opiSUD,
                                  given = c(.data[[race]],
                                            .data[[age]],
                                            .data[[gender]]))
      if (length(opiSUD_prob) == 0 || is.na(opiSUD_prob)) {
        opiSUD_prob <- over_opiSUD_prob
      }
    }
    
    # random 0 or zero outcome based on the prob we put in
    opiSUD_res <- rbinom(1, 1, opiSUD_prob)
    
    # saving result as column name
    opiSUD <- ifelse(opiSUD_res == 1, "opiSUD", "no_opiSUD")
    
    # save this as a result in df
    gen_data$opiSUD[i] <- opiSUD_res
    
    # STIMULANT SUD
    # determine if they have any drug SUD
    stimSUD_prob <- extract_prob(data = nsduh, check = FALSE,
                                 cond = stimSUD,
                                 given = c(.data[[race]],
                                           .data[[age]],
                                           .data[[gender]],
                                           .data[[met_size]],
                                           .data[[poverty]],
                                           .data[[inc_cat]],
                                           .data[[alc_18]],
                                           .data[[alcSUD]],
                                           .data[[drugSUD]],
                                           .data[[marjSUD]],
                                           .data[[opiSUD]]))
    
    # contingency plan, first, demo subset, then overall prob
    if (length(stimSUD_prob) == 0 || is.na(stimSUD_prob)) {
      stimSUD_prob <- extract_prob(data = nsduh, check = FALSE,
                                   cond = stimSUD,
                                   given = c(.data[[race]],
                                             .data[[age]],
                                             .data[[gender]]))
      if (length(stimSUD_prob) == 0 || is.na(stimSUD_prob)) {
        stimSUD_prob <- over_stimSUD_prob
      }
    }
    
    # random 0 or zero outcome based on the prob we put in
    stimSUD_res <- rbinom(1, 1, stimSUD_prob)
    
    # saving result as column name
    stimSUD <- ifelse(stimSUD_res == 1, "stimSUD", "no_stimSUD")
    
    # save this as a result in df
    gen_data$stimSUD[i] <- stimSUD_res
    
    # SEDATIVE TRANQUILIZER SUD
    # determine if they have any drug SUD
    sed_trq_SUD_prob <- extract_prob(data = nsduh, check = FALSE,
                                     cond = sed_trq_SUD,
                                     given = c(.data[[race]],
                                               .data[[age]],
                                               .data[[gender]],
                                               .data[[met_size]],
                                               .data[[poverty]],
                                               .data[[inc_cat]],
                                               .data[[alc_18]],
                                               .data[[alcSUD]],
                                               .data[[drugSUD]],
                                               .data[[marjSUD]],
                                               .data[[opiSUD]],
                                               .data[[stimSUD]]))
    
    # contingency plan, first, demo subset, then overall prob
    if (length(sed_trq_SUD_prob) == 0 || is.na(sed_trq_SUD_prob)) {
      sed_trq_SUD_prob <- extract_prob(data = nsduh, check = FALSE,
                                       cond = sed_trq_SUD,
                                       given = c(.data[[race]],
                                                 .data[[age]],
                                                 .data[[gender]]))
      if (length(sed_trq_SUD_prob) == 0 || is.na(sed_trq_SUD_prob)) {
        sed_trq_SUD_prob <- over_sed_trq_SUD_prob
      }
    }
    
    # random 0 or zero outcome based on the prob we put in
    sed_trq_SUD_res <- rbinom(1, 1, sed_trq_SUD_prob)
    
    # saving result as column name
    sed_trq_SUD <- ifelse(sed_trq_SUD_res == 1, "sed_trq_SUD", "no_sed_trq_SUD")
    
    # save this as a result in df
    gen_data$sed_trq_SUD[i] <- sed_trq_SUD_res
    
    # PSYCHOACTIVE SUD
    # determine if they have any drug SUD
    psySUD_prob <- extract_prob(data = nsduh,
                                cond = psySUD, check = FALSE,
                                given = c(.data[[race]],
                                          .data[[age]],
                                          .data[[gender]],
                                          .data[[met_size]],
                                          .data[[poverty]],
                                          .data[[inc_cat]],
                                          .data[[alc_18]],
                                          .data[[alcSUD]],
                                          .data[[drugSUD]],
                                          .data[[marjSUD]],
                                          .data[[opiSUD]],
                                          .data[[stimSUD]],
                                          .data[[sed_trq_SUD]]))
    # contingency plan, first, demo subset, then overall prob
    if (length(psySUD_prob) == 0 || is.na(psySUD_prob)) {
      psySUD_prob <- extract_prob(data = nsduh, check = FALSE,
                                  cond = psySUD,
                                  given = c(.data[[race]],
                                            .data[[age]],
                                            .data[[gender]]))
      if (length(psySUD_prob) == 0 || is.na(psySUD_prob)) {
        psySUD_prob <- over_psySUD_prob
      }
    }
    
    # random 0 or zero outcome based on the prob we put in
    psySUD_res <- rbinom(1, 1, psySUD_prob)
    
    # saving result as column name
    psySUD <- ifelse(psySUD_res == 1, "psySUD", "no_psySUD")
    
    # save this as a result in df
    gen_data$psySUD[i] <- psySUD_res
    
    
    # LAYER 4: TREATMENT PROBABILITY
    
    # IF WE ARE NOT CONSIDERING THE INTERVENTION 
    # I.E. IF INTERVENTION == FALSE (default)
    if (intervention == FALSE) {
      # calculating the probability like normal!
      treat_prob <- extract_prob(data = nsduh, check = FALSE,
                                 cond = any_treat,
                                 given = c(.data[[race]],
                                           .data[[age]],
                                           .data[[gender]],
                                           .data[[met_size]],
                                           .data[[poverty]],
                                           .data[[inc_cat]],
                                           .data[[alc_18]],
                                           .data[[alcSUD]],
                                           .data[[drugSUD]],
                                           .data[[marjSUD]],
                                           .data[[opiSUD]],
                                           .data[[stimSUD]],
                                           .data[[sed_trq_SUD]],
                                           .data[[psySUD]]))
      
      # contingency plan, first, demo subset, then overall prob
      if (length(treat_prob) == 0 || is.na(treat_prob)) {
        treat_prob <- extract_prob(data = nsduh, check = FALSE,
                                   cond = any_treat,
                                   given = c(.data[[race]],
                                             .data[[age]],
                                             .data[[gender]]))
        if (length(treat_prob) == 0 || is.na(treat_prob)) {
          treat_prob <- over_treat_prob
        }
      }
    }  
    # IF WE ARE CONSIDERING THE INTERVENTION 
    # I.E. IF INTERVENTION == TRUE
    # from paper Initiation ICM: 66.46% UC: 50.35% difference of 16.11%
    # paper looked at women getting social assistance
    else if (intervention == TRUE) {
      # if the observation is a woman under the poverty threshold 
      # aka, the group that might be eligable for this treatment
      # they could get increased odds of treatment intiation
      if (gender == "female" && poverty == "pov_lvl") {
        treat_prob <- extract_prob(data = nsduh, check = FALSE,
                                   cond = any_treat,
                                   given = c(.data[[race]],
                                             .data[[age]],
                                             .data[[gender]],
                                             .data[[met_size]],
                                             .data[[poverty]],
                                             .data[[inc_cat]],
                                             .data[[alc_18]],
                                             .data[[alcSUD]],
                                             .data[[drugSUD]],
                                             .data[[marjSUD]],
                                             .data[[opiSUD]],
                                             .data[[stimSUD]],
                                             .data[[sed_trq_SUD]],
                                             .data[[psySUD]])) 
        
        
        # contingency plan, first, demo subset, then overall prob
        if (length(treat_prob) == 0 || is.na(treat_prob)) {
          treat_prob <- extract_prob(data = nsduh, check = FALSE,
                                     cond = any_treat,
                                     given = c(female, pov_lvl, 
                                               .data[[race]],
                                               .data[[age]]))
          # slightly conditional prob still bc we know these 
          # characteristics about obs
          if (length(treat_prob) == 0 || is.na(treat_prob)) {
            treat_prob <- extract_prob(data = nsduh,
                                       check = FALSE,
                                       cond = any_treat,
                                       given = c(female, pov_lvl)) 
          }
        }
        # adding the increased odds of treatment initiation 
        # after all checks are done 
        # Consider overall odds of having a child under 18 in house 
        # given that is necessity to be eligible for TANF
        # 26% of women w/ SUDs have children under 18 in house in dataset
        odds_child <- 0.26
        # weighted coin flip to see if they are eligible
        eligible <- rbinom(1,1, odds_child)
        
        #if they are eligible, add the treatment likelihood odds
        if (eligible == 1) {
          treat_prob <- treat_prob + treat_imp_prob
          if (treat_prob > 1) {
            treat_prob <- 1
          }
        }
        # if obs is not a female in poverty eligible for TANF,
        # do regular calculations
      } else {
        treat_prob <- extract_prob(data = nsduh, check = FALSE,
                                   cond = any_treat,
                                   given = c(.data[[race]],
                                             .data[[age]],
                                             .data[[gender]],
                                             .data[[met_size]],
                                             .data[[poverty]],
                                             .data[[inc_cat]],
                                             .data[[alc_18]],
                                             .data[[alcSUD]],
                                             .data[[drugSUD]],
                                             .data[[marjSUD]],
                                             .data[[opiSUD]],
                                             .data[[stimSUD]],
                                             .data[[sed_trq_SUD]],
                                             .data[[psySUD]])) 
        
        
        # contingency plan, first, demo subset, then overall prob
        if (length(treat_prob) == 0 || is.na(treat_prob)) {
          treat_prob <- extract_prob(data = nsduh, check = FALSE,
                                     cond = any_treat,
                                     given = c(.data[[race]],
                                               .data[[age]],
                                               .data[[gender]]))
          if (length(treat_prob) == 0 || is.na(treat_prob)) {
            treat_prob <- over_treat_prob 
          }
        } 
      }
    }
    
    # random 0 or zero outcome based on the prob we put in
    treat_res <- rbinom(1, 1, treat_prob)
    
    # save this as a result in df
    gen_data$any_treat[i] <- treat_res
    
  }
  # calculating TOTAL SUDS
  gen_data <- gen_data %>%
    mutate(totalSUDs = rowSums(pick(alcSUD, opiSUD, sed_trq_SUD, 
                                    stimSUD, psySUD, marjSUD )))
  # RETURNING DATAFRAME
  return(gen_data)
}


################################################################################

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
sum_prob_res <- function(control, treatment) {
  
  # add tests 
  # CHECKS AND TESTS ON DF
  # check its a df
  # check that data is a dataframe
  if (!is.data.frame(control) || !is.data.frame(treatment)) {
    stop("'control' and 'treatment' must be a dataframes")
  }
  
  #checking input has at least 1 row
  if (nrow(control) < 1 || nrow(treatment) < 1) {
    stop("'control' and 'treatment' must have at least one row")
  }
  
  # checking correct columns are in data
  if (!all(c("female", "pov_lvl", "any_treat") 
           %in% names(control)) ||
      !all(c("female", "pov_lvl", "any_treat") 
           %in% names(treatment))) {
    stop("'control' and 'treatment' must contain cols 'female', 'pov_lvl', 'any_treat'")
  }
  
  
  
  # CREATING BAR GRAPH
  # extracting probs from result dfs and 
  # converting to percentages by multiplying by 100
  # control df
  overall_cont <- (extract_prob(data = control,
                                cond = any_treat)) *100
  
  gend_cont <- (extract_prob(data = control,
                             cond = any_treat,
                             given = female))*100
  
  pov_cont <-  (extract_prob(data = control,
                             cond = any_treat,
                             given = pov_lvl))*100
  
  gend_pov_cont <- (extract_prob(data = control,
                                 cond = any_treat,
                                 given = c(pov_lvl, female)))*100
  
  # intervention df
  overall_int <- (extract_prob(data = treatment,
                               cond = any_treat))*100
  
  gend_int <- (extract_prob(data = treatment,
                            cond = any_treat,
                            given = female))*100
  
  pov_int <-  (extract_prob(data = treatment,
                            cond = any_treat,
                            given = pov_lvl))*100
  
  gend_pov_int <- (extract_prob(data = treatment,
                                cond = any_treat,
                                given = c(pov_lvl, female)))*100
  
  # storing values in df 
  # using long format so data works in ggplot 
  res_df <- data.frame(cont_treat = c(rep("Control", 4),
                                      rep("Intervention", 4)),
                       group = c("Overall", "Women",
                                 "People Living in Poverty", 
                                 "Women Living in Poverty"),
                       perc = c(overall_cont, gend_cont, 
                                pov_cont, gend_pov_cont,
                                overall_int, gend_int, 
                                pov_int, gend_pov_int))
  
  # reorganizing groups for better visual story
  # so they go in right order in graph
  res_df <- res_df %>%
    mutate(group = fct_relevel(group,
                               "Overall", 
                               "Women",
                               "People Living in Poverty", 
                               "Women Living in Poverty"))
  
  # check output
  res_df
  
  # creating visuals
  
  # trying a ggplot bar graph for totals
  #saving pretty colors
  mycolors <- c("#0074D9", "#B10DC9")
  
  # setting up bar graph
  # and saving as object
  perc_treat_graph <- ggplot(res_df) +
    # setting up geom_col so i can use my own values 
    geom_col(aes(x = group, y = perc, fill = cont_treat), 
             position = "dodge", color = "black") +
    # labelling y axis
    scale_y_continuous(name = "Percentage of Group that Initiated Treatment") +
    # labeling axes
    labs(title = "Percentage of Overall Sample and Each Affected Group that Initiated Treatment",
         subtitle = "Control vs. Intervention",
         x = "Group") +
    # Labeling legend and changing fill colors
    scale_fill_manual(name = "Control or Intervention", 
                      values = mycolors) +
    # setting theme
    theme_bw()
  
  #PROP TESTS FORMATTED PRETTILY
  # combining dfs
  # creating labels to distinguish
  no_int_sm <- control %>%
    mutate(cont_treat = "Control") %>%
    select(any_treat, female, pov_lvl, cont_treat)
  
  int_sm <- treatment %>%
    mutate(cont_treat = "Intervention") %>%
    select(any_treat, female, pov_lvl, cont_treat)
  
  # combine
  comb_sm <- rbind(no_int_sm, int_sm)
  
  # subset data and perform prop tests
  # OVERALL
  over_prop <- comb_sm %>%
    tbl_summary(by = cont_treat,
                include = any_treat,
                label = any_treat ~ "Initiated Treatment") %>%
    add_p(test = all_dichotomous() ~ "prop.test") %>%
    bold_p()
  
  # WOMEN
  fem_prop <- comb_sm %>%
    filter(female == 1) %>%
    tbl_summary(by = cont_treat,
                include = any_treat,
                label = any_treat ~ "Initiated Treatment") %>%
    add_p(test = all_dichotomous() ~ "prop.test") %>%
    bold_p()
  
  # PEOPLE LIVING IN POVERTY
  pov_prop <- comb_sm %>%
    filter(pov_lvl == 1) %>%
    tbl_summary(by = cont_treat,
                include = any_treat,
                label = any_treat ~ "Initiated Treatment") %>%
    add_p(test = all_dichotomous() ~ "prop.test") %>%
    bold_p()
  
  # WOMEN LIVING IN POVERTY
  fempov_prop <- comb_sm %>%
    filter(female == 1 & pov_lvl == 1) %>%
    tbl_summary(by = cont_treat,
                include = any_treat,
                label = any_treat ~ "Initiated Treatment") %>%
    add_p(test = all_dichotomous() ~ "prop.test")%>%
    bold_p()
  
  # COMBINING TABLE
  comb_prob_tbl <- tbl_stack(
    tbls = list(over_prop, fem_prop, pov_prop, fempov_prop),
    group_header = c("Overall", "Women", "People Living in Poverty", 
                     "Women Living in Poverty")) %>%
    as_gt()
  
  # saving all objects
  # bar graph
  ggsave("treat_cntrl_grph.png", plot = perc_treat_graph, 
         width = 9, height = 5, units = "in")
  
  # summary table
  gtsave(comb_prob_tbl, filename = "treat_cntrl_tbl.png")
  
  # returning a list of objects
  return(list(graph = perc_treat_graph,
              tab = comb_prob_tbl))
}



