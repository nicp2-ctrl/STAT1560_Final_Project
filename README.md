# STAT1560_Final_Project

The prevalence of substance use disorders (SUDs) is on the rise as shifting
legislation affects the availability, ease of obtainment, and stigma around
use. Seeking treatment can be an incredibly effective way to mitigate negative
effects of SUDs through methods like prescribing medications to reduce cravings,
individual therapy to teach coping mechanisms, and providing safe spaces 
post-relapse. As helpful as treatment can be, there are many reasons people with
SUDs do not seek treatment. The most common reasons cited for not seeking 
treatment include prohibitive cost, lack of availability, stigma around substance
use, and lack of knowledge about the available resources.

The purpose of this project is to examine which factors might act as predictors
for a person with an SUD deciding to not seek treatment. Identifying these risk
factors is vital in developing interventions that allow for easier treatment 
initiation for those who would greatly benefit, but are currently underserved.

Our goal is to use a dataset published by [DATSET INFO, who published + year] 
to examine the factors which are least associated with treament initiation via
hierarchical multiple regression. 


Functions:


1. APPLYING HIERARCHICAL MULTIPLE REGRESSION
Applying Hierarchical Multiple Regression and Creating Tables + Figures

Given data, independent variables, dependent variables, and demographics,
calculate multiple regressions and output figures.

@param data A dataframe containing the variables of interest.

@param outcomes one or multiple numeric columns within data to be used as the independent
variable. If specifying multiple outcome variables, regressions will be run
independently per each independent variable.

@param demos one or multiple numeric columns within data to be used as demographics.

@param deps one or multiple numeric columns within data to be used as dependent variables.

return regression table and a list of figures for each specified independent variable.



2. EXTRACTING PROBABILITIES OF BINARY VARIABLES GIVEN CERTAIN CONDITIONS

Extracting Conditional Probabilities of Binary Outcome Variables
This function extracts the probability that an event 
will occur "given" certain conditions takes in a dataframe ("data"), 
a binary outcome variable ("cond"), and, optionally one or more 
variables on which the odds of the outcome variable will be 
predicated on ("given"). It will return either a single probability 
or a dataframe containing probabilities if the given variable(s) 
are categorical rather than binary.

@param data A dataframe containing the variables of interest.

@param cond The outcome of interest. Must be a binary variable, e.g. all values 
must be 0 or 1 (or TRUE or FALSE).

@param given Optional argument designating the conditional 
variables that are taken into account when finding the 
probability of `cond`. Ideally, these are binary variables 
so that a direct probability of interest can be extracted, 
but they can be categorical. However, in that case, 
`categorical` must == TRUE.

@param categorical Argument indicating if `given` is a 
categorical variable. Default value is FALSE. If this is set
to TRUE, a dataframe will be returned rather than a single 
proportion. If the `given` argument is unused when 
`categorical == TRUE` or if `given` is categorical and 
`categorical == FALSE`, errors will be thrown.

@param cond_true Indicates if we are looking for the probability
of `cond` being TRUE, corresponds to 1 in a binary var. 
Default is TRUE. If `cond_true == FALSE` the probability of
`cond == 0` will be calculated.

@param given_true Indicates if we are looking for the prob
of `cond` given that `given` is TRUE. Default is TRUE. If 
`given` is multiple variables, the probability extracted will 
be based on if all of them are TRUE. `given_true == FALSE` 
would find the probability of `cond` given every single 
conditional variable is NOT true.

@param check Default TRUE, argument specifies if all the checks
should be done on the input data. If FALSE, these checks are not
done, meant as a time-saving metric.

return Either a single number probability of `cond` given any 
conditional variables (if `categorical == FALSE`, the default) 
or a dataframe of probabilities (if `categorical == TRUE`).



3. DATASET GENERATION

I DO NOT RECOMMEND DOING MORE THAN 1000 ROWS, it is slow!
try to do as few rows at a time as possible when possible, 1000 rows take about 
10 minutes to generate.

Generate Data Based on NSDUH Sample Data
This function generates and returns a random dataset of `n` 
rows based on the sample characteristics of the NSDUH sample dataset. 
It utilizes conditional probabilites extracted from the dataset using the 
extract_prob` function included in this file. It also accounts for 
an intervention described in Morgenstern et al. (2006). See `intervention`
argument for more. Function can take time to run, typically about a 
minute per 100 rows.

@param n An integer indicating how many rows/observations should be 
generated with this function.

@param data A dataframe containing cleaned NSDUH data with 
particular column names. This function will not work, or be limited
in its accuracy wihtout these factors.

@param intervention Logical, default FALSE. Impliments the results
of a paper by Morgenstern et al. (2006) that found
that women with SUDs who were in the Temporary Assistance for 
Needy Families (TANF) program and recieved Intensive Case Management (ICM)
while in the program were 16.11% more likely to initiate treatment 
for SUDs than women in the control group (usual care). If TRUE and
the observations were women below the poverty level, their odds of 
initiating treatment will increase by 0.1611.

return A dataframe containing 19 variables. Includes observation 
demographics, location, insurance status, age of first drink,
SUDs (specific and total number), and whether they initiated treatment
for SUDs. 





Pacakages Required:
magrittr
dplyr
psych
