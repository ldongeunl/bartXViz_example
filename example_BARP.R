
# ============================================================
# Load library
# ============================================================
options(java.parameters = "-Xmx16g")  # Allocate memory for Java (BARP model)
library(rJava)
library(bartMachine)
library (tidyverse)
library(bartXViz)

# ============================================================
# Load CCES 2018 survey data
# Common voter file used for multilevel regression
# and poststratification (MRP) analysis
# ============================================================

cces_all_df <- readr::read_csv("https://raw.githubusercontent.com/JuanLopezMartin/MRPCaseStudy/master/data_public/chapter1/data/cces18_common_vv.csv.gz")

# ============================================================
# Define state code mappings
# Convert FIPS codes to standard U.S. state abbreviations
# ============================================================

state_ab <- datasets::state.abb
state_fips <- c(1,2,4,5,6,8,9,10,12,13,15,16,17,18,19,20,21,22,23,24,25,26,27,28,29,30,
                31,32,33,34,35,36,37,38,39,40,41,42,44,45,46,47,48,49,50,51,53,54,55,56)

# Function to recode FIPS state codes into abbreviations
recode_fips <- function(column) {
  as.character(factor(column, levels = state_fips, labels = state_ab))
}
# ============================================================
# CCES data preprocessing function
# Recodes outcome and demographic variables and
# prepares data for BARP modeling
# ============================================================

clean_cces <- function(df, remove_nas = TRUE){
  ## Abortion -- dichotomous (0 - Oppose / 1 - Support)
  df$abortion <- abs(df$CC18_321d-2)
  ## State -- factor
  df$state <- recode_fips(df$inputstate)
  ## Gender -- factor (modified)
  df$gender <- factor(ifelse(df$gender==1,"Male","Female"))
  ## ethnicity -- factor
  df$eth <- factor(df$race, levels = 1:8,
                   labels = c("White", "Black", "Hispanic", "Asian", "Native American", 
                              "Mixed", "Other", "Middle Eastern"))
  df$eth <- fct_collapse(df$eth, "Other" = c("Asian", "Other", "Middle Eastern", 
                                             "Mixed", "Native American"))
  ## Age -- cut into factor : Specify as an unordered factor
  df$age <- 2018 - df$birthyr
  df$age <- cut(as.integer(df$age), breaks = c(0, 29, 39, 49, 59, 69, 120), 
                labels = c("18-29","30-39","40-49","50-59","60-69","70+")  )
  ## Education -- factor : Specify as an unordered factor
  df$educ <- factor(as.integer(df$educ),levels = 1:6, 
                    labels = c("No HS", "HS", "Some college", "Associates", 
                               "4-Year College", "Post-grad") )
  df$educ <- fct_collapse(df$educ, "Some college" = c("Some college", "Associates"))  
  # Filter out unnecessary columns and remove NAs
  df <- df %>% select(abortion, state, eth, gender, age, educ) 
  if (remove_nas){
    df <- df %>% drop_na()
  }
  return(df)
}

# ============================================================
# Apply preprocessing to CCES data
# ============================================================
cces_all_df <- clean_cces(cces_all_df, remove_nas = TRUE)

# ============================================================
# Subset data to 30 states for computational efficiency
# ============================================================ 
select_state = unique ( cces_all_df$state )[1:30]
cces_30_df <- cces_all_df %>% filter(state %in% select_state)%>%
  mutate(state = factor(state)) 


# ============================================================
# Load poststratification table
# Population counts by demographic strata
# ============================================================
poststrat_df <- readr::read_csv("https://raw.githubusercontent.com/JuanLopezMartin/MRPCaseStudy/master/data_public/chapter1/data/poststrat_df.csv")

# Subset poststratification table to selected states
poststrat_30 = poststrat_df %>% filter(state %in% select_state)

# ============================================================
# Align factor levels between survey data and
# poststratification table
# This step is essential for valid BARP prediction
# ============================================================ 
poststrat_30$gender <- factor (ifelse(poststrat_30$male==0.5, 
                                      "Male","Female"), 
                               levels = levels(cces_30_df$gender))
poststrat_30$state <- factor (poststrat_30$state,
                              levels = levels(cces_30_df$state))
poststrat_30$eth <- factor (poststrat_30$eth,  
                            levels =  levels(cces_30_df$eth))
poststrat_30$age <-  factor (poststrat_30$age,
                             levels =  levels (cces_30_df$age))
poststrat_30$educ <- factor (poststrat_30$educ, 
                             levels = levels(cces_30_df$educ))

# ============================================================
# Final poststratification table
# n denotes population counts for each demographic cell
# ============================================================
poststrat_30 <- as.data.frame(poststrat_30 %>% 
                                select(state,eth,gender,age,educ, n ))

# ============================================================
# Fit a BARP model (BART + poststratification)
# - y         : binary outcome (abortion support; 0/1)
# - x         : predictors used in the BART model
# - dat       : individual-level survey data (training set)
# - census    : poststratification table with population counts (n)
# - geo.unit  : geographic unit for poststratification (state)
# - proportion: column name in census indicating cell counts
# - setSeed   : reproducibility seed
# ============================================================
barp_model <- barps(y = "abortion",
                    x = c("gender","age","eth","state","educ"),
                    dat =  cces_30_df, census = poststrat_30,
                    geo.unit = "state",proportion = "n", setSeed = 2025 )


# ============================================================
# Define a prediction wrapper function for BARP
# Since the BARP model fitted by barps() is built on bartMachine,
# predictions should be obtained via bart_machine_get_posterior(),
# using its posterior predictive samples (e.g., y_hat_posterior_samples).
# ============================================================
pfun <- function(object, newdata) {
  bart_machine_get_posterior(object, newdata)$y_hat_posterior_samples
}

# ============================================================
# Compute SHAP explanations for the fitted BARP model
# - X        : covariate matrix used for explanation (same variables as x)
# - census   : poststratification table required for BARP aggregation
# - geo.unit : geographic unit for aggregation (state)
# - pred_wrapper : user-defined function returning posterior predictions
# ============================================================
barp_shap <- Explain(barp_model, 
                     X = cces_30_df[,c("gender","age","eth","state","educ")] , 
                     census= poststrat_30 ,  
                     geo.unit ="state", pred_wrapper = pfun  )

# Inspect the structure of the Explain object
names (barp_shap)
barp_shap$factor_names

#  Identify the state with the maximum predicted quantity in the BARP output

Max = max(barp_model$pred.opn$SL.bartMachine_1_All)
state_idx = which(barp_model$pred.opn$SL.bartMachine_1_All == Max ) 
barp_model$pred.opn[state_idx, ]

# ============================================================
# Global explanations for a specific geographic unit (geo.id = "LA")
# average = "both" : summarize SHAP using both criteria
#   - observation-based aggregation
#   - posterior-sample-based aggregation
# ============================================================

# Boxplot comparing global feature contributions for Louisiana (LA)
# based on two global SHAP aggregation criteria:
# (1) averaging across observations and
# (2) averaging across posterior predictive samples
plot(barp_shap, average = "both", geo.unit = "state", geo.id = "LA") 

# Bar chart of mean absolute SHAP contributions aggregated by both criteria (LA)
plot(barp_shap,average = "both",type ="bar", 
     geo.unit = "state", geo.id = "LA") 

# ============================================================
# Global explanation using observation-based averaging only (LA)
# - average = "obs": aggregate SHAP values across observations
# ============================================================
plot(barp_shap,average = "obs",type ="bar", 
     geo.unit = "state", geo.id = "LA")  

# ============================================================
# Global explanation using posterior-sample-based averaging (LA)
# - average = "post": summarize SHAP values across posterior samples
# - type = "bar"   : bar chart of contribution magnitudes
# - type = "bees"  :  summary (beeswarm) plot showing SHAP distributions
# ============================================================
plot(barp_shap,average = "post",type ="bar", 
     geo.unit = "state",geo.id = "LA") 
plot(barp_shap,average = "post",type ="bees",
     geo.unit = "state",geo.id = "LA") 

# ============================================================
# Visualize explanations from a single posterior draw (selected draw index)
# num_post specifies which posterior sample (draw) to display
# These plots illustrate uncertainty/variability across posterior samples.
# ============================================================
plot (barp_shap,average = "post",type ="bar", 
      num_post = 10, geo.unit = "state", geo.id = "LA")  
plot (barp_shap,average = "post",type ="bees",
      num_post = 10, geo.unit = "state", geo.id = "LA" ) 

# ============================================================
# Local explanations
# ============================================================

# Waterfall plot for a single observation:
# decomposes an individual prediction into additive SHAP contributions.
waterfall_plot(barp_shap, obs_num=100, 
               geo.unit = "state",geo.id = "LA")   

# Decision plot for multiple observations:
# visualizes cumulative SHAP contributions across features.
# bar_default adjusts the legend color scaling to fit the window size.
# Default is TRUE; for exporting figures to documents, FALSE is recommended.
decision_plot(barp_shap, obs_num = 1:10, geo.unit = "state",
              geo.id = "LA", bar_default = FALSE)  
