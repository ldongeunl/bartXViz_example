
# ============================================================
# Load library
# ============================================================
options(java.parameters = "-Xmx16g")  # Allocate memory for Java (BARP model)
library(rJava)
library(bartMachine)
library (tidyverse)
library(bartXViz)

# Example data generation for BARP

set.seed(123)
N <- 1200

survey_df <- data.frame(
  age_group = sample(
    c("18-29","30-39","40-49","50-59","60-69","70+"),
    N, replace = TRUE,
    prob = c(0.18, 0.20, 0.18, 0.16, 0.16, 0.12)
  ),
  gender = sample(c("Male","Female"), N, replace = TRUE, prob = c(0.48,0.52)),
  education = sample(
    c("NoHS","HS","SomeCollege","College","PostGrad"),
    N, replace = TRUE,
    prob = c(0.12,0.32,0.22,0.20,0.14)
  ),
  ethnicity = sample(
    c("White","Black","Hispanic","Other"),
    N, replace = TRUE,
    prob = c(0.60,0.14,0.18,0.08)
  ),
  region = sample(paste0("R",1:12), N, replace = TRUE)
)


# Generation of the outcome variable

age_effect <- c(
  "18-29" = -0.5, "30-39" = 0,
  "40-49" = 0.4,  "50-59" = 0.8,
  "60-69" = 1.2,  "70+"   = 1.5
)

edu_effect <- c(
  "NoHS" = 0.8, "HS" = 0.4,
  "SomeCollege" = 0.2,
  "College" = -0.2, "PostGrad" = -0.6
)

survey_df$y <- with(survey_df,
                    age_effect[age_group] +
                      edu_effect[education] +
                      ifelse(gender=="Male",0.3,0) +
                      ifelse(ethnicity=="Black",0.5,0) +
                      ifelse(region %in% c("R3","R7"),0.4,0) +
                      rnorm(N,0,0.6)
)


# Post-stratification table generation
post_strat <- expand.grid(
  age_group = levels(factor(survey_df$age_group)),
  gender = levels(factor(survey_df$gender)),
  ethnicity = levels(factor(survey_df$ethnicity)),
  education = levels(factor(survey_df$education)),
  region = paste0("R",1:12)
)
post_strat$N_pop <- sample(
  50:500,
  nrow(post_strat),
  replace = TRUE
)

# ============================================================
# Fit a BARP model
# ============================================================
barp_model <- barps(y = "y",
                    x = c("age_group","gender","region","ethnicity","education"),
                    dat =  survey_df, census = post_strat,
                    geo.unit = "region",proportion = "N_pop", setSeed = 2025 )

# ============================================================
# Define a prediction wrapper function for BARP
# ============================================================
pfun <- function(object, newdata) {
  bart_machine_get_posterior(object, newdata)$y_hat_posterior_samples
}

# ============================================================
# Compute SHAP explanations for the fitted BARP model
# ============================================================
barp_shap <- Explain(barp_model, 
                     X = survey_df[,c("age_group","gender","region","ethnicity","education")] , 
                     census= post_strat ,  
                     geo.unit ="region", pred_wrapper = pfun  )


# Boxplot comparing global feature contributions for R10
# based on two global SHAP aggregation criteria:
# (1) averaging across observations and
# (2) averaging across posterior samples
plot(barp_shap, average = "both", geo.unit = "region", geo.id = "R10") 

fig_two <- plot(barp_shap, average = "both", geo.unit = "region", geo.id = "R10") 
fig_two$observation # (1) averaging across observations
fig_two$post        # (2) averaging across posterior samples


# ============================================================
# Global explanation using posterior-sample-based averaging 
# ============================================================
plot(barp_shap,average = "post",type ="bees",
     geo.unit = "region", geo.id = "R10") 

# ============================================================
# Visualize explanations from a single posterior draw (selected draw index)
# num_post specifies which posterior sample (draw) to display
# These plots illustrate uncertainty/variability across posterior samples.
# ============================================================
plot (barp_shap,average = "post",type ="bees",
      num_post = 10, geo.unit = "region", geo.id = "R10") 

# ============================================================
# Local explanations
# ============================================================

# Waterfall plot for a single observation:
# decomposes an individual prediction into additive SHAP contributions.
waterfall_plot(barp_shap, obs_num=1, 
               geo.unit = "region", geo.id = "R10")  

# Decision plot for multiple observations
decision_plot(barp_shap, obs_num = 1:10, geo.unit = "region",
              geo.id = "R10", bar_default = FALSE)  


# ============================================================
# Numerical summary of global explanations
# ============================================================
Explain_stats (barp_shap, probs = 0.95,  geo.unit = "region", geo.id =  "R10")
