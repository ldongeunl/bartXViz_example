
# ============================================================
# Load library
# ============================================================
library(bartXViz)

# ============================================================
# Generate synthetic data based on Friedman's function
# ============================================================
set.seed(2025)
X <- data.frame(matrix(runif(200 * 5), ncol = 5))
y <- 10*sin(pi*X[,1]*X[,2])+20*(X[,3]-0.5)^2+10*X[,4]+5*X[,5]+rnorm(200)


# ============================================================
# Fit a Bayesian Additive Regression Trees (BART) model
# using the dbarts implementation
# keeptrees = TRUE is required to retain posterior tree samples
# for SHAP value computation
# ============================================================
model = dbarts::bart (X,y, keeptrees = TRUE,verbose=FALSE)

# ============================================================
# Define a prediction wrapper function
# As prediction methods are model-specific,
# this wrapper should be carefully checked 
# and customized for each fitted model.
# ============================================================
pfun <- function (object, newdata) {
  predict(object, newdata)
}

# ============================================================
# Compute approximate Shapley values for the fitted BART model
# ============================================================
model_exp = Explain ( model, X = X, pred_wrapper = pfun )

# ============================================================
# Inspect the structure of the Explain object
# ============================================================
names (model_exp)
dim(model_exp$newdata)
length (model_exp$phis)
model_exp$fnull
length (model_exp$fx)
model_exp$factor_names


# ============================================================
# Global explanation of BART model
# ============================================================

# Boxplot comparing two global averaging strategies:
# 1) observation-based averaging of Shapley values
# 2) posterior-sample-based averaging of Shapley values
plot( model_exp, average = "both" )

fig_two <- plot( model_exp, average = "both" ) 
fig_two$observation # (1) averaging across observations
fig_two$post        # (2) averaging across posterior samples

# Bar chart of mean absolute SHAP contributions
# aggregated using both global criteria
plot( model_exp, average = "both", type ="bar" )

# Bar chart showing mean absolute SHAP contributions
# averaged across observations, along with 95% credible intervals
plot( model_exp, average = "obs", type ="bar" ) 

# global explanation method based on the posterior sample criterion
plot( model_exp, average = "post", type ="bar" )  # Barchart
plot( model_exp, average = "post", type ="bees" ) # Summary plot

# Bar chart for a single posterior draw
plot(model_exp,average = "post", type ="bar", num_post = 10)

# ============================================================
# Local explanation of individual predictions
# ============================================================

# Waterfall plot for a single observation
# decomposes the prediction into additive SHAP contributions
waterfall_plot( model_exp, obs_num=100 ) 

# Decision plot for multiple observations
# visualizes cumulative SHAP contributions across features
# bar_default adjusts the legend color scale to fit the window size;
# the default value is TRUE, but for exporting figures to documents,
# it is recommended to set this option to FALSE.
decision_plot(model_exp, obs_num= 20:40, bar_default = FALSE )

# ============================================================
# Numerical summary of global explanations
# ============================================================
Explain_stats (model_exp, probs = 0.95)
