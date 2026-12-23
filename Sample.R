# Clear R environment: 
rm(list = ls())

install.packages("seminr")

# Load seminr package: 
library(seminr)

#-------------------
# Step 1: Load data
#-------------------
read.csv("Corporate Reputation Data.csv", sep = ";", header = TRUE) -> corp_rep_data

#-------------------------------
# Step 2: Specifying the models
#-------------------------------

# Create measurement model: 

corp_rep_mm <- constructs(
  composite("COMP", multi_items("comp_", 1:3)),
  composite("LIKE", multi_items("like_", 1:3)),
  composite("CUSA", single_item("cusa")),
  composite("CUSL", multi_items("cusl_", 1:3)))

#-----------------------------------------
# Step 3: Specifying the structural model
#-----------------------------------------

# Create structural model: 

corp_rep_sm <- relationships(
  paths(from = c("COMP", "LIKE"), to = c("CUSA", "CUSL")),
  paths(from = c("CUSA"), to = c("CUSL")))

#-------------------------------
# Step 4: Estimating the Model
#-------------------------------

# Estimate the model: 

corp_rep_pls_model <- estimate_pls(data = corp_rep_data,
                                   measurement_model = corp_rep_mm,
                                   structural_model  = corp_rep_sm,
                                   inner_weights = path_weighting,
                                   missing = mean_replacement)

# Summarize the model results: 

summary_pls_corp_rep <- summary(corp_rep_pls_model)

# Inspect the model’s path coefficients and the R^2 values: 

summary_pls_corp_rep$paths