# 0 Model Comparisons. ----------------------------------------------------


# Published Trounstine Table 2 Results
# Model 1: -0.051
# Model 2: -0.053
#
# Replicated Results
# Model 1: -0.0507
# Model 2: -0.0527


# 1 Load the libraries. ---------------------------------------------------

library(tidyverse)
library(haven) # load in a stata file
library(fixest) # testing model 1 with fixed effects
library(broom) # get coefficients
library(here) # load data file


# 2 Load in the data. -----------------------------------------------------

table2_datayears <- read_csv(here("data", "clean", "table2_datayears.csv"))

# 3 Build the OLS model 1. -----------------------------------------------
# DV = percent white, IV = fair housing imp, need to factor city and year for fixed effects
# Trounstine Table 2 Model 1
# 3a full linear model with lm
# Using lm() is way too much computation for the laptop to do
model_1 <- lm(pctnhwht_cityi ~ 
                fairhousingimp_v1+
                factor(incuplace98)+
                factor(year),
              data = table2_datayears)

# check against Table 2
summary(model_1) # get the coefficients
coef(model_1)["(Intercept)"] # derive the intercept constant

# 3b fixed effects linear model
# this model using the fixest feols() function, and does it much faster
model_1_fe <- feols(
  pctnhwht_cityi ~ fairhousingimp_v1 |
    incuplace98 + year,
  data = table2_datayears
)

# check against Table 2
summary(model_1_fe) # get the coefficients
coef(model_1_fe)["(Intercept)"] # derive the intercept constant

# 4 Build the OLS model 2. -------------------------------------------------------
# Control variables of percent wealthy, percent renter log population, home value, and percent vacant
# Trounstine Table 2 Model 2
# 4a full linear model with lm
# Using lm() is way too much computation for the laptop to do
model_2 <- lm(
  pctnhwht_cityi ~
    fairhousingimp_v1 +
    pctrenter_cityi + # to calculate for housing, switch the sign on the coefficient
    pctwlth_city2i +
    logpop +
    homevali + # not transformed to 100000, multiply coefficient
    pct_vacanti +
    factor(incuplace98) +
    factor(year),
  data = table2_datayears
)
# check against Table 2
summary(model_2) # get the coefficients
coef(model_2)["(Intercept)"] # derive the intercept constant

# 4b fixed effects linear model
# this model using the fixest feols() function, and does it much faster
model_2_fe <-feols(pctnhwht_cityi ~ fairhousingimp_v1  +
                     pctrenter_cityi +
                     pctwlth_city2i +
                     logpop +
                     homevali +
                     pct_vacanti |
                     incuplace98 + year,
                   data = table2_datayears
)

# check against Table 2
summary(model_2_fe) # get the coefficients
coef(model_2_fe)["(Intercept)"] # derive the intercept constant
