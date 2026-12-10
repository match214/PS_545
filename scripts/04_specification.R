# 0 Adding a new variable to the new model. ----------------------------------------------------




# 1 Load the libraries. ---------------------------------------------------

library(tidyverse)
library(haven) # load in a stata file
library(fixest) # testing model 1 with fixed effects
library(broom) # get coefficients


# 2 Load in the data. -----------------------------------------------------

table2_datayears <- read_csv(here("data", "clean", "table2_datayears.csv"))


# 3 Build the OLS model 2. -------------------------------------------------------
# Remove Control variables of home value, and percent vacant
# this model using the fixest feols() function, and does it much faster
model_2_spec <-feols(pctnhwht_cityi ~ fairhousingimp_v1  +
                     pctrenter_cityi +
                     pctwlth_city2i +
                     logpop |
                     incuplace98 + year,
                   data = table2_datayears
)

# check against Table 2
summary(model_2_spec) # get the coefficients
coef(model_2_spec)["(Intercept)"] # derive the intercept constant
