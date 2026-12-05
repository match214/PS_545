# 1 Load the libraries. ---------------------------------------------------

library(tidyverse)
library(haven) # load in a stata file
library(fixest) # testing model 1 with fixed effects
library(broom) # get coefficients


# 2 Load in the data. -----------------------------------------------------

my_data <- read_dta(file.choose()) # this is the coolest function ever

# 3 Build dataset for the OLS models. ---------------------------------------

table2_dataraw <- my_data |>
  select(incuplace98,
         fairhousingimp_v1,
         pctnhwht_cityi,
         pctrenter_cityi,
         pctwlth_city2i,
         logpop,
         homevali,
         pct_vacanti,
         year,
         minyear)

# 4 Filter the data to the right year frame. ------------------------------

table2_datayears <- table2_dataraw |>
  filter(year > 1968,
         minyear < 2011)

# Check against Trounstine's observations
nrow(table2_datayears)

# check against Trounstine's cities
table2_datayears |>
  summarize(
    cities = n_distinct(incuplace98, na.rm = TRUE)
  )