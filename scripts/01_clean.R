# This script loads in the data set and selects the data needed for modeling
# 1 Load the libraries. ---------------------------------------------------

library(tidyverse)
library(haven) # load in a stata file
library(fixest) # testing model 1 with fixed effects
library(broom) # get coefficients
library(here) # used to load files from the directory


# 2 Load in the data. -----------------------------------------------------

my_data <- read_dta(here("data", "raw", "FairHousing.dta"))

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


# Summarize the table -----------------------------------------------------
# provide information for diagnosis.Rmd
sample_summary <- tibble(
  Metric = c(
    "Raw Observations",
    "Filtered Observations",
    "Unique Municipalities"
    ),
  Value = c(
    nrow(my_data),
  nrow(table2_datayears),
  n_distinct(table2_datayears$incuplace98)
  )
)
# save the clean data
write.csv(table2_datayears,"data/clean/table2_datayears.csv")
write_csv(
  sample_summary,
  here("output", "sample_summary.csv")
)
