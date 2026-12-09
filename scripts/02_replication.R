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
library(modelsummary) # get summaries of multiple lm


# 2 Load in the data. -----------------------------------------------------

table2_datayears <- read_csv(here("data", "clean", "table2_datayears.csv"))

# 3 Build the OLS model 1. -----------------------------------------------
# DV = percent white, IV = fair housing imp, need to factor city and year for fixed effects
# Trounstine Table 2 Model 1
# fixed effects linear model
# this model using the fixest feols() function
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
# 4a fixed effects linear model
# this model using the fixest feols() function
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

# create an output of the models to be referenced later
replication_models <- list(
  "Model 1" = model_1_fe,
  "Model 2" = model_2_fe
)

modelsummary(
  replication_models,
  output = here(
    "output",
    "table2_replication.html"
  )
)
# create a summary of the replication information to be used for part 3
replication_summary <- tibble(
  Model = c(
    "Model 1",
    "Model 2"),
  Observations = c(
    nobs(model_1_fe),
    nobs(model_2_fe)
  ),
  Cities = c(
    model_1_fe$fixef_sizes["incuplace98"],
    model_2_fe$fixef_sizes["incuplace98"]
  )
)

# save replication summary for later
write_csv(replication_summary,here("output","replication_summary.csv"
)
)

# create a summary of the missing values
missingness <- tibble(
  Variable = names(table2_datayears),
  Missing = colSums(is.na(table2_datayears))
) |>
  filter(Missing > 0) |>
  mutate(
  Metric = case_when(
    Variable == "incuplace98" ~ "Cities Identifier",
    Variable == "pctrenter_cityi" ~"City Renter Population %",
    Variable == "pctwlth_city2i" ~ "City Wealty %",
    Variable == "logpop" ~  "City Population (Logged)",
    Variable == "homevali" ~  "City Average Homevalue",
    Variable == "pct_vacanti" ~  "City Vacant Housing Units %",
    TRUE ~ Variable
  )
) |>
  select(Metric, Variable, Missing)

#save missing table output
write_csv(missingness, here("output", "missingness.csv")
)


missing_ids <- table2_datayears |>
  filter(is.na(incuplace98))
missing_ids |>
  count(year)
missing_ids |>
  summarize(
    observations = n(),
    treated = sum(fairhousingimp_v1 == 1, na.rm = TRUE),
    untreated = sum(fairhousingimp_v1 == 0, na.rm = TRUE)
  )

