# This exploratory code attempts to reduce the number of missing values from the replication

# Load Libraries ----------------------------------------------------------

library(tidyverse)
library(fixest) # testing model 1 with fixed effects
library(modelsummary)
library(here)
library(broom)

# 2 Load in the data. -----------------------------------------------------

table2_datayears <- read_csv(here("data", "clean", "table2_datayears.csv"))


# Locate the Source of Missingness ----------------------------------------

my_data |>
  filter(
    year > 1968,
    minyear < 2011,
    is.na(incuplace98)
  ) |>
  group_by(incuplace98) |>
  summarize(
    observations = n(),
    unique_geo_ids = n_distinct(geo_id2, na.rm = TRUE),
    unique_citynames = n_distinct(cityname, na.rm = TRUE),
    unique_places = n_distinct(place, na.rm = TRUE)
  )

missing_geo <- my_data |>
  filter(
    year > 1968,
    minyear < 2011,
    is.na(incuplace98)
  ) |>
  pull(geo_id2) |>
  na.omit() |>
  unique()

identified_geo <- my_data |>
  filter(
    year > 1968,
    minyear < 2011,
    !is.na(incuplace98)
  ) |>
  pull(geo_id2) |>
  na.omit() |>
  unique()

length(intersect(missing_geo, identified_geo))

id_mapping <- my_data |>
  filter(
    year > 1968,
    minyear < 2011,
    !is.na(incuplace98),
    !is.na(geo_id2)
  ) |>
  group_by(geo_id2) |>
  summarize(
    n_city_ids = n_distinct(incuplace98),
    .groups = "drop"
  )

id_mapping |>
  count(n_city_ids)

# Create municipality identifier lookup
city_lookup <- my_data |>
  filter(
    !is.na(incuplace98),
    !is.na(geo_id2)
  ) |>
  distinct(geo_id2, incuplace98)

# Examine missing identifiers
missing_ids <- my_data |>
  filter(
    year > 1968,
    minyear < 2011,
    is.na(incuplace98)
  )

# Match missing observations to known municipality IDs
recovered_ids <- missing_ids |>
  left_join(
    city_lookup,
    by = "geo_id2",
    suffix = c("", "_recovered")
  )
glimpse(recovered_ids)
nrow(recovered_ids)
summary(recovered_ids$incuplace98_recovered)
sum(!is.na(recovered_ids$incuplace98_recovered))

# create a table  of the recovered IDs
recovered_ids |>
  summarize(
    total_missing = n(),
    recovered = sum(!is.na(incuplace98_recovered)),
    still_missing = sum(is.na(incuplace98_recovered)),
    perecent_recovered = round(
      100* recovered / total_missing,
      2
    )
  )

# Rerun regressions with new values to determine effect size on es --------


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