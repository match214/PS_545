# This script diagnosis the causal argument and specification 
# outputs generated for diagnosis.RMD
#sample_summary.csv
#outcome_histogram.png
#treatment_histogram.png
#treatment_scatterplot.png
#diagnostic_plots.png
#residuals_treatment.png
#cooks_distance.png
#model_comparison.csv

# Load Libraries ----------------------------------------------------------

library(tidyverse)
library(fixest) # testing model 1 with fixed effects
library(modelsummary)
library(here)

# 2 Load in the data. -----------------------------------------------------

table2_datayears <- read_csv(here("data", "clean", "table2_datayears.csv"))


# Sample Description ------------------------------------------------------
# total observations
model_sample <- table2_datayears |>
  select(
    pctnhwht_cityi,
    fairhousingimp_v1,
    pctrenter_cityi,
    pctwlth_city2i,
    logpop,
    homevali,
    pct_vacanti,
    incuplace98,
    year
  )

model_sample_cc <- model_sample |>
  drop_na()

nrow(model_sample)
nrow(model_sample_cc)

setdiff(
  unique(model_sample$incuplace98),
  unique(model_sample_cc$incuplace98)
)

colSums(is.na(model_sample))

unique_cities <- n_distinct(table2_datayears$incuplace98)

cities_before <- n_distinct(model_sample$incuplace98)

cities_after <- n_distinct(model_sample_cc$incuplace98)

cities_before
cities_after

cities_before - cities_after

summary(table2_datayears)

analysis_sample <- model_sample |>
  drop_na()

model_1_fe <- feols(
  pctnhwht_cityi ~ fairhousingimp_v1 |
    incuplace98 + year,
  data = analysis_sample
)

model_2_fe <-feols(pctnhwht_cityi ~ fairhousingimp_v1  +
                     pctrenter_cityi +
                     pctwlth_city2i +
                     logpop +
                     homevali +
                     pct_vacanti |
                     incuplace98 + year,
                   data = analysis_sample
)

model_2_spec_fe <-feols(pctnhwht_cityi ~ fairhousingimp_v1  +
                     pctrenter_cityi +
                     pctwlth_city2i +
                     logpop |
                     incuplace98 + year,
                   data = analysis_sample
)

models <- list(
  "Model 1" = model_1_fe,
  "Model 2" = model_2_fe,
  "Specification Probe" = model_2_spec_fe
)


sample_summary.csv
outcome_histogram.png
treatment_histogram.png
treatment_scatterplot.png
diagnostic_plots.png
residuals_treatment.png
cooks_distance.png
model_comparison.csv