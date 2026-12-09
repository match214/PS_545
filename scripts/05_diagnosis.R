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


# 3 Summarize missingness discrepancy -------------------------------------

# Match missing observations to known municipality IDs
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
recovery_summary <- recovered_ids |>
  summarize(
    total_missing = n(),
    recovered = sum(!is.na(incuplace98_recovered)),
    still_missing = sum(is.na(incuplace98_recovered)),
    perecent_recovered = round(
      100* recovered / total_missing,
      2
    )
  )

write_csv(
  recovery_summary,
  here("output", "recovery_summary.csv")
)

# Visualize the Data ------------------------------------------------------

# outcome histogram
outcome_histogram <- ggplot(
  table2_datayears,
  aes(x = pctnhwht_cityi)
)+
  geom_histogram(
    binwidth = .025,
    fill = "gray",
    colour = "white",
    na.rm = TRUE
  )+
  labs(title = "Distribution of Municipal White Population Share",
       x = "Non-Hispanic White Population Share",
       y = "Municipality-Year Observations"
  )+
  theme_minimal()
# save outcome histogram
ggsave(here("output", "outcome_histogram.png"),
outcome_histogram,
width = 8,
height = 5,
dpi = 300
)

# treatment histogram
treatment_histogram <- ggplot(
  table2_datayears,
  aes(x = fairhousingimp_v1)
)+
  geom_histogram(
    binwidth = 1,
    fill = "gray",
    colour = "white",
    na.rm = TRUE
  )+
  labs(title = "Distribution of Fair Housing Litigation",
       x = "FHA Litigation (0 = NO, 1 = Yes",
       y = "Municipality-Year Observations"
  )+
  theme_minimal()
# save outcome histogram
ggsave(here("output", "treatment_histogram.png"),
       treatment_histogram,
       width = 8,
       height = 5,
       dpi = 300
)

# treatment and outcome scatterplot
treatment_scatterplot <- ggplot(
  table2_datayears,
  aes(
    x= fairhousingimp_v1,
    y = pctnhwht_cityi
  )
)+
  geom_jitter(
    width = .15,
    height = 0,
    alpha = .05,
    color = "gray",
  )+
  scale_x_continuous(
    breaks = c(0,1),
    labels = c("No Litigation", "Litigation")
  )+
  labs(
    title = "FHA Litigation and Municipal White Population Share",
    x = "Fair Housing Act Litigation",
    y = "Non-Hispanic White Population Share"
  )+
  theme_minimal()
# save treatment scatterplot
ggsave(
  here("output","treatment_scatterplot.png"),
  plot = treatment_scatterplot,
  width = 8,
  height = 5,
  dpi = 300
)
treatment_scatterplot.png
diagnostic_plots.png
residuals_treatment.png
cooks_distance.png
model_comparison.csv