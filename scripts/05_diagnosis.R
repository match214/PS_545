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
library(ggfortify)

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

# Generate Diagnostic Plots -----------------------------------------------
# extaract metrics from fixest model
fitted_vals <- fitted(model_1_fe)
residuals_raw <- residuals(model_1_fe)

# calculate standardized residuals
std_residuals <- residuals_raw/sd(residuals_raw)
sqrt_abs_std_resids <- sqrt(abs(std_residuals))

# sub-sample 5,000 observations for fast rendering
set.seed(123)
sub_ids <- sample(length(fitted_vals), min(5000, length(fitted_vals)))

# diagnostics with sampled model
sample_data <- table2_datayears[sub_ids, ]

# create sample model
model_1_sam <- lm(pctnhwht_cityi ~ fairhousingimp_v1 + factor(incuplace98) + factor(year), data = sample_data
)
# save the diagnostics plots
png(filename = here("output", "diagnostic_plots.png"), 
                    width = 1200, 
                    height = 1200, 
                    res = 150
)
# set up a standard 2x2 layout panel for viewing diagnostics
par(mfrow = c(2,2))

# plot1: residuals vs. fitted values diagnostic plot
plot(model_1_sam)
par(mfrow = c(1, 1))
max(cooks.distance(model_1_sam))
dev.off()
# reset layout

par(mfrow = c(1,1))

# test for heterosketasticity
# Get squared residuals and fitted values
table2_datayears$resid_sq <- residuals(model_1_fe, na.rm = FALSE)^2
table2_datayears$y_hat <- fitted(model_1_fe, na.rm = FALSE)
# run hetero regression model
hetero_test_model <- feols(resid_sq ~ y_hat, cluster = ~incuplace98, data = table2_datayears)
hetero_test <- summary(hetero_test_model)
# save summary of hetero test
hetero_co_df <- as.data.frame(hetero_test_model$coeftable)
hetero_co_df$term <- rownames(hetero_co_df)
hetero_co_df <- hetero_co_df[, c("term", "Estimate", "Std. Error", "t value", "Pr(>|t|)")]
write_csv(hetero_co_df, here("output", "hetero_test.csv"))

# test for influence
# get standard residuals
residuals_aligned <- residuals(model_1_fe, na.rm = FALSE)
table2_datayears$std_residuals <- residuals_aligned / sd(residuals_aligned, na.rm = TRUE)
# clean datase omitting extreme values (beyond 3 stds)
clean_data <- subset(table2_datayears, abs(std_residuals) <=3.5)
# refit model
model_1_fe_refit <- feols(pctnhwht_cityi ~ fairhousingimp_v1 | incuplace98 + year, data = clean_data)
modelsummary(list(model_1_fe, model_1_fe_refit))
influence_comparison <- list(
"Full Model" = model_1_fe,
"Refit (No Outliers" = model_1_fe_refit
)
saveRDS(influence_comparison, file = here("output", "influence_comparison.rds"))

# plot the variables with a sample
iv_plot_df <- data.frame(
  iv = table2_datayears$fairhousingimp_v1[sub_ids], 
  resids = residuals_raw[sub_ids]
)
plot_iv <- ggplot(iv_plot_df,
                  aes(x = iv,
                      y = resids)
)+
  geom_point(alpha = .5, color = "gray", size = 1.5
  )+
  geom_hline(yintercept = 0, 
            linetype = "dashed",
            color = "red",
            linewidth = .8
  )+
  geom_smooth(method = "loess",
              color = "blue",
              se = FALSE,
              formula = y ~ x,
              linewidth = 1
  )+
  labs(
    title = "Residuals vs Fair Housing Implementation",
    x = "Fair Housing Implementation",
    y = "Residuals"
  )+
  theme_minimal()

ggsave(
  filename = here("output", "plot_iv.png"),
  plot = plot_iv,
  width = 8,
  height = 5,
  dpi = 150
)


# Compare Model to Specification ------------------------------------------
# combine model 2
specification_list <-list(
  "Original Model with Full Controls" = model_2_fe,
  "Specified Model with Omitted Controls" = model_2_spec
)
saveRDS(specification_list, file = here("output", "specification_comparison.RDS"))
