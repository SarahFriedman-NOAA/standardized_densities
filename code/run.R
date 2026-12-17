## ============================
## 1) Setup & Utilities
## ============================

# Ensure pacman is installed and loaded
if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")
library(pacman)

# Load CRAN packages (installs missing packages automatically)
p_load(
  tidyverse, janitor, readxl, lme4, broom.mixed, kableExtra, ggtext
)

# Load GitHub packages via pacman
p_load_gh(
  "afsc-gap-products/gapindex"
)

source("code/functions.R")


## ============================
## 2) Load & clean data
## ============================

# Observer data: 2004-2025, hauls where single species >= 90% of total weight
file_path <- "data/31-12-2004 to 01-01-2025_Observer Density Data.xlsx"

# Read all sheets, clean column names, and add species column based on sheet name
raw_obs_data <- excel_sheets(file_path) %>%
  lapply(function(sheet) {
    read_excel(file_path, sheet = sheet) %>%
      clean_names() %>%
      mutate(species = sheet) %>%
      select(nmfs_area:permit, species, year)
  }) %>%
  bind_rows() %>%
  mutate(
    region5 = case_when(
      nmfs_area %in% 509:524   ~ "EBS",
      nmfs_area %in% 620:640   ~ "GOA",
      nmfs_area == 610         ~ "eastern AI",
      nmfs_area == 541         ~ "central AI",
      nmfs_area %in% 542:543   ~ "western AI"
    ),
    region3 = ifelse(grepl("AI", region5), "AI", region5),
    species = ifelse(species %in% c("ATF", "ATF & Kam-ATF"), "ATF", species)
  )


# Remove pollock (non-empirical estimates), flag performance issues, and
# remove outliers (3 x IQR rule)
obs_data <- raw_obs_data %>%
  filter(species != "Pollock", !performance %in% c(2, 5)) %>%
  group_by(species) %>%
  mutate(
    Q1         = quantile(density, 0.25, na.rm = TRUE),
    Q3         = quantile(density, 0.75, na.rm = TRUE),
    IQR        = Q3 - Q1,
    is_outlier = density < (Q1 - 3 * IQR) | density > (Q3 + 3 * IQR)
  ) %>%
  filter(!is_outlier) %>%
  select(region3, year, density, species) %>%
  ungroup() 


# removing region/year combinations with fewer than 10 observations or only 1 year of data
clean_obs_data <- obs_data %>%
  group_by(species, region3) %>%
  filter(n() >= 10 & n_distinct(year) >= 2) %>%
  ungroup() 



## ============================
## 3) Model Fitting
## ============================

# Fit models for each species and extract AIC for model comparison
all_lm_models <- clean_obs_data %>%
  group_by(species) %>%
  nest() %>%
  mutate(model = map(data, fit_species_models)) %>%
  unnest(model) %>%
  group_by(species) %>%
  mutate(delta_AIC = AIC - min(AIC, na.rm = TRUE),
         delta_BIC = BIC - min(BIC, na.rm = TRUE)) %>%
  ungroup()


# Extract best model per species based on AIC
best_lm_models <- all_lm_models %>%
  group_by(species) %>%
  filter(delta_AIC == 0) %>%
  ungroup() %>%
  mutate(avg_decision = if_else(
    model == "null", "average across region/year", "stratify by region/year"
  ))



## ============================
## 4) K-fold cross validation
## ============================

model_formulas <- list(
  null            = log_density ~ 1,
  year            = log_density ~ year,
  region          = log_density ~ region,
  region_year     = log_density ~ region + year,
  interaction     = log_density ~ region * year
)


# Results of the k-folds cross validation
cv_results <- clean_obs_data %>%
  mutate(
    log_density = log(density),
    year        = as.numeric(year),
    region      = factor(region3)
  ) %>%
  filter(!is.na(log_density), !is.na(region), !is.na(year)) %>%
  group_by(species) %>%
  nest() %>%
  mutate(cv = map(data, function(dat) {
    map_dfr(names(model_formulas), function(m) {
      res <- cv_by_species(dat, formula = model_formulas[[m]])
      if (is.null(res) || nrow(res) == 0) return(NULL)
      mutate(res, model = m)
    })
  }))


# Summarized results of the cross validation
cv_summary <- cv_results %>%
  unnest(cv, keep_empty = TRUE) %>%
  distinct() %>%
  mutate(
    obs_density  = exp(obs),
    pred_density = exp(pred)
  ) %>%
  group_by(species, model) %>%
  summarise(
    mean_rmse          = sqrt(mean((obs - pred)^2, na.rm = TRUE)),
    sd_rmse            = sd(obs - pred, na.rm = TRUE),
    mean_mae           = mean(abs(obs - pred), na.rm = TRUE),
    bias               = mean(pred - obs, na.rm = TRUE),
    rmse_ratio         = mean_rmse / sd(obs),
    RMSE_density       = sqrt(mean((obs_density - pred_density)^2, na.rm = TRUE)),
    MAE_density        = mean(abs(obs_density - pred_density), na.rm = TRUE),
    MAE_perc           = mean(abs(obs_density - pred_density) / obs_density, na.rm = TRUE) * 100,
    MRE_density        = mean((pred_density - obs_density) / obs_density, na.rm = TRUE),
    bias_density       = mean(pred_density - obs_density, na.rm = TRUE),
    expected_error_pct = MAE_density / mean(obs_density, na.rm = TRUE) * 100,
    n_folds            = n_distinct(fold),
    .groups            = "drop"
  )



# Combining all modelling output into a single table 
all_model_output <- cv_summary %>%
  left_join(
    select(all_lm_models, species, model, delta_AIC, delta_BIC),
    by = c("species", "model")
  ) %>%
  group_by(species) %>%
  mutate(
    best_rmse = min(mean_rmse, na.rm = TRUE),
    rel_rmse  = mean_rmse / best_rmse
  ) %>%
  ungroup()


# Model output for just the null model by species
null_model_output <- all_model_output %>%
  filter(model == "null") %>%
  mutate(avg_decision = case_when(
    n_folds < 2              ~ "insufficient data",
    rmse_ratio <= 1.05 & delta_AIC <= 2 ~ "average across region/year",
    rmse_ratio <= 1.1  & delta_AIC <= 5 ~ "averaging likely reasonable",
    TRUE                     ~ "stratify by region/year"
  )) %>%
  select(species, model, avg_decision, delta_AIC, delta_BIC, rmse_ratio, expected_error_pct,
         MRE_density, RMSE_density, MAE_density, bias_density, n_folds) %>%
  distinct()


# Summary table of null model output
null_summ_table <- null_model_output %>%
  select(
    species, model, delta_AIC, delta_BIC, n_folds,
    RMSE     = RMSE_density,
    MAE      = MAE_density,
    MRE      = MRE_density,
    bias     = bias_density,
    expected_error_pct,
    decision = avg_decision
  ) %>%
  mutate(decision = if_else(
    expected_error_pct < 10, "averaging likely reasonable", decision
  ))

#   | Column         | Description                                     |
#   | -------------- | ----------------------------------------------- |
#   | `species`      | Species name                                    |
#   | `avg_decision` | Recommendation for averaging densities          |
#   | `delta_AIC`    | Difference in AIC from best model               |
#   | `RMSE`         | Root mean square error                          |  
#   | `rmse_ratio`   | RMSE / SD(log_density)                          |
#   | `mean_rmse`    | Mean RMSE from CV                               |
#   | `sd_rmse`      | SD of RMSE across folds                         |
#   | `mean_mae`     | Mean absolute error in log-density              |
#   | `MAE_perc`     | Mean absolute percentage error (%)              |
#   | `MRE`          | Mean relative error (systematic over/under)     |
#   | `bias`         | Average bias (predicted - observed log-density) |
#   | `n_folds`      | Number of CV folds used                         |



## ============================
## 5) Regional Deep-Dive (POP, P.cod, Atka)
## ============================

## investigating POP/Atka/Pcod a bit more here....
region_cv_summary <- clean_obs_data %>%
  filter(species %in% c("POP", "P.cod", "Atka")) %>%
  group_by(species, region3) %>%
  summarise(
    mean_density       = mean(density, na.rm = TRUE),
    sd_density         = sd(density, na.rm = TRUE),
    cv_pct             = sd_density / mean_density * 100,
    expected_error_pct = mean(abs(density - mean_density), na.rm = TRUE) / mean_density * 100,
    n_years            = n_distinct(year),
    n_obs              = n(),
    .groups            = "drop"
  ) %>%
  arrange(species, region3)



## ============================
## 6) Combining flatfish deep dive
## ============================

# 1. Clean and process aggregated flatfish data
ff_data <- read_excel(path = "data/combined_flatfish_observer_density_data.xlsx") %>%
  clean_names() %>%
  mutate(
    region3 = case_when(
      nmfs_area %in% 509:524          ~ "EBS",
      nmfs_area %in% 620:640          ~ "GOA",
      nmfs_area %in% c(541:543, 610)  ~ "AI"
    )
  ) %>%
  mutate(
    Q1         = quantile(density, 0.25, na.rm = TRUE),
    Q3         = quantile(density, 0.75, na.rm = TRUE),
    IQR        = Q3 - Q1,
    is_outlier = density < (Q1 - 3 * IQR) | density > (Q3 + 3 * IQR)
  ) %>%
  filter(!is_outlier) %>%
  select(region3, year, density) %>%
  filter(!is.na(density), !is.na(region3), !is.na(year)) %>%
  mutate(species = "Combined_Flatfish")

# 2. Evaluate performance of the combined dataset using the Section 3 & 4 framework
ff_prepared <- ff_data %>%
  mutate(
    log_density = log(density),
    year        = as.numeric(year),
    region      = factor(region3)
  )

# Fit linear models for combined flatfish
ff_lm_models <- fit_species_models(ff_prepared) %>%
  mutate(
    species   = "Combined_Flatfish",
    delta_AIC = AIC - min(AIC, na.rm = TRUE),
    delta_BIC = BIC - min(BIC, na.rm = TRUE)
  )

# Run Cross-Validation for combined flatfish
ff_cv_results <- map_dfr(names(model_formulas), function(m) {
  res <- cv_by_species(ff_prepared, formula = model_formulas[[m]])
  if (is.null(res) || nrow(res) == 0) return(NULL)
  mutate(res, model = m, species = "Combined_Flatfish")
})

# Summarize combined flatfish cross-validation metrics
ff_cv_summary <- ff_cv_results %>%
  distinct() %>%
  mutate(
    obs_density  = exp(obs),
    pred_density = exp(pred)
  ) %>%
  group_by(species, model) %>%
  summarise(
    mean_rmse          = sqrt(mean((obs - pred)^2, na.rm = TRUE)),
    sd_rmse            = sd(obs - pred, na.rm = TRUE),
    mean_mae           = mean(abs(obs - pred), na.rm = TRUE),
    bias               = mean(pred - obs, na.rm = TRUE),
    rmse_ratio         = mean_rmse / sd(obs),
    RMSE_density       = sqrt(mean((obs_density - pred_density)^2, na.rm = TRUE)),
    MAE_density        = mean(abs(obs_density - pred_density), na.rm = TRUE),
    MAE_perc           = mean(abs(obs_density - pred_density) / obs_density, na.rm = TRUE) * 100,
    MRE_density        = mean((pred_density - obs_density) / obs_density, na.rm = TRUE),
    bias_density       = mean(pred_density - obs_density, na.rm = TRUE),
    expected_error_pct = MAE_density / mean(obs_density, na.rm = TRUE) * 100,
    n_folds            = n_distinct(fold),
    .groups            = "drop"
  ) 



## ============================
## 7) Figures & Tables
## ============================

source("code/figures.R")
source("code/tables.R")
