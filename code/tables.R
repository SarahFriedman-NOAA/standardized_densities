# ── Shared lookup tables ────────────────────────────────────────────────────
species_labels <- c(
  "ATF"      = "Arrowtooth/Kamchatka flounder<br><span style='font-style:italic; font-family: Arial, sans-serif;'>Atheresthes</span> sp.",
  "YFS"      = "Yellowfin sole<br><span style='font-style:italic; font-family: Arial, sans-serif;'>Limanda aspera</span>",
  "Rocksole" = "Northern/Southern rock sole<br><span style='font-style:italic; font-family: Arial, sans-serif;'>Lepidopsetta</span> sp.",
  "Atka"     = "Atka mackerel<br><span style='font-style:italic; font-family: Arial, sans-serif;'>Pleurogrammus monopterygius</span>",
  "Dusky"    = "Dusky rockfish<br><span style='font-style:italic; font-family: Arial, sans-serif;'>Sebastes variabilis</span>",
  "G.Gren"   = "Giant grenadier<br><span style='font-style:italic; font-family: Arial, sans-serif;'>Albatrossia pectoralis</span>",
  "NRF"      = "Northern rockfish<br><span style='font-style:italic; font-family: Arial, sans-serif;'>Sebastes polyspinis</span>",
  "P.cod"    = "Pacific cod<br><span style='font-style:italic; font-family: Arial, sans-serif;'>Gadus macrocephalus</span>",
  "POP"      = "Pacific ocean perch<br><span style='font-style:italic; font-family: Arial, sans-serif;'>Sebastes alutus</span>"
)

flatfish_label <- "Flatfishes<sup>1</sup>"
flatfish_species <- c("ATF", "YFS", "Rocksole")

model_order <- c("Null", "Region", "Year", "Region + Year", "Region * Year")
model_labels <- c(
  "null"        = "Null",
  "region"      = "Region",
  "year"        = "Year",
  "region_year" = "Region + Year",
  "interaction" = "Region * Year"
)

# ── Shared kable styling function ───────────────────────────────────────────
save_html_kable <- function(k, path) {
  k %>%
    kableExtra::kable_styling(full_width = FALSE) %>%
    kableExtra::save_kable(path)
}

# ── Table 1: Data summary ────────────────────────────────────────────────────
clean_obs_data %>%
  mutate(species = recode(species, !!!species_labels)) %>%
  group_by(species, region3) %>%
  summarise(
    n_obs          = n(),
    n_years        = n_distinct(year),
    mean_density   = round(mean(density, na.rm = TRUE), 2),
    sd_density     = round(sd(density, na.rm = TRUE), 2),
    cv_pct         = round(sd_density / mean_density * 100, 2),
    median_density = round(median(density, na.rm = TRUE), 2),
    ci_lower       = round(mean_density - 1.96 * sd_density / sqrt(n_obs), 2),
    ci_upper       = round(mean_density + 1.96 * sd_density / sqrt(n_obs), 2),
    .groups        = "drop"
  ) %>%
  arrange(species) %>%
  select(Species = species, Region = region3, `n<sub>years</sub>` = n_years,
         `n<sub>obs</sub>` = n_obs, Average = mean_density, SD = sd_density,
         `CV (%)` = cv_pct, Median = median_density,
         `95% CI Lower` = ci_lower, `95% CI Upper` = ci_upper) %>%
  knitr::kable(booktabs = TRUE, format = "html", escape = FALSE, align = "l") %>%
  kableExtra::collapse_rows(1, valign = "top") %>%
  save_html_kable("outputs/data_summary_table.png")


# ── Table 2: Pooled density estimates ───────────────────────────────────────
clean_obs_data %>%
  filter(
    !(species == "POP" & year < 2016)
  ) %>%
  mutate(species = recode(species,
                          !!!setNames(rep(flatfish_label, 3), flatfish_species),
                          "Atka"  = "Atka mackerel (<span style='font-style:italic; font-family: Arial, sans-serif;'>Pleurogrammus monopterygius</span>)",
                          "Dusky" = "Dusky rockfish (<span style='font-style:italic; font-family: Arial, sans-serif;'>Sebastes variabilis</span>)",
                          "G.Gren"= "Giant grenadier (<span style='font-style:italic; font-family: Arial, sans-serif;'>Albatrossia pectoralis</span>)",
                          "NRF"   = "Northern rockfish (<span style='font-style:italic; font-family: Arial, sans-serif;'>Sebastes polyspinis</span>)",
                          "P.cod" = "Pacific cod (<span style='font-style:italic; font-family: Arial, sans-serif;'>Gadus macrocephalus</span>)",
                          "POP"   = "Pacific ocean perch (<span style='font-style:italic; font-family: Arial, sans-serif;'>Sebastes alutus</span>)"
                          )) %>%
  group_by(species) %>%
  summarise(
    mean_density = round(mean(density, na.rm = TRUE), 3),
    sd_density   = round(sd(density, na.rm = TRUE), 2),
    n_obs        = as.character(n()),
    .groups      = "drop"
  ) %>%
  mutate(density_summary = paste0(mean_density, " (", sd_density, ")")) %>%
  bind_rows(tibble(
    species = "Walleye pollock (<span style='font-style:italic; font-family: Arial, sans-serif;'>Gadus chalcogrammus</span>)",
    density_summary = "0.98<sup>2</sup>",
    n_obs           = "-"
  )) %>%
  arrange(species) %>%
  select(Species = species, `Mean Density (SD)` = density_summary,
         `No. of Observations` = n_obs) %>%
  knitr::kable(booktabs = TRUE, format = "html", escape = FALSE,
               align = c("l", "l", "l")) %>%
  kableExtra::row_spec(0, bold = TRUE) %>%
  kableExtra::footnote(
    number = c(
      "<span style='font-size:85%;'>Flatfishes include aggregated observations of arrowtooth/Kamchatka flounder, northern/southern rock sole, and yellowfin sole.</span>",
      "<span style='font-size:85%;'>Pollock density estimate is based on previously published standard values reported by Dorn <span style='font-style:italic; font-family: Arial, sans-serif;'>et al.</span> (1997).</span>"
    ),
    general_title = "",
    escape = FALSE
  ) %>%
  save_html_kable("outputs/density_table.png")


# ── Table 3: Null model results ──────────────────────────────────────────────
null_summ_table %>%
  mutate(
    species           = recode(species, !!!species_labels),
    across(c(RMSE, MAE, MRE, bias), ~ round(.x, 3)),
    across(c(delta_AIC, delta_BIC), ~ round(.x, 2)),
    expected_error_pct = round(expected_error_pct, 1)
  ) %>%
  arrange(species) %>%
  select(Species = species, `ΔAIC` = delta_AIC, `ΔBIC` = delta_BIC, `n<sub>folds</sub>` = n_folds,
         RMSE, MAE, MRE, Bias = bias, `Expected Error (%)` = expected_error_pct) %>%
  knitr::kable(booktabs = TRUE, format = "html", escape = FALSE, align = "l") %>%
  save_html_kable("outputs/null_lm_model_results.png")


# ── Table 4: All LM model results ───────────────────────────────────────────────
all_lm_models %>%
  select(-data) %>%
  mutate(
    across(c(statistic, sigma, logLik, AIC, delta_AIC, delta_BIC), ~ round(.x, 2)),
    across(c(r.squared, weight, p.value), ~ round(.x, 3)),
    species = recode(species, !!!species_labels),
    model   = recode(model, !!!model_labels),
    model   = factor(model, levels = model_order)
  ) %>%
  arrange(species, model) %>%
  select(Species = species, Model = model, df, `r<sup>2</sup>` = r.squared,
         σ = sigma, AIC, `ΔAIC` = delta_AIC, `AIC weight` = weight, `ΔBIC` = delta_BIC) %>%
  knitr::kable(booktabs = TRUE, format = "html", escape = FALSE, align = "l") %>%
  kableExtra::collapse_rows(1, valign = "top") %>%
  save_html_kable("outputs/all_lm_model_results.png")


# ── Table 5: All model results ───────────────────────────────────────────────
all_model_output %>%
  mutate(
    across(c(delta_AIC, delta_BIC, expected_error_pct), ~ round(.x, 2)),
    across(c(rmse_ratio, RMSE_density, MAE_density, MRE_density, bias_density), ~ round(.x, 3)),
    species = recode(species, !!!species_labels),
    model   = recode(model, !!!model_labels),
    model   = factor(model, levels = model_order)
  ) %>%
  arrange(species, model) %>%
  select(Species = species, Model = model, `ΔAIC` = delta_AIC, `ΔBIC` = delta_BIC,
         `Exp. Error %` = expected_error_pct, `RMSE Ratio` = rmse_ratio,
         `RMSE Density` = RMSE_density, `MAE Density` = MAE_density, `MRE Density` = MRE_density,
         `Bias Density` = bias_density) %>%
  knitr::kable(booktabs = TRUE, format = "html", escape = FALSE, align = "l") %>%
  kableExtra::collapse_rows(1, valign = "top") %>%
  save_html_kable("outputs/all_model_results.png")


# ── Table 6: Combined flatfishes -- all model results ───────────────────────────────────────────────

ff_cv_summary %>%
  left_join(
    select(ff_lm_models, model, delta_AIC, delta_BIC),
    by = c("model")
  ) %>%
  mutate(
    best_rmse = min(mean_rmse, na.rm = TRUE),
    rel_rmse  = mean_rmse / best_rmse,
    across(c(delta_AIC, delta_BIC, expected_error_pct), ~ round(.x, 2)),
    across(c(rmse_ratio, RMSE_density, MAE_density, MRE_density, bias_density), ~ round(.x, 3)),
    model   = recode(model, !!!model_labels),
    model   = factor(model, levels = model_order)
  )  %>%
  arrange(model) %>%
  select(Model = model, `ΔAIC` = delta_AIC, `ΔBIC` = delta_BIC,
         `Exp. Error %` = expected_error_pct, `RMSE Ratio` = rmse_ratio,
         `RMSE Density` = RMSE_density, `MAE Density` = MAE_density, `MRE Density` = MRE_density,
         `Bias Density` = bias_density) %>%
  knitr::kable(booktabs = TRUE, format = "html", escape = FALSE, align = "l") %>%
  kableExtra::collapse_rows(1, valign = "top") %>%
  save_html_kable("outputs/flatfish_model_results.png")


