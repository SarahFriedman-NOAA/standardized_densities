#' Fit candidate linear models for a single species
#'
#' Fits up to five candidate linear models of increasing complexity to
#' log-transformed density data, conditional on data availability. Returns
#' a model comparison table with AIC, delta AIC, and AIC weights.
#'
#' @param dat A data frame containing columns: \code{density}, \code{region3},
#'   and \code{year}. Typically a nested slice from \code{clean_obs_data}.
#'
#' @return A data frame with one row per candidate model containing fit
#'   statistics from \code{broom::glance()}, plus \code{delta_AIC} and
#'   \code{weight} columns. Returns \code{NULL} if no models could be fit.
#'
#' @details Candidate models are:
#'   \itemize{
#'     \item \strong{null}: intercept only
#'     \item \strong{region}: additive region effect (requires >= 2 regions)
#'     \item \strong{year}: continuous year trend (requires >= 2 years)
#'     \item \strong{region_year}: additive region + year (requires both)
#'     \item \strong{interaction}: region x year interaction (requires >= 2
#'       years within every region)
#'   }
fit_species_models <- function(dat) {
  
  dat <- dat %>%
    mutate(
      log_density = log(density),
      region      = factor(region3)
    )
  
  n_regions <- n_distinct(dat$region)
  n_years   <- n_distinct(dat$year)
  
  # Evaluate conditions for model complexity once upfront
  has_regions      <- n_regions >= 2
  has_years        <- n_years >= 2
  has_region_years <- has_regions && all(
    dat %>%
      group_by(region) %>%
      summarise(n = n_distinct(year), .groups = "drop") %>%
      pull(n) >= 2
  )
  
  # Build named model list; NULL entries (unmet conditions) are dropped by compact()
  models <- list(
    null        = lm(log_density ~ 1,             data = dat),
    region      = if (has_regions)           lm(log_density ~ region,        data = dat),
    year        = if (has_years)             lm(log_density ~ year,          data = dat),
    region_year = if (has_regions && has_years) lm(log_density ~ region + year, data = dat),
    interaction = if (has_region_years)      lm(log_density ~ region * year, data = dat)
  ) %>%
    purrr::compact()
  
  if (length(models) == 0) return(NULL)
  
  # Return tidy model comparison table with AIC-based selection metrics
  map_dfr(models, broom::glance, .id = "model") %>%
    mutate(
      delta_AIC = AIC - min(AIC),
      weight    = exp(-0.5 * delta_AIC) / sum(exp(-0.5 * delta_AIC))
    ) %>%
    arrange(AIC)
}


#' Assign years to cross-validation folds
#'
#' Randomly assigns unique years to k folds for year-blocked cross-validation.
#' All observations from a given year fall in the same fold, preventing
#' temporal data leakage between training and test sets.
#'
#' @param dat A data frame containing a \code{year} column.
#' @param k Integer. Number of folds. If \code{k} exceeds the number of unique
#'   years, it is reduced to the number of unique years (leave-one-year-out).
#' @param seed Integer. Random seed for reproducible fold assignment.
#'   Default \code{123}.
#'
#' @return A tibble with columns \code{year} and \code{fold}, with one row
#'   per unique year.
make_year_folds <- function(dat, k, seed = 123) {
  years <- sort(unique(dat$year))
  k     <- min(k, length(years))
  set.seed(seed)
  tibble(
    year = years,
    fold = sample(rep(seq_len(k), length.out = length(years)))
  )
}


#' Year-blocked k-fold cross-validation for a single species
#'
#' Evaluates predictive performance of a single model formula using year-blocked
#' k-fold cross-validation. Observations are partitioned by year so that all
#' records from a given year are assigned to the same validation fold,
#' preventing temporal leakage.
#'
#' @param dat A data frame containing columns: \code{log_density},
#'   \code{year}, and \code{region} (factor). Typically a nested slice from
#'   \code{clean_obs_data} after log-transformation.
#' @param formula A model formula passed to \code{lm()}. Region-based
#'   formulas trigger additional checks to ensure all test regions appear
#'   in training data.
#' @param seed Integer. Random seed passed to \code{make_year_folds()} for
#'   reproducible fold assignment. Default \code{123}.
#'
#' @return A tibble with one row per observation in held-out folds, containing:
#'   \describe{
#'     \item{fold}{Fold index}
#'     \item{obs}{Observed log-density}
#'     \item{pred}{Predicted log-density from model fit on training data}
#'     \item{row}{Row index within fold, to prevent deduplication of identical values}
#'   }
#'   Returns \code{NULL} if fewer than 2 unique years are present.
#'
#' @details For species with <= 5 unique years, leave-one-year-out CV is used.
#'   For species with > 5 years, 5-fold CV is used. Folds are skipped when:
#'   \itemize{
#'     \item Training data contains fewer than 3 observations
#'     \item Test set is empty
#'     \item A region-based formula is used and the test fold contains regions
#'       absent from training data
#'   }
cv_by_species <- function(dat, formula, seed = 123) {
  
  n_years <- n_distinct(dat$year)
  if (n_years < 2) return(NULL)
  
  # Check once whether the formula uses region, to avoid redundant fold skipping
  # for simpler models (null, year-only) that don't require region coverage
  uses_region <- any(grepl("region", attr(terms(formula), "term.labels")))
  
  # Use leave-one-year-out for small datasets, 5-fold otherwise
  dat <- dat %>%
    left_join(
      make_year_folds(dat, k = if (n_years <= 5) n_years else 5, seed = seed),
      by = "year"
    )
  
  map_dfr(unique(dat$fold), function(f) {
    train <- filter(dat, fold != f)
    test  <- filter(dat, fold == f)
    
    # Skip fold if training data is too sparse or test set is empty
    if (nrow(train) < 3 || nrow(test) == 0) return(NULL)
    
    # For region-based models, skip folds where test regions are unseen in training
    if (uses_region) {
      if (length(setdiff(unique(test$region), unique(train$region))) > 0) return(NULL)
      train <- mutate(train, region = droplevels(region))
    }
    
    fit <- try(lm(formula, data = train), silent = TRUE)
    if (inherits(fit, "try-error")) return(NULL)
    
    # Return observed and predicted log-density with row index to prevent
    # accidental deduplication of identical values downstream
    tibble(
      fold = f,
      obs  = test$log_density,
      pred = predict(fit, newdata = test),
      row  = seq_len(nrow(test))
    )
  })
}