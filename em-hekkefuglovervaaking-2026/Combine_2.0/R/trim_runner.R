# R/trim_runner.R
# Runs the TRIM model, extracts all results, saves per-species output files,
# and provides the top-level process_species() coordinator.

# ---------------------------------------------------------------------------
# run_trim
# Wraps rtrim::trim() with error handling.
# Returns the trim result object, or NULL on failure.
# ---------------------------------------------------------------------------
run_trim <- function(trim_data, icv) {
  result <- tryCatch(
    trim(count ~ site + time, data = trim_data, weights = "weight",
         model = 2, changepoints = "all", autodelete = TRUE,
         covin = icv),
    error = warning
  )
  if (!inherits(result, "trim")) return(NULL)
  result
}

# ---------------------------------------------------------------------------
# extract_trim_results
# Extracts totals, indices, covariance matrix, and model summary statistics
# from a trim result object.
# Returns: list(tt_indices, arg_output, covmatrix, max_year)
# ---------------------------------------------------------------------------
extract_trim_results <- function(result, base_year, year_from, trim_data) {

  slopes_imputed           <- overall(result, which = "imputed")
  slopes_subperiod_imputed <- overall(result, which = "imputed",
                                      changepoints = year_from)
  slopes_subperiod_fitted  <- overall(result, which = "fitted",
                                      changepoints = year_from)

  tt      <- totals(result, which = "both")
  indices <- if (min(trim_data$time) < base_year) {
    index(result, which = "both", base = base_year)
  } else {
    index(result, which = "both")
  }
  indices$time <- NULL
  tt_indices   <- cbind(tt, indices)
  colnames(tt_indices) <- c(
    "Year", "TT_model", "TT_model_SE",
    "TT_imputed", "TT_imputed_SE",
    "Index_model", "Index_model_SE",
    "Index_imputed", "Index_imputed_SE"
  )

  covmatrix <- vcov(result)

  counts <- tt_indices[, "TT_imputed"]

  arg_output <- data.frame(
    N_sites                          = result$nsite,
    N_time_values                    = result$ntime,
    N_observed_zero_counts           = sum(counts == 0),
    N_observed_positive_counts       = sum(counts > 0),
    N_missing_counts                 = sum(is.na(counts)),
    N_counts_total                   = sum(counts > 0),
    Base_year_first_year             = base_year,
    Base_year_last_year              = base_year,
    Changepoints                     = paste(result$changepoints, collapse = "-"),
    Overdispersion                   = NA_real_,
    Serial_correlation               = NA_real_,
    Slope_imputed_mul                = slopes_imputed$slope$mul,
    Slope_imputed_mul_SE             = slopes_imputed$slope$se_mul,
    Slope_imputed_classification     = slopes_imputed$slope$meaning,
    Year_from                        = year_from,
    Slope_from_imputed_mul           = slopes_subperiod_imputed$slope$mul[
                                         slopes_subperiod_fitted$slope$from == year_from],
    Slope_from_imputed_mul_SE        = slopes_subperiod_imputed$slope$se_mul[
                                         slopes_subperiod_fitted$slope$from == year_from],
    Slope_from_imputed_classification = slopes_subperiod_imputed$slope$meaning[
                                         slopes_subperiod_imputed$slope$from == year_from],
    stringsAsFactors = FALSE
  )

  list(
    tt_indices = tt_indices,
    arg_output = arg_output,
    covmatrix  = covmatrix,
    max_year   = max(trim_data$time)
  )
}

# ---------------------------------------------------------------------------
# save_species_outputs
# Writes the three per-species CSV files to output_path.
# Returns (invisibly) a named vector of the three file paths written.
# ---------------------------------------------------------------------------
save_species_outputs <- function(tt_indices, arg_output, covmatrix,
                                 species_code, country_code, output_path) {

  f_tt  <- file.path(output_path, paste0(species_code, "_1_", country_code, "_indices_TT.csv"))
  f_arg <- file.path(output_path, paste0(species_code, "_1_", country_code, "_arg_output.csv"))
  f_ocv <- file.path(output_path, paste0(species_code, "_1_", country_code, "_ocv.csv"))

  write.table(tt_indices,  file = f_tt,  dec = ".", sep = ";", row.names = FALSE)
  write.table(arg_output,  file = f_arg, dec = ".", sep = ";", row.names = FALSE)
  write.table(covmatrix,   file = f_ocv, dec = ".", sep = ";", row.names = FALSE)

  invisible(c(indices_TT = f_tt, arg_output = f_arg, ocv = f_ocv))
}

# ---------------------------------------------------------------------------
# process_species
# Top-level coordinator for a single species × country combination.
# Calls read_scheme_files -> compute_overlap -> determine_weighting_scheme
#   -> build_trim_input -> run_trim -> extract_trim_results
#   -> save_species_outputs.
# Returns the extracted results list, or NULL if TRIM failed.
# ---------------------------------------------------------------------------
process_species <- function(species_code, country_code, schemes_df,
                            sp_countries, config) {

  scheme <- schemes_df$Level1

  # 1. Read and classify scheme files
  scheme_data <- read_scheme_files(species_code, scheme,
                                   config$data_path, schemes_df)

  # 2. Overlapping / non-overlapping year sets
  overlap <- compute_overlap(scheme_data$old, scheme_data$new)

  # 3. Which scheme carries the reference population period?
  weighting_scheme <- determine_weighting_scheme(
    species_code, country_code, sp_countries,
    scheme_data$old, scheme_data$new
  )

  # 4. Build weighted TRIM input (may run a preliminary single-scheme model)
  trim_input <- build_trim_input(
    species_code, scheme_data, overlap,
    weighting_scheme, sp_countries,
    scheme, config$data_path
  )
  if (is.null(trim_input)) {
    message("  [skip] ", species_code, " — preliminary TRIM failed")
    return(NULL)
  }

  # 5. Main TRIM model
  result <- run_trim(trim_input$TimetotalsAllStrata, trim_input$icv)
  if (is.null(result)) {
    message("  [skip] ", species_code, " — main TRIM failed")
    return(NULL)
  }

  # 6. Extract results
  extracted <- extract_trim_results(
    result, config$base_year, config$year_from,
    trim_input$TimetotalsAllStrata
  )

  # 7. Save per-species files
  save_species_outputs(
    extracted$tt_indices, extracted$arg_output, extracted$covmatrix,
    species_code, country_code, config$output_path
  )

  extracted
}
