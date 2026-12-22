# R/weighting.R
# Population-based weight calculation and assembly of the TRIM input data
# frame. sp_countries is never modified here — it is treated as read-only.

# ---------------------------------------------------------------------------
# load_ocv_matrices
# Reads the _ocv.csv covariance matrix files for each scheme stratum and
# returns them as a list of unnamed matrices (required by rtrim::trim).
# ---------------------------------------------------------------------------
load_ocv_matrices <- function(species_code, scheme_vector, data_path) {
  lapply(scheme_vector, function(st) {
    fname <- file.path(data_path, paste0(species_code, "_1_", st, "_ocv.csv"))
    unname(as.matrix(read.table(fname, header = TRUE, sep = ";", dec = ".")))
  })
}

# ---------------------------------------------------------------------------
# compute_weight_for_scheme
# Calculates (mean_pop / 2) / mean_TT for a scheme using the population
# reference data from sp_countries.
# Used when sp_countries contains a real entry for this stratum.
# ---------------------------------------------------------------------------
compute_weight_for_scheme <- function(species_code, stratum_code,
                                      scheme_df, sp_countries) {
  row <- subset(sp_countries,
                sp_countries$Species_number == species_code &
                sp_countries$Stratum_number == stratum_code)

  tt_window <- subset(scheme_df,
                      scheme_df$time >= row$Population_years_min &
                      scheme_df$time <= row$Population_years_max)

  (row$Population_geom_mean / 2) / mean(tt_window$count)
}

# ---------------------------------------------------------------------------
# compute_weight_from_imputed
# Calculates (mean_tt / 2) / mean_TT for the scheme whose population
# estimate was imputed from the overlap window of the first TRIM run.
# overlap_window is the list returned by select_overlap_window().
# ---------------------------------------------------------------------------
compute_weight_from_imputed <- function(scheme_df, overlap_window) {
  tt_window <- subset(scheme_df,
                      scheme_df$time >= overlap_window$min_ov_year &
                      scheme_df$time <= overlap_window$max_ov_year)
  (overlap_window$mean_tt / 2) / mean(tt_window$count)
}

# ---------------------------------------------------------------------------
# build_trim_input
# Assembles the TimetotalsAllStrata data frame and the icv list ready to be
# passed directly to run_trim().
#
# When weighting_scheme == "both": both schemes have real population data in
#   sp_countries; weights are computed directly.
#
# When weighting_scheme == "old" or "new": only one scheme has real population
#   data. A preliminary single-scheme TRIM run is executed internally to
#   derive fitted totals over the overlap period, which are then used to
#   impute the weight for the other scheme. sp_countries is NOT modified.
#
# Returns: list(TimetotalsAllStrata, icv)
#   or NULL if the preliminary TRIM run fails.
# ---------------------------------------------------------------------------
build_trim_input <- function(species_code, scheme_data, overlap,
                             weighting_scheme, sp_countries,
                             scheme_vector, data_path) {

  # Format both scheme data frames (site column = stratum code)
  old_df <- data.frame(
    time  = scheme_data$old$Year,
    count = scheme_data$old$TT_imputed,
    site  = scheme_data$oldscheme_stratum
  )
  new_df <- data.frame(
    time  = scheme_data$new$Year,
    count = scheme_data$new$TT_imputed,
    site  = scheme_data$newscheme_stratum
  )

  if (weighting_scheme == "both") {

    old_df$weight <- compute_weight_for_scheme(
      species_code, scheme_data$oldscheme_stratum, old_df, sp_countries)
    new_df$weight <- compute_weight_for_scheme(
      species_code, scheme_data$newscheme_stratum, new_df, sp_countries)
    icv <- load_ocv_matrices(
      species_code,
      sort(c(scheme_data$oldscheme_stratum, scheme_data$newscheme_stratum)),
      data_path)

  } else {

    # ---- Step 1: single-scheme TRIM to derive fitted totals ----
    if (weighting_scheme == "old") {
      first_df      <- old_df
      first_stratum <- scheme_data$oldscheme_stratum
    } else {
      first_df      <- new_df
      first_stratum <- scheme_data$newscheme_stratum
    }

    # Weight for the single-scheme run: full ratio (no /2) as only one site
    row_first <- subset(sp_countries,
                        sp_countries$Species_number == species_code &
                        sp_countries$Stratum_number == first_stratum)
    tt_win <- subset(first_df,
                     first_df$time >= row_first$Population_years_min &
                     first_df$time <= row_first$Population_years_max)
    first_df$weight <- row_first$Population_geom_mean / mean(tt_win$count)

    icv_first  <- load_ocv_matrices(species_code, first_stratum, data_path)
    result_pre <- tryCatch(
      trim(count ~ site + time, data = first_df, weights = "weight",
           model = 2, changepoints = "all", autodelete = TRUE,
           covin = icv_first),
      error = warning
    )
    if (!inherits(result_pre, "trim")) return(NULL)

    tt_first       <- totals(result_pre, which = "both")
    overlap_window <- select_overlap_window(overlap$overlapping_years, tt_first)

    # ---- Step 2: compute weights for the main two-scheme run ----
    if (weighting_scheme == "old") {
      old_df$weight <- compute_weight_for_scheme(
        species_code, scheme_data$oldscheme_stratum, old_df, sp_countries)
      new_df$weight <- compute_weight_from_imputed(new_df, overlap_window)
    } else {
      new_df$weight <- compute_weight_for_scheme(
        species_code, scheme_data$newscheme_stratum, new_df, sp_countries)
      old_df$weight <- compute_weight_from_imputed(old_df, overlap_window)
    }

    icv <- load_ocv_matrices(
      species_code,
      sort(c(scheme_data$oldscheme_stratum, scheme_data$newscheme_stratum)),
      data_path)
  }

  list(
    TimetotalsAllStrata = rbind(old_df, new_df),
    icv                 = icv
  )
}
