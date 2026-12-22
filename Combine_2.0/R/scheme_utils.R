# R/scheme_utils.R
# Reads per-species scheme files, classifies old vs new scheme, computes year
# overlaps, determines which scheme carries the population reference period,
# and selects the overlap window for population imputation.

# ---------------------------------------------------------------------------
# read_scheme_files
# Reads the two _indices_TT.csv files for a species and labels them
# old / new based on the 'class' column in the dictionary.
# Returns: list(old, new, oldscheme_stratum, newscheme_stratum)
# ---------------------------------------------------------------------------
read_scheme_files <- function(species_code, scheme, data_path, schemes_df) {

  data_min <- read.table(
    file.path(data_path, paste0(species_code, "_1_", min(scheme), "_indices_TT.csv")),
    sep = ";", dec = ".", header = TRUE
  )
  data_max <- read.table(
    file.path(data_path, paste0(species_code, "_1_", max(scheme), "_indices_TT.csv")),
    sep = ";", dec = ".", header = TRUE
  )

  classificator <- schemes_df[schemes_df$Level1 == min(scheme), ]

  if (classificator$class == "new") {
    list(old              = data_max,
         new              = data_min,
         oldscheme_stratum = max(scheme),
         newscheme_stratum = min(scheme))
  } else {
    list(old              = data_min,
         new              = data_max,
         oldscheme_stratum = min(scheme),
         newscheme_stratum = max(scheme))
  }
}

# ---------------------------------------------------------------------------
# compute_overlap
# Computes the sets of years that overlap and do not overlap between the
# two scheme time series.
# Returns: list(overlapping_years, not_overlapping_years)
# ---------------------------------------------------------------------------
compute_overlap <- function(old_data, new_data) {
  old_years <- old_data$Year
  new_years <- new_data$Year

  overlapping         <- old_years[is.element(old_years, new_years)]
  not_overlapping_old <- old_years[!is.element(old_years, new_years)]
  not_overlapping_new <- new_years[!is.element(new_years, old_years)]

  not_overlapping <- if (!is.na(not_overlapping_new[1])) {
    c(not_overlapping_old, not_overlapping_new)
  } else {
    not_overlapping_old
  }

  list(overlapping_years     = overlapping,
       not_overlapping_years = not_overlapping)
}

# ---------------------------------------------------------------------------
# determine_weighting_scheme
# Checks whether the reference population period (from sp_countries) falls
# within the new scheme, the old scheme, or both.
# Returns: "both", "new", or "old"
# ---------------------------------------------------------------------------
determine_weighting_scheme <- function(species_code, country_code,
                                       sp_countries, old_data, new_data) {

  row <- subset(sp_countries,
                sp_countries$Species_number == species_code &
                sp_countries$Stratum_number == country_code)

  pop_min <- row$Population_years_min
  pop_max <- row$Population_years_max

  in_new <- is.element(pop_min, new_data$Year) && is.element(pop_max, new_data$Year)
  in_old <- is.element(pop_min, old_data$Year) && is.element(pop_max, old_data$Year)

  if (in_new && in_old) "both" else if (in_new) "new" else "old"
}

# ---------------------------------------------------------------------------
# select_overlap_window
# Given the vector of overlapping years and the totals from the first (single-
# scheme) TRIM run, selects the appropriate sub-window and returns the mean
# fitted total over that window. Window rules mirror the original SWAN/PECBMS
# methodology.
# Returns: list(min_ov_year, max_ov_year, mean_tt)
# ---------------------------------------------------------------------------
select_overlap_window <- function(overlapping_years, tt_first) {

  n  <- length(overlapping_years)
  mn <- min(overlapping_years)
  mx <- max(overlapping_years)

  if (n <= 5) {
    # Overlap short enough to use all years as-is
    min_ov <- mn
    max_ov <- mx
  } else {
    # For n > 5, trim to a 5-year window centred on the overlap midpoint.
    # ceiling() biases the centre toward the later half so that, on a tie,
    # we drop an early year (new scheme — primary priority) rather than a
    # late one (old scheme — secondary priority).
    # For n > 5 the centred min_ov is always >= mn + 1, so the primary
    # priority (exclude the earliest overlap year) is satisfied by the
    # centering itself; no hard floor is needed.
    center <- mn + ceiling((n - 1) / 2)
    min_ov <- center - 2
    max_ov <- center + 2

    # Secondary priority: if the window overshoots the latest overlap year,
    # shift the whole window left by the minimum amount — this may bring
    # max_ov to mx but keeps the 5-year width intact.
    if (max_ov > mx) {
      min_ov <- mx - 4
      max_ov <- mx
    }
    # Safety guard (cannot occur for n > 5 with valid overlap data):
    # if shifting left somehow put min_ov before the overlap start, pin it.
    if (min_ov < mn) {
      min_ov <- mn
      max_ov <- mn + 4
    }
  }

  xx <- tt_first[tt_first$time >= min_ov & tt_first$time <= max_ov, ]

  list(min_ov_year = min_ov,
       max_ov_year = max_ov,
       mean_tt     = mean(xx$fitted))
}
