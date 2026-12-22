# R/filter_species.R
# Filters the raw species vector for a given country down to the set that
# can actually be processed, and writes a report of every exclusion.

# ---------------------------------------------------------------------------
# get_species_vector
# Scans data_path for *_indices_TT.csv files belonging to the given schemes
# and returns the unique species codes found.
# ---------------------------------------------------------------------------
get_species_vector <- function(data_path, scheme) {
  files <- character(0)
  for (s in scheme) {
    files <- c(files, list.files(data_path, pattern = paste0(s, "_indices_")))
  }
  unique(gsub("_.*", "", files))
}

# ---------------------------------------------------------------------------
# check_both_schemes
# Returns species codes for which _indices_TT.csv or _ocv.csv is missing
# for at least one of the two monitoring schemes.
# ---------------------------------------------------------------------------
check_both_schemes <- function(spp_vector, scheme, data_path) {
  missing <- character(0)
  for (sp in spp_vector) {
    all_present <- all(sapply(scheme, function(st) {
      idx <- file.path(data_path, paste0(sp, "_1_", st, "_indices_TT.csv"))
      ocv <- file.path(data_path, paste0(sp, "_1_", st, "_ocv.csv"))
      file.exists(idx) && file.exists(ocv)
    }))
    if (!all_present) missing <- c(missing, sp)
  }
  missing
}

# ---------------------------------------------------------------------------
# check_population_estimates
# Returns species codes for which sp_countries has no row matching both
# the species code and the country stratum (country_code). These species
# cannot be weighted and cannot be processed.
# ---------------------------------------------------------------------------
check_population_estimates <- function(spp_vector, sp_countries, country_code) {
  missing <- character(0)
  for (sp in spp_vector) {
    row <- subset(sp_countries,
                  sp_countries$Species_number == sp &
                  sp_countries$Stratum_number == country_code)
    if (nrow(row) == 0) missing <- c(missing, sp)
  }
  missing
}

# ---------------------------------------------------------------------------
# filter_species
# Orchestrates all exclusion checks and returns a named list:
#   $active          — species to process
#   $excluded_manual — removed by the hard-coded exclusion list
#   $missing_scheme  — removed because data files are absent for >= 1 scheme
#   $missing_popsize — removed because no population estimate exists
# Also writes a plain-text report to output_path.
# ---------------------------------------------------------------------------
filter_species <- function(spp_vector, scheme, sp_countries, data_path,
                           species_excluded, country_code, output_path) {

  # 1. Manual exclusions
  excluded_manual <- spp_vector[is.element(spp_vector, species_excluded)]
  remaining       <- spp_vector[!is.element(spp_vector, species_excluded)]

  # 2. Missing scheme files
  missing_scheme <- check_both_schemes(remaining, scheme, data_path)
  remaining      <- remaining[!is.element(remaining, missing_scheme)]

  # 3. Missing population estimates
  missing_popsize <- check_population_estimates(remaining, sp_countries, country_code)
  active          <- remaining[!is.element(remaining, missing_popsize)]

  write_filter_report(
    spp_all         = spp_vector,
    excluded_manual = excluded_manual,
    missing_scheme  = missing_scheme,
    missing_popsize = missing_popsize,
    active          = active,
    output_path     = output_path,
    country_code    = country_code
  )

  list(
    active          = active,
    excluded_manual = excluded_manual,
    missing_scheme  = missing_scheme,
    missing_popsize = missing_popsize
  )
}

# ---------------------------------------------------------------------------
# write_filter_report
# Writes a plain-text filtering report to
# {output_path}/{country_code}_species_filter_report.txt
# ---------------------------------------------------------------------------
write_filter_report <- function(spp_all, excluded_manual, missing_scheme,
                                missing_popsize, active, output_path, country_code) {

  path <- file.path(output_path, paste0(country_code, "_species_filter_report.txt"))

  lines <- c(
    paste0("Species filtering report"),
    paste0("Country / stratum : ", country_code),
    paste0("Generated         : ", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
    "",
    paste0("Total species found in data    : ", length(spp_all)),
    paste0("Active (will be processed)     : ", length(active)),
    paste0("Excluded - manual list         : ", length(excluded_manual)),
    paste0("Excluded - missing scheme files: ", length(missing_scheme)),
    paste0("Excluded - no population est.  : ", length(missing_popsize)),
    ""
  )

  add_section <- function(lines, title, codes) {
    if (length(codes) > 0) {
      lines <- c(lines, paste0(title, " (", length(codes), "):"),
                 paste0("  ", codes), "")
    }
    lines
  }

  lines <- add_section(lines, "Manually excluded",                   excluded_manual)
  lines <- add_section(lines, "Missing files for >= 1 scheme",       missing_scheme)
  lines <- add_section(lines, "No population estimate in 01_Popsize", missing_popsize)
  lines <- add_section(lines, "Active species",                       active)

  writeLines(lines, path)
  message("  [filter] Report written -> ", path)
}
