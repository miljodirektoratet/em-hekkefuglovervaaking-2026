# R/assembly.R
# Reads the per-species output files produced by trim_runner.R and assembles
# the country-level summary tables:
#   - Swan wide-format (indices, SE of indices, time totals, SE of time totals)
#   - Trimind long-format (indices)
#   - Trimtot long-format (time totals)

# ---------------------------------------------------------------------------
# initialise_swan_tables
# Creates the four empty Swan data frames that span base_year:highest_year.
# ---------------------------------------------------------------------------
initialise_swan_tables <- function(n_records, base_year, highest_year) {
  year_cols  <- base_year:highest_year
  col_names  <- c(
    "Year_of_analysis", "Species_number", "Stratum_number", "Recordtype_number", "Recordtype_name",
    "N_sites", "Slope_imputed_mul", "Slope_imputed_mul_SE",
    "Slope_imputed_classification", "Slope_from_imputed_mul",
    "Slope_from_imputed_mul_SE", "Slope_from_imputed_classification",
    "Year_from", "Date_analysis",
    as.character(year_cols)
  )
  empty <- data.frame(
    matrix(NA, nrow = n_records, ncol = length(col_names)),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  colnames(empty) <- col_names

  list(
    Swan_ind    = empty,
    Swan_ind_se = empty,
    Swan_tt     = empty,
    Swan_tt_se  = empty
  )
}

# ---------------------------------------------------------------------------
# build_swan_output
# Populates the four Swan tables by reading back the saved per-species files,
# then combines them into a single Swan_total data frame.
# Returns Swan_total (NOT written to disk here).
# ---------------------------------------------------------------------------
build_swan_output <- function(spp_vector, country_code, output_path,
                               base_year, highest_year, year_from,
                               species_not_calculated,
                               countries_file, species_file) {

  tables <- initialise_swan_tables(length(spp_vector), base_year, highest_year)
  rec    <- 1L

  for (s in seq_along(spp_vector)) {

    species <- spp_vector[s]
    if (is.element(species, species_not_calculated)) next

    f_tt  <- file.path(output_path, paste0(species, "_1_", country_code, "_indices_TT.csv"))
    f_arg <- file.path(output_path, paste0(species, "_1_", country_code, "_arg_output.csv"))
    if (!file.exists(f_tt) || !file.exists(f_arg)) next

    tt_str  <- read.table(f_tt,  header = TRUE, check.names = FALSE,
                          dec = ".", sep = ";", comment.char = "", quote = "\"")
    arg_str <- read.table(f_arg, header = TRUE, check.names = FALSE,
                          dec = ".", sep = ";", comment.char = "", quote = "\"")

    species_name <- as.character(
      species_file[species_file$Species_nr == species, "Sci_name"])
    country_name <- as.character(
      countries_file[countries_file$Country_code == country_code, "Country"])

    most_recent <- max(tt_str[, "Year"])

    # Five common columns filled for all four tables
    for (tbl_name in c("Swan_ind", "Swan_ind_se", "Swan_tt", "Swan_tt_se")) {
      tables[[tbl_name]][rec, "Year_of_analysis"] <- most_recent
      tables[[tbl_name]][rec, "Species_number"]   <- species
      tables[[tbl_name]][rec, "Stratum_number"]   <- country_code
      tables[[tbl_name]][rec, "N_sites"]          <- arg_str[, "N_sites"]
    }
    tables$Swan_ind[rec,    "Recordtype_number"] <- 1
    tables$Swan_ind[rec,    "Recordtype_name"]   <- "indices"
    tables$Swan_ind_se[rec, "Recordtype_number"] <- 2
    tables$Swan_ind_se[rec, "Recordtype_name"]   <- "se_indices"
    tables$Swan_tt[rec,     "Recordtype_number"] <- 3
    tables$Swan_tt[rec,     "Recordtype_name"]   <- "time_totals"
    tables$Swan_tt_se[rec,  "Recordtype_number"] <- 4
    tables$Swan_tt_se[rec,  "Recordtype_name"]   <- "se_time_totals"

    # Slope / trend columns: only Swan_ind (others keep NA, matching original)
    tables$Swan_ind[rec, "Slope_imputed_mul"]             <- arg_str[, "Slope_imputed_mul"]
    tables$Swan_ind[rec, "Slope_imputed_mul_SE"]          <- arg_str[, "Slope_imputed_mul_SE"]
    tables$Swan_ind[rec, "Slope_imputed_classification"]  <- as.character(
                                                              arg_str[, "Slope_imputed_classification"])
    tables$Swan_ind[rec, "Slope_from_imputed_mul"]        <- arg_str[, "Slope_from_imputed_mul"]
    tables$Swan_ind[rec, "Slope_from_imputed_mul_SE"]     <- arg_str[, "Slope_from_imputed_mul_SE"]
    tables$Swan_ind[rec, "Slope_from_imputed_classification"] <- arg_str[, "Slope_from_imputed_classification"]
    tables$Swan_ind[rec, "Year_from"]                     <- year_from

    # Fill year columns
    for (j in seq_len(nrow(tt_str))) {
      yr  <- tt_str[j, "Year"]
      col <- as.character(yr)
      if (!col %in% colnames(tables$Swan_ind)) next

      tables$Swan_ind[rec,    col] <- round(tt_str[j, "Index_imputed"]    * 100)
      tables$Swan_ind_se[rec, col] <- round(tt_str[j, "Index_imputed_SE"] * 100)
      tables$Swan_tt[rec,     col] <- round(tt_str[j, "TT_imputed"])
      tables$Swan_tt_se[rec,  col] <- round(tt_str[j, "TT_imputed_SE"])
    }

    rec <- rec + 1L
  }

  Swan_total                    <- rbind(tables$Swan_ind, tables$Swan_ind_se,
                                         tables$Swan_tt,  tables$Swan_tt_se)
  Swan_total[, "Date_analysis"] <- as.character(Sys.Date())
  Swan_total[order(Swan_total[, "Species_number"]), ]
}

# ---------------------------------------------------------------------------
# build_trimind_trimtot
# Assembles long-format Trimind and Trimtot tables from saved per-species
# files.
# Returns: list(trimind, trimtot)
# ---------------------------------------------------------------------------
build_trimind_trimtot <- function(spp_vector, country_code, output_path,
                                  sp_countries, countries_file,
                                  species_not_calculated) {

  trimind <- NULL
  trimtot <- NULL

  for (s in seq_along(spp_vector)) {

    species <- spp_vector[s]
    if (is.element(species, species_not_calculated)) next

    f_tt  <- file.path(output_path, paste0(species, "_1_", country_code, "_indices_TT.csv"))
    f_arg <- file.path(output_path, paste0(species, "_1_", country_code, "_arg_output.csv"))
    if (!file.exists(f_tt) || !file.exists(f_arg)) next

    tt_str <- read.table(f_tt, header = TRUE, check.names = FALSE,
                         dec = ".", sep = ";", comment.char = "", quote = "\"")

    species_name <- as.character(
      sp_countries[sp_countries$Species_number == species, "Sci_name"][1])
    country_name <- as.character(
      countries_file[countries_file$Country_code == country_code, "Country"])

    tt_str$Code         <- species
    tt_str$Species      <- species_name
    tt_str$StratumType  <- 1
    tt_str$Stratum      <- country_code
    tt_str$CountryGroup <- country_name

    # Trimind
    tt_str$Index    <- tt_str$Index_imputed
    tt_str$Index_SE <- tt_str$Index_imputed_SE
    trimind <- rbind(trimind,
                     subset(tt_str, select = c(Code, Species, StratumType,
                                               Stratum, CountryGroup,
                                               Year, Index, Index_SE)))

    # Trimtot
    tt_str$TT_Model      <- tt_str$TT_model
    tt_str$TT_Model_SE   <- tt_str$TT_model_SE
    tt_str$TT_Imputed    <- tt_str$TT_imputed
    tt_str$TT_Imputed_SE <- tt_str$TT_imputed_SE
    trimtot <- rbind(trimtot,
                     subset(tt_str, select = c(Code, Species, StratumType,
                                               Stratum, CountryGroup, Year,
                                               TT_Model, TT_Model_SE,
                                               TT_Imputed, TT_Imputed_SE)))
  }

  trimind <- subset(trimind, !duplicated(trimind))
  list(trimind = trimind, trimtot = trimtot)
}

# ---------------------------------------------------------------------------
# save_country_outputs
# Writes Swan_total, Trimind, and Trimtot to output_path.
# File names include the country code when multiple countries are processed.
# ---------------------------------------------------------------------------
save_country_outputs <- function(swan_total, trimind, trimtot,
                                 country_code, output_path,
                                 is_single_country = FALSE) {

  prefix <- if (is_single_country) "" else paste0(country_code, "_")

  f_swan    <- file.path(output_path, paste0(prefix, "All_Indices_All_Trends.csv"))
  f_trimind <- file.path(output_path, paste0(prefix, "Trimind.csv"))
  f_trimtot <- file.path(output_path, paste0(prefix, "Trimtot.csv"))

  write.table(swan_total, file = f_swan,    dec = ".", sep = ";", row.names = FALSE)
  write.table(trimind,    file = f_trimind, dec = ".", sep = ";", row.names = FALSE)
  write.table(trimtot,    file = f_trimtot, dec = ".", sep = ";", row.names = FALSE)

  message("  [output] ", basename(f_swan))
  message("  [output] ", basename(f_trimind))
  message("  [output] ", basename(f_trimtot))

  invisible(c(swan = f_swan, trimind = f_trimind, trimtot = f_trimtot))
}

# ---------------------------------------------------------------------------
# zip_country_outputs
# Collects all per-species files and the country summary files for a given
# country and zips them into {CountryName}_{country_code}.zip in output_path.
# Example: Spain_16.zip
# ---------------------------------------------------------------------------
zip_country_outputs <- function(country_code, output_path, countries_file,
                                is_single_country = FALSE) {

  # Resolve country name for the zip file name
  country_name <- as.character(
    countries_file[countries_file$Country_code == country_code, "Country"])
  if (length(country_name) == 0 || is.na(country_name)) {
    country_name <- as.character(country_code)
  }
  # Remove characters that are unsafe in file names
  country_name <- gsub("[^A-Za-z0-9_-]", "_", country_name)

  zip_name <- file.path(output_path,
                        paste0(country_name, "_", country_code, ".zip"))

  # Per-species output files for this country
  species_files <- list.files(
    output_path,
    pattern = paste0("_1_", country_code, "_(indices_TT|arg_output|ocv)\\.csv$"),
    full.names = TRUE
  )

  # Country-level summary file
  prefix       <- if (is_single_country) "" else paste0(country_code, "_")
  summary_file <- file.path(output_path, paste0(prefix, "All_Indices_All_Trends.csv"))
  summary_file <- summary_file[file.exists(summary_file)]

  all_files <- c(species_files, summary_file)

  if (length(all_files) == 0) {
    message("  [zip] No files found for country ", country_code, " — skipping.")
    return(invisible(NULL))
  }

  # Remove existing zip to avoid appending to a stale archive
  if (file.exists(zip_name)) file.remove(zip_name)

  # Copy files to a temp folder so Compress-Archive produces a flat archive.
  # The summary file is copied under its unprefixed name so the zip contains
  # "All_Indices_All_Trends.csv" regardless of the multi-country prefix.
  tmp_dir <- tempfile(pattern = paste0("combine_zip_", country_code, "_"))
  dir.create(tmp_dir)
  file.copy(species_files, tmp_dir)
  if (length(summary_file) > 0)
    file.copy(summary_file,
              file.path(tmp_dir, "All_Indices_All_Trends.csv"))

  zip_win <- normalizePath(zip_name, winslash = "\\", mustWork = FALSE)
  tmp_win <- normalizePath(tmp_dir,  winslash = "\\")

  cmd <- sprintf(
    'powershell -Command "Compress-Archive -Path \'%s\\*\' -DestinationPath \'%s\' -Force"',
    tmp_win, zip_win
  )
  ret <- shell(cmd, intern = FALSE, wait = TRUE)
  unlink(tmp_dir, recursive = TRUE)

  if (ret != 0) {
    message("  [zip] WARNING: zip creation failed for country ", country_code)
    return(invisible(NULL))
  }

  message("  [zip] ", basename(zip_name), " (", length(all_files), " files)")
  invisible(zip_name)
}
