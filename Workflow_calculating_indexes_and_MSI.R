# Norwegian breeding bird monitoring: species indices and habitat indicators.
# Extracted from bioindicators_masterscript.R and adapted for RTRIM-shell 2.3.
# Run sections manually from the repository root; see README.md.
# Workflow notes and software versions supplied by Diego Pavon-Jordan, 2026-12-22.
# External analysis tools: RTRIM-shell 2.3 and Combine 2.0 (PECBMS).
# R 4.4.3 (2025-02-28 ucrt); RStudio 2026.12.0.
# Package versions below follow Diego's annotated script.

# 0. Setup -------------------------------------------------------------------
project_root <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
if (!file.exists(file.path(project_root, "Workflow_calculating_indexes_and_MSI.R"))) {
  stop("Open the project in its repository root before running this script.")
}
project_path <- function(...) file.path(project_root, ...)
download_from_database <- FALSE
analysis_year <- 2026L
IndexName <- 'Forest'  # Forest, Farmland or Mountain; run one habitat at a time.
if (!IndexName %in% c('Forest', 'Farmland', 'Mountain')) {
  stop("IndexName must be Forest, Farmland or Mountain.")
}

library(tidyverse)  # 2.0.0
library(rtrim)  # 2.3.1
library(readxl)  # 1.6.0
library(stringr)  # 1.5.1
library(zip)  # 2.3.3

for (d in c("TRIM_Files/00_Raw_data", "TRIM_Files/02_Inputs",
            "TRIM_Files/03_Outputs", "TRIM_Files/04_ONLT",
            "Combine_2.0/data", "Combine_2.0/data_farmland",
            "Combine_2.0/data_forest", "Combine_2.0/data_mountain",
            "Combine_2.0/output/results_folder")) {
  dir.create(project_path(d), recursive = TRUE, showWarnings = FALSE)
}
setwd(project_root)

# 1. Optional NINA database download ------------------------------------------
# Download Trim data, incl. EURING codes, from database
if (download_from_database) {
source(project_path("R", "downloadData_TRIM.R"))
minYear <- 2007  # full species run: first year to download
# For the separate short-series species run, use minYear <- 2011.
# With download_from_database = FALSE, supply the corresponding input CSV
# already restricted to 2011 onwards in a separate working copy.

maxYear <- analysis_year # last year of data.

# load the full list of species (n = 171)
spplist <- read_xlsx("All_Indices_All_Trends_171_species_with_names_Jan2025_CLEAN.xlsx") %>%
  select(Spp_name, Species_number) %>% distinct() %>% filter(!is.na(Spp_name))

# Expert-selected species requiring count truncation are listed in Truncation.xlsx.
# For those species only, counts above 10 are set to 10.
trunc <- read_xlsx("Truncation.xlsx") %>%
  add_column( Truncate = 'Yes')

# Download the data from NINA's database.
Trim_data2 <- downloadData_TRIM(minYear = minYear, maxYear = maxYear,
                                drop_negativeSpp = TRUE)

# truncate the data for the species recommended
Trim_data3 <- Trim_data2 %>%
  mutate(Count_original =  Count,
         Count2 = Count) %>%
  left_join(trunc) %>%
  mutate(Count = case_when(Truncate == 'Yes' & Count_original > 10 ~ 10,
                           Truncate == 'Yes' & Count_original < 11 ~ Count_original,
                           is.na(Truncate) ~ Count_original))

# select the 171 species selected for the assessment
Trim_data <- Trim_data3 %>%
  filter(Species_nr %in% spplist$Species_number)


# Select and rename columns, keeping positive counts for RTRIM-shell 2.3 (November 2026).
Trim.data <- Trim_data %>%
  select(Spp_name, Species_nr, Site, Count, Year) %>%
  filter(Count > 0) %>%
  rename(species = Spp_name,
         euring = Species_nr,
         site = Site,
         count = Count,
         year = Year)

# The following 14 species start in 2008 by expert judgement.
# The other species use 2007 as the default first input year. If their first
# positive record occurs later, the shell starts their series at that year
# and leaves earlier index years as NA.
species_08 <- c(1860,4330,4500,7950,8560,
                8760,9760,9920,10010,
                12590,12750,12760,14860,15390)

# Exclude 2007 for the 14 species listed above.
dat_filtered <- Trim.data %>%
  dplyr::filter(!(euring %in% species_08 & year %in% 2007L))

# Save the filtered dataset for section 2.
write.csv(dat_filtered, "TRIM_Files/00_Raw_data/Trim_data_2026_filtered.csv", row.names = F)


} # end optional NINA database refresh

setwd(project_root)
if (!file.exists(project_path("TRIM_Files/00_Raw_data/Trim_data_2026_filtered.csv"))) {
  stop("Missing delivered input: TRIM_Files/00_Raw_data/Trim_data_2026_filtered.csv")
}

# End of data download
#==============================================================================#
#==============================================================================#
#==============================================================================#


#==============================================================================#
# 2. Read the input and configuration files
# For the separate 2011 species run, this CSV must contain only years >= 2011.
# Start year, index reference year and trend subperiod are distinct settings.
# scheme.csv uses 2008 as its index reference and year_from = 2011 for the
# trend subperiod; year_from does not remove earlier input observations.
#   a- data (dat.filt). This was the data download and formatted and has to be put in the 00_Raw_data to be read by the function
#   b- scheme.csv     --> shell analysis settings; retain supplied values
#   c- analyses.csv   --> shell input-file and monitoring-scheme settings


dat.filt <- read.csv('TRIM_Files/00_Raw_data/Trim_data_2026_filtered.csv') %>%
  tibble()

analy <- read.csv('TRIM_Files/analyses.csv')%>%
  tibble()

sche <- read.csv('TRIM_Files/scheme.csv')%>%
  tibble()

# list of the species selected
species_list <- read.csv2("TRIM_Files/01_Scripts/DO_NOT_MODIFY/species_list.csv")

# End of checking files
#==============================================================================#
#==============================================================================#
#==============================================================================#


# 3. Calculate species indices ----------------------------------------------
#####################################################################################################################
# RTRIM-shell Script Version RTRIM-shell_2.3.
# This function is provided by the Pan-European Common Bird Monitoring Scheme (PECBMS)
# Originally desing by Marnix de Zeeuw rtrim@cbs.nl Statistics Netherlands 2019.
# Currently supported by PECBMS technical team (rivassalvador@birdlife.cz)
# PECBMS provides tool updates; this delivery uses RTRIM-shell 2.3.
#####################################################################################################################



################################################################################
##Change the URL to the correct path to the folder containing RTRIM-shell files##
################################################################################
rtrim_folder <<- paste0(project_path("TRIM_Files"), "/")
#############################################################################
#Set the working directory
setwd(rtrim_folder)
#load the functions
source(paste0(rtrim_folder,"01_Scripts//DO_NOT_MODIFY//x3_functions_Shell_Rtrim.R"))


#####Folder check/creation####
createandclean()

#################
#Run RTRIM-shell#
#################
run_rtrim()
setwd(rtrim_folder)
if (any(sche$Count_aggregation == "recalculate")) {
  recalculate()
}
#Run this command to stop registering the console into the Log-file.txt
sink()
setwd(project_root)


# End of TRIM calculations
#==============================================================================#
#==============================================================================#
#==============================================================================#
#==============================================================================#

#==============================================================================#
# The previous code generates all the species files, including the annual indexes
# and trend estimates. They are saved in Outputs.
# NOTE: All the folders must be in there as per the function requirements

# Now, we use a subset of species to calculate the Multi-species Indicators (MSI).
# we use the files generated above as input for:
# 1) Combine merges the old scheme (1996-2008, code 62) and the new scheme (2007/2008-present, code 63).
# This is needed for farmland and forest birds.
# 2) Used directly in the MSI tool for mountain habitats (there is no merging of datasets here).

# NOTE: Both the 'combine' tool and the 'MSI function (RSWAN)' are also provided by PECBMS
#==============================================================================#


#==============================================================================#
# 4. Prepare habitat input folders -------------------------------------------
# Prepare seven current-scheme files per species (code 63). For forest and
# farmland, place these alongside the three legacy files per species (code 62)
# in Combine_2.0/data for the habitat being processed. See INPUT_FILES.md.
# Species included in each habitat indicator
# modified from masterscript

spplist <- read_xlsx("All_Indices_All_Trends_171_species_with_names_Jan2025_CLEAN.xlsx") %>%
  select(Spp_name, Species_number) %>% distinct() %>% filter(!is.na(Spp_name))


# Species codes for the three habitat indicators
MSI_codes <- list(
  FarmlandBirds = c(4930, 5410, 9760, 9920, 15820, 18570, 10200),
  ForestBirds = c(
    10090, 11220, 10840, 12000, 14610, 13140, 14540, 17100,
    15390, 8630, 12020, 14860, 8760, 12590, 13120, 12760,
    12770, 16360, 12010, 13110, 13350, 11870, 14420, 10990
  ),
  MountainBirds = c(3290, 3300, 4850, 10110, 11060, 11460, 11860, 18470)
)


# Select codes present in spplist and keep the two objects in the same order
Index_sppLists <- lapply(MSI_codes, function(codes) {
  codes[codes %in% spplist$Species_number]
})

lengths(Index_sppLists)
lapply(MSI_codes, setdiff, y = spplist$Species_number)


## Move the files from the trim calculation to the new combine folder.

copy_pecbms_habitat_outputs <- function(Index_sppLists, overwrite = FALSE) {
  root <- project_root

  source_dir <- file.path(root, "TRIM_Files", "04_ONLT", "Norway_63")
  publish_dir <- file.path(root, "Combine_2.0")

  folders <- c(
    FarmlandBirds = "data_farmland",
    ForestBirds   = "data_forest",
    MountainBirds = "data_mountain"
  )

  suffixes <- c(
    "arg_input_stratum.csv",
    "arg_output.csv",
    "indices_TT.csv",
    "ocv.csv",
    "summarizing_tables.txt"
  )

  if (!dir.exists(source_dir)) {
    stop("Source folder not found: ", source_dir, call. = FALSE)
  }
  if (!dir.exists(publish_dir)) {
    stop("Publish folder not found: ", publish_dir, call. = FALSE)
  }

  missing_habitats <- setdiff(names(folders), names(Index_sppLists))
  if (length(missing_habitats)) {
    stop("Missing entries in Index_sppLists: ",
         paste(missing_habitats, collapse = ", "), call. = FALSE)
  }

  habitat_codes <- lapply(Index_sppLists[names(folders)], function(codes) {
    unique(as.character(codes))
  })
  all_codes <- unlist(habitat_codes, use.names = FALSE)
  if (!length(all_codes) || anyNA(all_codes) ||
      any(!grepl("^[0-9]+$", all_codes))) {
    stop("Index_sppLists must contain valid species codes.", call. = FALSE)
  }

  # Copy five ONLT files plus fitted values for each species and habitat.
  plan <- do.call(rbind, lapply(names(folders), function(habitat) {
    codes <- habitat_codes[[habitat]]
    if (!length(codes)) return(NULL)

    filenames <- paste0(
      rep(codes, each = length(suffixes)),
      "_1_63_",
      rep(suffixes, times = length(codes))
    )
    folder <- folders[[habitat]]

    onlt_files <- data.frame(
      folder = folder,
      source = file.path(source_dir, filenames),
      target = file.path(publish_dir, folder, filenames)
    )
    fitted_names <- paste0(codes, "_1_63_fitted_values.csv")
    fitted_files <- data.frame(
      folder = folder,
      source = file.path(root, "TRIM_Files", "03_Outputs",
                         paste0("BMP_", fitted_names)),
      target = file.path(publish_dir, folder, fitted_names)
    )
    rbind(onlt_files, fitted_files)
  }))

  # Verify that all required files exist before copying.
  missing <- !file.exists(plan$source) | dir.exists(plan$source)
  if (any(missing)) {
    stop(
      "Missing current-scheme habitat output files:\n",
      paste(unique(basename(plan$source[missing])), collapse = "\n"),
      call. = FALSE
    )
  }

  if (any(dir.exists(plan$target))) {
    stop("A directory occupies a destination filename:\n",
         paste(plan$target[dir.exists(plan$target)], collapse = "\n"),
         call. = FALSE)
  }

  # Skip identical copies and check for differing destination files.
  existing <- file.exists(plan$target)
  same <- rep(FALSE, nrow(plan))
  if (any(existing)) {
    source_hash <- unname(tools::md5sum(plan$source[existing]))
    target_hash <- unname(tools::md5sum(plan$target[existing]))
    same[existing] <- !is.na(source_hash) & !is.na(target_hash) &
      source_hash == target_hash
  }

  conflicts <- existing & !same
  if (any(conflicts) && !overwrite) {
    stop(
      "Destination files already exist with different contents:\n",
      paste(plan$target[conflicts], collapse = "\n"),
      call. = FALSE
    )
  }

  for (folder in unique(plan$folder)) {
    path <- file.path(publish_dir, folder)
    if (!dir.exists(path)) dir.create(path)
    if (!dir.exists(path)) {
      stop("Could not create destination folder: ", path, call. = FALSE)
    }
  }

  for (i in which(!same)) {
    copied <- file.copy(
      plan$source[i], plan$target[i],
      overwrite = overwrite, copy.date = TRUE
    )
    if (!copied) stop("Copy failed: ", plan$target[i], call. = FALSE)
  }

  data.frame(
    folder = unname(folders),
    species = unname(lengths(habitat_codes)),
    files_copied = as.integer(table(factor(plan$folder[!same], levels = folders))),
    files_already_present = as.integer(
      table(factor(plan$folder[same], levels = folders))
    )
  )
}


copy_pecbms_habitat_outputs(Index_sppLists, overwrite = TRUE)


# Add the seventh current-scheme file: counts from TRIM_Files/02_Inputs.

copy_pecbms_count_files <- function(Index_sppLists, overwrite = FALSE) {
  root <- project_root

  source_dir <- file.path(root, "TRIM_Files", "02_Inputs")
  publish_dir <- file.path(root, "Combine_2.0")

  folders <- c(
    FarmlandBirds = "data_farmland",
    ForestBirds   = "data_forest",
    MountainBirds = "data_mountain"
  )

  if (!dir.exists(source_dir)) {
    stop("Source folder not found: ", source_dir, call. = FALSE)
  }

  missing_habitats <- setdiff(names(folders), names(Index_sppLists))
  if (length(missing_habitats)) {
    stop("Missing entries in Index_sppLists: ",
         paste(missing_habitats, collapse = ", "), call. = FALSE)
  }

  # Use the same habitat lists and drop BMP_ only from the destination name.
  plan <- do.call(rbind, lapply(names(folders), function(habitat) {
    codes <- unique(as.character(Index_sppLists[[habitat]]))
    if (!length(codes)) return(NULL)

    folder <- folders[[habitat]]
    filename <- paste0(codes, "_1_63_counts.csv")
    data.frame(
      folder = folder,
      source = file.path(source_dir, paste0("BMP_", filename)),
      target = file.path(publish_dir, folder, filename)
    )
  }))

  if (is.null(plan)) stop("No species selected.", call. = FALSE)

  missing <- !file.exists(plan$source) | dir.exists(plan$source)
  if (any(missing)) {
    stop("Missing count files in 02_Inputs:\n",
         paste(unique(basename(plan$source[missing])), collapse = "\n"),
         call. = FALSE)
  }

  if (any(!dir.exists(dirname(plan$target)))) {
    stop("Missing habitat folders:\n",
         paste(unique(dirname(plan$target)[!dir.exists(dirname(plan$target))]),
               collapse = "\n"),
         call. = FALSE)
  }

  # Skip identical count files and check for conflicts before copying.
  existing <- file.exists(plan$target)
  same <- rep(FALSE, nrow(plan))
  if (any(existing)) {
    source_hash <- unname(tools::md5sum(plan$source[existing]))
    target_hash <- unname(tools::md5sum(plan$target[existing]))
    same[existing] <- !is.na(source_hash) & !is.na(target_hash) &
      (source_hash == target_hash)
  }

  conflicts <- existing & !same
  if (any(conflicts) && !overwrite) {
    stop("Destination count files already exist with different contents:\n",
         paste(plan$target[conflicts], collapse = "\n"), call. = FALSE)
  }

  for (i in which(!same)) {
    copied <- file.copy(
      plan$source[i], plan$target[i],
      overwrite = overwrite, copy.date = TRUE
    )
    if (!copied) stop("Copy failed: ", plan$target[i], call. = FALSE)
  }

  data.frame(
    folder = unname(folders),
    counts_copied = as.integer(table(factor(plan$folder[!same], levels = folders))),
    counts_already_present = as.integer(
      table(factor(plan$folder[same], levels = folders))
    )
  )
}
copy_pecbms_count_files(Index_sppLists, overwrite = TRUE)

# 5. Combine forest or farmland time series ----------------------------------
# Populate Combine_2.0/data for the selected habitat before running this section.
# Run this section again whenever the habitat input files are changed, then
# run section 7 for that habitat. Forest and farmland use the 1996 reference.
# The four Combine lookup/configuration files retain their supplied contents.
if (IndexName != 'Mountain') {
# code modified from OECD_MSI_2026_GOOD.R
# Combine datasets and run MSI
#==============================================================================#

#------------------------------------------------------------------------------#
# STEP 1. Combine the old and new datasets
# Modified from "main.R" in the Combine tool.
# Control script — orchestrates the full combine pipeline.
# All logic lives in the R/ functions; this file only sets parameters and
# calls those functions in sequence.
#------------------------------------------------------------------------------#


# ── Settings (only place these need to be changed) ────────────────────────
combine_path <- project_path("Combine_2.0")
base_year    <- 1996
year_from    <- 1996

setwd(combine_path)

# ── Source all function files ─────────────────────────────────────────────
source(project_path("Combine_2.0", "R/config.R"))
source(project_path("Combine_2.0", "R/filter_species.R"))
source(project_path("Combine_2.0", "R/scheme_utils.R"))
source(project_path("Combine_2.0", "R/weighting.R"))
source(project_path("Combine_2.0", "R/trim_runner.R"))
source(project_path("Combine_2.0", "R/assembly.R"))


# ── Species excluded for reasons not derivable from data (convergence issues,
# subspecies ambiguity, etc.). Managed manually.
species_excluded <- NA

# ── Load all input data ───────────────────────────────────────────────────
config <- load_config(combine_path, base_year, year_from)

level2 <- unique(config$dictionary$Level2)

# ── Main loop — one iteration per country / stratum group ─────────────────
for (i in seq_along(level2)) {

  country    <- level2[i]
  schemes_df <- subset(config$dictionary, config$dictionary$Level2 == country)
  scheme     <- schemes_df$Level1

  message("\n=== Country: ", country, " ===")

  # 1. Discover species and apply all filters
  spp_raw    <- get_species_vector(config$data_path, scheme)
  spp_filter <- filter_species(
    spp_vector       = spp_raw,
    scheme           = scheme,
    sp_countries     = config$sp_countries,
    data_path        = config$data_path,
    species_excluded = species_excluded,
    country_code     = country,
    output_path      = config$output_path
  )
  spp_vector           <- spp_filter$active
  species_not_calculated <- character(0)

  message("  Active species: ", length(spp_vector))

  # 2. Per-species TRIM models
  for (j in seq_along(spp_vector)) {

    species <- spp_vector[j]
    message("  Species: ", species)

    result <- process_species(
      species_code  = species,
      country_code  = country,
      schemes_df    = schemes_df,
      sp_countries  = config$sp_countries,
      config        = config
    )

    if (is.null(result)) {
      species_not_calculated <- c(species_not_calculated, species)
    }
  }

  if (length(species_not_calculated) > 0) {
    message("  TRIM failed for: ", paste(species_not_calculated, collapse = ", "))
  }

  # 3. Derive highest year from saved output files (avoids global dependency)
  tt_files   <- list.files(config$output_path,
                           pattern = paste0("_1_", country, "_indices_TT\\.csv$"),
                           full.names = TRUE)
  highest_year <- if (length(tt_files) > 0) {
    max(sapply(tt_files, function(f) {
      tt <- read.table(f, header = TRUE, sep = ";", dec = ".", nrows = 1,
                       check.names = FALSE)
      # read full file to get the actual max year
      tt_full <- read.table(f, header = TRUE, sep = ";", dec = ".",
                            check.names = FALSE)
      max(tt_full$Year)
    }))
  } else {
    base_year
  }

  # 4. Assemble and save country-level summary tables
  swan_total <- build_swan_output(
    spp_vector             = spp_vector,
    country_code           = country,
    output_path            = config$output_path,
    base_year              = base_year,
    highest_year           = highest_year,
    year_from              = year_from,
    species_not_calculated = species_not_calculated,
    countries_file         = config$countries_file,
    species_file           = config$species_file
  )

  long_tables <- build_trimind_trimtot(
    spp_vector             = spp_vector,
    country_code           = country,
    output_path            = config$output_path,
    sp_countries           = config$sp_countries,
    countries_file         = config$countries_file,
    species_not_calculated = species_not_calculated
  )

  save_country_outputs(
    swan_total        = swan_total,
    trimind           = long_tables$trimind,
    trimtot           = long_tables$trimtot,
    country_code      = country,
    output_path       = config$output_path,
    is_single_country = length(level2) == 1
  )

  zip_country_outputs(
    country_code      = country,
    output_path       = config$output_path,
    countries_file    = config$countries_file,
    is_single_country = length(level2) == 1
  )

  message("  Country ", country, " done.")
}

message("\nAll countries processed.")
setwd(project_root)
}

#------------------------------------------------------------------------------#
#------------------------------------------------------------------------------#
# End of combine tool
#------------------------------------------------------------------------------#
#------------------------------------------------------------------------------#


# 6. Generate mountain input (Mountain only) ---------------------------------
# Mountain birds have no legacy time series. Build Trimind_mountain.csv from
# the current scheme and use 2008 as the reference before running section 7.
if (IndexName == 'Mountain') {
publish_dir <- project_path("Combine_2.0")
source_dir <- file.path(publish_dir, "data_mountain")
target_year <- 2008L
mountain_codes <- as.integer(Index_sppLists$MountainBirds)
species_names <- spplist$Spp_name[match(mountain_codes, spplist$Species_number)]

if (!dir.exists(source_dir)) stop("Folder not found: ", source_dir)
if (length(mountain_codes) != 8L || anyNA(mountain_codes) ||
    anyDuplicated(mountain_codes) || anyNA(species_names)) {
  stop("Expected eight distinct mountain species with names in spplist.")
}

make_trimind_species <- function(code, species_name) {
  read_piece <- function(suffix) {
    path <- file.path(source_dir, paste0(code, "_1_63_", suffix, ".csv"))
    if (!file.exists(path)) stop("Missing file: ", path, call. = FALSE)
    read.csv(path, sep = ";", dec = ".", check.names = FALSE)
  }

  x <- read_piece("indices_TT")
  args <- read_piece("arg_output")
  old_year <- args$Base_year_first_year

  if (length(old_year) != 1L || !is.finite(old_year) ||
      !isTRUE(old_year == args$Base_year_last_year)) {
    stop(code, ": expected a single original reference year.")
  }

  old_row <- match(old_year, x$Year)
  ref_row <- match(target_year, x$Year)
  ix <- x$Index_imputed
  se <- x$Index_imputed_SE

  if (anyNA(c(old_row, ref_row)) || anyNA(x$Year) || anyDuplicated(x$Year) ||
      length(ix) != nrow(x) || length(se) != nrow(x) ||
      any(!is.finite(ix)) || any(!is.finite(se)) || any(se < 0) ||
      ix[ref_row] <= 0 || abs(ix[old_row] - 1) > 1e-8 || se[old_row] > 1e-8) {
    stop(code, ": invalid index series or missing ", target_year, " reference.")
  }

  if (old_year != target_year) {
    V <- unname(as.matrix(read_piece("ocv")))
    if (!is.numeric(V) || !all(dim(V) == nrow(x)) ||
        any(!is.finite(V)) || !isSymmetric(V, tol = 1e-8) ||
        length(x$TT_imputed_SE) != nrow(x) || anyNA(x$TT_imputed_SE) ||
        any(diag(V) < 0) ||
        any(abs(sqrt(diag(V)) - x$TT_imputed_SE) > 0.51)) {
      stop(code, ": covariance matrix does not match the imputed totals.")
    }

    ratio_sd <- function(base, ratio) {
      variance <- diag(V) + ratio^2 * V[base, base] - 2 * ratio * V[, base]
      if (any(variance < -1e-8 * max(diag(V)))) {
        stop(code, ": negative variance when changing the reference year.")
      }
      sqrt(pmax(variance, 0))
    }

    # Recover the unrounded original reference total from the reported SEs.
    informative <- se > 0
    reference_totals <- ratio_sd(old_row, ix)[informative] / se[informative]
    old_total <- median(reference_totals)
    if (!is.finite(old_total) || old_total <= 0 ||
        any(abs(reference_totals / old_total - 1) > 1e-5) ||
        length(x$TT_imputed) != nrow(x) || anyNA(x$TT_imputed) ||
        any(abs(ix * old_total - x$TT_imputed) > 0.51)) {
      stop(code, ": could not verify the scale of the imputed totals.")
    }

    ref_total <- old_total * ix[ref_row]
    ix <- ix / ix[ref_row]
    se <- ratio_sd(ref_row, ix) / ref_total
  }

  ix[ref_row] <- 1
  se[ref_row] <- 0
  keep <- order(x$Year)
  keep <- keep[x$Year[keep] >= target_year]

  data.frame(
    Code = code, Species = species_name, StratumType = 1L, Stratum = 14L,
    CountryGroup = "Norway", Year = x$Year[keep],
    Index = ix[keep], Index_SE = se[keep]
  )
}

IndSpecies.dat_mountain <- do.call(
  rbind,
  Map(make_trimind_species, mountain_codes, species_names)
)

output_dir <- file.path(publish_dir, "output")
if (!dir.exists(output_dir)) dir.create(output_dir)
output_file <- file.path(output_dir, "Trimind_mountain.csv")
write.csv(IndSpecies.dat_mountain, output_file, row.names = FALSE)

print(aggregate(Year ~ Code + Species, IndSpecies.dat_mountain, length))
cat("Wrote", nrow(IndSpecies.dat_mountain), "rows to", output_file, "\n")
}

#------------------------------------------------------------------------------#
#------------------------------------------------------------------------------#
# 7. Calculate the selected habitat MSI
# Forest / Farmland: read the freshly combined Trimind.csv, reference 1996.
# Mountain: read Trimind_mountain.csv from section 6, reference 2008.
# Select one IndexName at a time; each habitat writes its own result files.
# new function for RSWAN from PECBMS
#------------------------------------------------------------------------------#
#------------------------------------------------------------------------------#


#------------------------------------------------------------------------------#


#------------------------------------------------------------------------------#


## Determine data range, base (= reference) year, and changepoint year
baseYear <- if (IndexName == 'Mountain') 2008L else 1996L
changepointYear <- 2008

# NOTE: In the folder 'data' we need to add only the species files for that habitat. One at a time.


#------------------------------------------------------------------------------#
# Prepare the selected habitat input for RSWAN

# the file needed for MSI calculation is "Trimind"
# Trimind is generated by Combine; mountain input is generated in section 6.
IndSpecies.dat2 <- if (IndexName == 'Mountain') {
  read.csv(project_path('Combine_2.0', 'output', 'Trimind_mountain.csv'))
} else {
  read.csv2(project_path('Combine_2.0', 'output', 'Trimind.csv'))
}


# Clean and format the data as required by the functions
IndSpecies.dat <- IndSpecies.dat2 %>%
  tibble() %>%
  select(Code, Year, Index, Index_SE) %>%
  rename(year = Year,
         index_ori = Index,
         se_ori = Index_SE) %>%
  mutate(species = paste0('COMB_',Code),
         index = as.numeric(index_ori)*100,
         se = as.numeric(se_ori)*100) %>%
  select(species, year, index, se)


# save the dataset
write.csv(IndSpecies.dat, project_path("Combine_2.0", "output",
          paste0(IndexName, "_indicators_", analysis_year, "_input.csv")), row.names = F)

# add the folder to save the results
results_folder<- "Combine_2.0/output/results_folder"


# RSWAN (MSI calculation) specific set up
# Set workflow specifications for MSI calculation
rdata <- IndSpecies.dat %>%
  as.data.frame() # input data
jobname <- paste0(IndexName, "_indicators_", analysis_year) # generic name for output files
nsim <- 10000	# number of Monte Carlo simulations
SEbaseyear <- baseYear # year to set SE to 0. SE of other years is relative to the SE of SEbaseyear
plotbaseyear <- baseYear # year to set MSI or smoothed trend (dependend on 'index_smooth') to 100 in final MSI-plot
index_smooth <- "SMOOTH" # INDEX / SMOOTH: "INDEX" will cause the MSI in plotbaseyear set to 100; "SMOOTH" will set the smoothed trend value in the plotbaseyear to 100
lastyears <- 10	# last X years of time series for which separate trend (short-term trends) should be calculated
maxCV <- 3 # maximum allowed mean Coefficient of Variation (CV) of species indices (0.5 = 50%). Species with higher mean CV are excluded
changepoint <- changepointYear # compare trends before and after this year
truncfac <- 10 # truncation factor (=maximum allowed year-to-year index ratio). Default for Living Planet Index = 10
TRUNC <- 5 # set all indices below TRUNC to this value and their SE to 0. TRUNC <- 0 means no truncation
# testyear <- 1994 # additional year smoothed trend values should be compared with

## Define and calculate model parameters
species <- rdata[,"species"]
year <- rdata[,"year"]
index <- rdata[,"index"]
se <- rdata[,"se"]
uspecies <- sort(unique(species))
nspecies <- length(uspecies)
uyear <- sort(unique(year))
nyear <- length(unique(year))
meanindex <- tapply(index, species, mean, na.rm=TRUE)/100
mnindex1 <- as.data.frame(rep(meanindex,each=nyear))
minyear <- min(year)
maxyear <- max(year)
plotbaseyear <- plotbaseyear-minyear+1
baseyear <- max(1,SEbaseyear-minyear+1)
lastyears <- min(lastyears,nyear)
# testyear <- nyear-(maxyear-testyear)
INP <- data.frame(species, year, index, se)
SPEC <- as.matrix(species)
species <- sort(rep(uspecies,each=nyear))
year <- rep(uyear,nspecies)
INP1 <- data.frame(species,year)
INP2 <- merge(INP, INP1, by=c("species","year"), sort=TRUE, all=TRUE)

# Calculate and plot mean CV for indices per species
CVtemp <- INP2[INP2$index >= 10, ] # select records with index >= 10 for CV calculation
CVtemp <- CVtemp[!is.na(CVtemp$index), ] # reject missing values
CV1 <- CVtemp$se/CVtemp$index
CV1[CV1== 0] <- NA
CV1[CV1== Inf] <- NA
species2 <- CVtemp$species
mnCV <- tapply(CV1, species2, mean, na.rm=TRUE)
#plot(uspecies, mnCV, type="p", pch=19, col="black", main=jobname, xlab="species code", ylab="meanCV")
CV <- as.data.frame(rep(mnCV, each=nyear))

# replace small indices by TRUNC and their SE by zero
INP3 <- data.frame(species, year, CV, mnindex1)
colnames(INP3) <- c("species","year", "CV", "mnindex1")
INP4 <- merge(INP2, INP3, by=c("species","year"), sort=FALSE, all=TRUE)
INP5 <- subset(INP4, CV < maxCV, select = c(species, year, index, se, mnindex1))
INP5$index[INP5$index < TRUNC & !is.na(INP5$index)] <- TRUNC
INP5$se[INP5$index == TRUNC & !is.na(INP5$index)] <- 0

# reset parameters
index <- INP5["index"]
se <- INP5["se"]
nobs <- NROW(INP5)
uspecies <- sort(unique(INP5$species))
nspecies <- length(uspecies)
year <- rep(uyear, nspecies)

# Transform indices and standard deviations to log scale (Delta method)
LNindex <- log(index)
LNse <- se/index

# Monte Carlo simulations of species indices
MC <- matrix(NA, nobs, nsim)
for (s in 1:nsim) {
  MC[,s] <- rnorm(nobs, LNindex[,1], LNse[,1])
}
MC[MC < log(TRUNC)] <- log(TRUNC)

# impute missing values using chain method
CHAIN <- matrix(NA, nobs, nsim)
for (s in 1:nsim ){
  for (o in 1:nobs-1) {
    CHAIN[o,s] <- MC[o+1,s]-MC[o,s]
  }
  for (sp in 1:nspecies) {
    CHAIN[sp*nyear,s] <- NA
  }
}

CHAIN[CHAIN > log(truncfac)] <- log(truncfac)
CHAIN[CHAIN < log(1/truncfac)] <- log(1/truncfac)

mnCHAIN <- matrix(NA, nyear, nsim)
for (s in 1:nsim) {
  mnCHAIN[,s] <- tapply(CHAIN[,s], year, mean, na.rm=TRUE)
}

simMSI <- matrix(NA, nyear, nsim)
bmin <- baseyear-1
bplus <- baseyear+1
for (s in 1:nsim){
  simMSI[baseyear,s] <- log(100)
  for (y in bmin:min(bmin,1)){
    simMSI[y,s] <- simMSI[y+1,s] - mnCHAIN[y,s]
  }
  for (y in min(bplus,nyear):nyear){
    simMSI[y,s] <- simMSI[y-1,s] + mnCHAIN[y-1,s]
  }
}

# calculate MSI and SE
meanMSI <- array(NA, dim=c(1, nyear))
stdevMSI <- array(NA, dim=c(1, nyear))
for (y in 1:nyear) {
  meanMSI[y] <- mean(simMSI[y,])
  stdevMSI[y] <- sd(simMSI[y,])
}

# Monte Carlo simulations of MSI (for trend calculation)
simMSI <- matrix(NA, nyear, nsim)
for (s in 1:nsim) {
  for (y in 1:nyear) {
    simMSI[y,s] <- rnorm(1, meanMSI[y], stdevMSI[y])
  }
}

# Back-transformation of MSI to index scale (Delta method)
meanMSI <- array(NA, dim=c(1, nyear))
stdevMSI <- array(NA, dim=c(1, nyear))
for (y in 1:nyear) {
  meanMSI[y] <- round(exp(mean(simMSI[y,])), digits=2)
  stdevMSI[y] <- round(sd(simMSI[y,])*meanMSI[y], digits=2)
}

# Confidence interval of MSI on index-scale
CI <- array(NA, dim=c(nyear, 2))
for (y in 1:nyear){
  CI[y,1] <- exp(mean(simMSI[y,])-1.96*sd(simMSI[y,]))
  CI[y,2] <- exp(mean(simMSI[y,])+1.96*sd(simMSI[y,]))
}

# Overall linear trend per simulation
lrMSI <- array(NA, dim=c(2, nsim))
for (s in 1:nsim) {
  summ <- summary(lm(simMSI[,s] ~ uyear, na.action=na.exclude))
  lrMSI[1,s] <- round(summ$coefficients[2], digits=4)	# coeff[2] = slope
  lrMSI[2,s] <- round(summ$coefficients[2,2], digits=4) 	# coeff[2,2] = se of slope
}
SLOPE <- mean(lrMSI[1,])
sdSLOPE <- sd(as.vector(lrMSI[1,]))

# Back transform trends to index scale:
SLOPE_mult <- round(exp(SLOPE), digits=4)
sdSLOPE_mult <- round(sdSLOPE*SLOPE_mult, digits=4)

# Overall trend classification (see Soldaat et al. 2007 (J. Ornithol. DOI 10.1007/s10336-007-0176-7))
TrendClass <- "X"
if (SLOPE_mult - 1.96*sdSLOPE_mult > 1.05) {TrendClass <- "strong increase" } else
  if (SLOPE_mult + 1.96*sdSLOPE_mult < 0.95) { TrendClass <- "steep decline" } else
    if (SLOPE_mult - 1.96*sdSLOPE_mult > 1.00) { TrendClass <- "moderate increase"} else
      if (SLOPE_mult + 1.96*sdSLOPE_mult < 1.00) { TrendClass <- "moderate decline" } else
        if ((SLOPE_mult - 1.96*sdSLOPE_mult - 0.95)*(1.05 - SLOPE_mult + 1.96*sdSLOPE_mult) < 0.00) { TrendClass <- "uncertain"} else
          if ((SLOPE_mult + 1.96*sdSLOPE_mult) - (SLOPE_mult - 1.96*sdSLOPE_mult) > 0.10) { TrendClass <- "uncertain" } else
          {TrendClass <- "stable"}

message("")
message(paste0("Overall trend categorised as: ", TrendClass))

# Short term linear trend per simulation
lrMSI_short <- array(NA, dim=c(2, nsim))
lyear <- c((maxyear-lastyears+1):maxyear)
simMSI_short <- array(NA, dim=c(lastyears, nsim))
for (s in 1:nsim) {
  for (y in 1:lastyears) {
    simMSI_short[y, s] <- simMSI[(nyear-lastyears+y),s]
  }
}
for (s in 1:nsim) {
  summ <- summary(lm(simMSI_short[,s] ~ lyear, na.action=na.exclude))
  lrMSI_short[1,s] <- round(summ$coefficients[2], digits=4)	# coeff[2] = slope
  lrMSI_short[2,s] <- round(summ$coefficients[2,2], digits=4) 	# coeff[2,2] = sd of slope
}
SLOPE_short <- mean(lrMSI_short[1,])
sdSLOPE_short <- sd(as.vector(lrMSI_short[1,]))

# Back-transform short-term trends to index scale
SLOPE_short_mult <- round(exp(SLOPE_short), digits=4)
sdSLOPE_short_mult <- round(sdSLOPE_short*SLOPE_short_mult, digits=4)

# Short term trend classification (Soldaat et al. 2007 (J. Ornithol. DOI 10.1007/s10336-007-0176-7))
TrendClass_short <- "X"
if (SLOPE_short_mult - 1.96*sdSLOPE_short_mult > 1.05) {TrendClass_short <- "strong increase" } else
  if (SLOPE_short_mult + 1.96*sdSLOPE_short_mult < 0.95) { TrendClass_short <- "steep decline" } else
    if (SLOPE_short_mult - 1.96*sdSLOPE_short_mult > 1.00) { TrendClass_short <- "moderate increase"} else
      if (SLOPE_short_mult + 1.96*sdSLOPE_short_mult < 1.00) { TrendClass_short <- "moderate decline" } else
        if ((SLOPE_short_mult - 1.96*sdSLOPE_short_mult - 0.95)*(1.05 - SLOPE_short_mult + 1.96*sdSLOPE_short_mult) < 0.00) { TrendClass_short <- "uncertain"} else
          if ((SLOPE_short_mult + 1.96*sdSLOPE_short_mult) - (SLOPE_short_mult - 1.96*sdSLOPE_short_mult) > 0.10) { TrendClass_short <- "uncertain" } else
          {TrendClass_short <- "stable"}

message("")
message(paste0("Short-term trend categorised as: ", TrendClass_short))

# linear trend before changepoint per simulation
if(changepointYear > minyear){

  lrMSI_before <- array(NA, dim=c(2, nsim))
  byear <- c(minyear:changepoint)
  byears <- length(byear)
  simMSI_before <- array(NA, dim=c(byears, nsim))
  for (s in 1:nsim) {
    for (y in 1:byears) {
      simMSI_before[y, s] <- simMSI[y,s]
    }
  }
  for (s in 1:nsim) {
    summb <- summary(lm(simMSI_before[,s] ~ byear, na.action=na.exclude))
    lrMSI_before[1,s] <- round(summb$coefficients[2], digits=4)  # coeff[2] = slope
    lrMSI_before[2,s] <- round(summb$coefficients[2,2], digits=4) 	# coeff[2,2] = sd of slope
  }
  SLOPE_before <- round(mean(lrMSI_before[1,]), digits=5)
  sdSLOPE_before <- round(sd(as.vector(lrMSI_before[1,])), digits=5)

  # Back-transform trends before changepoint to index scale
  SLOPE_before_mult <- round(exp(SLOPE_before), digits=4)
  sdSLOPE_before_mult <- round(sdSLOPE_before*SLOPE_before_mult, digits=4)

  # Trend classification before changepoint
  TrendClass_before <- "X"
  if (SLOPE_before_mult - 1.96*sdSLOPE_before_mult > 1.05) {TrendClass_before <- "strong increase" } else
    if (SLOPE_before_mult + 1.96*sdSLOPE_before_mult < 0.95) { TrendClass_before <- "steep decline" } else
      if (SLOPE_before_mult - 1.96*sdSLOPE_before_mult > 1.00) { TrendClass_before <- "moderate increase"} else
        if (SLOPE_before_mult + 1.96*sdSLOPE_before_mult < 1.00) { TrendClass_before <- "moderate decline" } else
          if ((SLOPE_before_mult - 1.96*sdSLOPE_before_mult - 0.95)*(1.05 - SLOPE_before_mult + 1.96*sdSLOPE_before_mult) < 0.00) { TrendClass_before <- "uncertain"} else
            if ((SLOPE_before_mult + 1.96*sdSLOPE_before_mult) - (SLOPE_before_mult - 1.96*sdSLOPE_before_mult) > 0.10) { TrendClass_before <- "uncertain" } else
            {TrendClass_before <- "stable"}

  message("")
  message(paste0("Trend before changepoint categorised as: ", TrendClass_before))

}else{
  SLOPE_before <- NA
  sdSLOPE_before <- NA
  SLOPE_before_mult <- NA
  sdSLOPE_before_mult <- NA
  TrendClass_before <- NA
  byears <- 1

  message("")
  message("No trend before changepoint calculated (changepoint = min. year).")

}

# linear trend after changepoint per simulation
lrMSI_after <- array(NA, dim=c(2, nsim))
ayear <- c(changepoint:maxyear)
ayears <- length(ayear)
simMSI_after <- array(NA, dim=c(ayears, nsim))
for (s in 1:nsim) {
  for (y in 1:ayears) {
    simMSI_after[y, s] <- simMSI[(byears-1+y),s]
  }
}
for (s in 1:nsim) {
  summa <- summary(lm(simMSI_after[,s] ~ ayear, na.action=na.exclude))
  lrMSI_after[1,s] <- round(summa$coefficients[2], digits=4)  # coeff[2] = slope
  lrMSI_after[2,s] <- round(summa$coefficients[2,2], digits=4)   # coeff[2,2] = sd of slope
}
SLOPE_after <- round(mean(lrMSI_after[1,]), digits=5)
sdSLOPE_after <- round(sd(as.vector(lrMSI_after[1,])),digits=5)

# Trend classification before changepoint
SLOPE_after_mult <- round(exp(SLOPE_after), digits=4)
sdSLOPE_after_mult <- round(sdSLOPE_after*SLOPE_after_mult, digits=4)

# Trend classification after changepoint
TrendClass_after <- "X"
if (SLOPE_after_mult - 1.96*sdSLOPE_after_mult > 1.05) {TrendClass_after <- "strong increase" } else
  if (SLOPE_after_mult + 1.96*sdSLOPE_after_mult < 0.95) { TrendClass_after <- "steep decline" } else
    if (SLOPE_after_mult - 1.96*sdSLOPE_after_mult > 1.00) { TrendClass_after <- "moderate increase"} else
      if (SLOPE_after_mult + 1.96*sdSLOPE_after_mult < 1.00) { TrendClass_after <- "moderate decline" } else
        if ((SLOPE_after_mult - 1.96*sdSLOPE_after_mult - 0.95)*(1.05 - SLOPE_after_mult + 1.96*sdSLOPE_after_mult) < 0.00) { TrendClass_after <- "uncertain"} else
          if ((SLOPE_after_mult + 1.96*sdSLOPE_after_mult) - (SLOPE_after_mult - 1.96*sdSLOPE_after_mult) > 0.10) { TrendClass_after <- "uncertain" } else
          {TrendClass_after <- "stable"}

message("")
message(paste0("Trend after changepoint categorised as: ", TrendClass_after))
message("")

# compare linear trends before and after changepoint
if(changepointYear > minyear){

  compare <- array(NA, dim=c(nsim, 1))
  for (s in 1:nsim){
    compare[s,1] <- lrMSI_after[1,s]-lrMSI_before[1,s]
  }
  meanTrendDiff <- mean(compare)
  seTrendDiff <- sd(as.vector(compare))
  significance <- NA
  if (abs(meanTrendDiff)-2.58*seTrendDiff > 0) { significance <- "p<0.01" } else
    if (abs(meanTrendDiff)-1.96*seTrendDiff > 0) { significance <- "p<0.05" } else
    {significance <- "n.s."}

}else{
  meanTrendDiff <- NA
  seTrendDiff <- NA
  significance <- NA
}

# Smoothing
# span = 0.75 is default in R and usually fits well. But trying other values may give better results, depending on your data
loessMSI <- array(NA, dim=c(nyear, nsim))
Diff <- array(NA, dim=c(nyear, nsim))
# Difftest <- array(NA, dim=c(nyear, nsim))
for (s in 1:nsim) {
  smooth <- predict(loess(simMSI[,s]~uyear, span=0.75, degree=2, na.action=na.exclude),
                    data.frame(uyear), se=TRUE)
  loessMSI[,s] <- round(smooth$fit, digits=4)

  for (y in 1:nyear) {
    Diff[y,s] <- loessMSI[nyear,s] - loessMSI[y,s]
    #    Difftest[y,s] <- loessMSI[testyear,s] - loessMSI[y,s]
  }
}

# calculate overall change (first year set to 100) and change in last years
pct_CHANGE <- array(NA, dim=c(nsim, 2))
for (s in 1:nsim) {
  pct_CHANGE[s,1] <- exp(loessMSI[nyear,s])*100/exp(loessMSI[1,s])-100
  pct_CHANGE[s,2] <- exp(loessMSI[nyear,s])*100/exp(loessMSI[1,s])-exp(loessMSI[(nyear-lastyears+1),s])*100/exp(loessMSI[1,s])
}
pct_CHANGE_long <- round(mean(pct_CHANGE[,1]),digits=3)
sd_pct_CHANGE_long <- round(sd(pct_CHANGE[,1]), digits=3)
pct_CHANGE_short <- round(mean(pct_CHANGE[,2]),digits=3)
sd_pct_CHANGE_short <- round(sd(pct_CHANGE[,2]), digits=3)

# significance of percentage change
significance_PCT_long <- NA
if (abs(pct_CHANGE_long)-2.58*sd_pct_CHANGE_long > 0) { significance_PCT_long <- "p<0.01" } else
  if (abs(pct_CHANGE_long)-1.96*sd_pct_CHANGE_long > 0) { significance_PCT_long <- "p<0.05" } else
  {significance_PCT_long <- "n.s."}
significance_PCT_short <- NA
if (abs(pct_CHANGE_short)-2.58*sd_pct_CHANGE_short > 0) { significance_PCT_short <- "p<0.01" } else
  if (abs(pct_CHANGE_short)-1.96*sd_pct_CHANGE_short > 0) { significance_PCT_short <- "p<0.05" } else
  {significance_PCT_short <- "n.s."}

# Test for difference in smoothed trend value between each year and 'testyear'
# YEARTEST <- array(NA, dim=c(nyear, 4))
# for (y in 1:nyear) {
#   YEARTEST[y,1] <- round(mean(Difftest[y,]), digits=3)
#  YEARTEST[y,2] <- round(sd(Difftest[y,]), digits=3)
#  YEARTEST[y,3] <- round(YEARTEST[y,1]-1.96*YEARTEST[y,2], digits=3)
#  YEARTEST[y,4] <- round(YEARTEST[y,1]+1.96*YEARTEST[y,2], digits=3)
# }

# create output for flexible trend estimates
smoothMSI <- array(NA, dim=c(nyear, 13))
for (y in 1:nyear) {
  smoothMSI[y,1] <- round(mean(loessMSI[y,]), digits=4) # smooth MSI on log scale
  smoothMSI[y,2] <- round(sd(loessMSI[y,]), digits=4) # SE of smooth MSI on log scale
  smoothMSI[y,3] <- round(mean(Diff[y,]), digits=4) # Difference smooth MSI with last year on log scale
  smoothMSI[y,4] <- round(sd(Diff[y,]), digits=4) # SE of difference with ast year
  smoothMSI[y,12] <- round(smoothMSI[y,1]-1.96*smoothMSI[y,2], digits=2) # lower CI of smooth MSI on log scale
  smoothMSI[y,13] <- round(smoothMSI[y,1]+1.96*smoothMSI[y,2], digits=2) # upper CI of smooth MSI on log scale
}

# Trendclassification, based on smoothed trends (Soldaat et al. 2007 (J. Ornithol. DOI 10.1007/s10336-007-0176-7))
for (y in 1:nyear) {
  smoothMSI[y,5] <- round(smoothMSI[nyear,1]/smoothMSI[y,1], digits=4)		# = TCR
  smoothMSI[y,6] <- round(smoothMSI[y,5]-1.96*(smoothMSI[y,4]/smoothMSI[y,1]), digits=4)	# = CI- TCR
  smoothMSI[y,7] <- round(smoothMSI[y,5]+1.96*(smoothMSI[y,4]/smoothMSI[y,1]), digits=4)	# = CI+ TCR
  smoothMSI[y,8] <- round(exp(log(smoothMSI[y,5])/(nyear-y)), digits=4)		# = YCR
  smoothMSI[y,9] <- round(exp(log(smoothMSI[y,6])/(nyear-y)), digits=4)		# = CI- YCR
  smoothMSI[y,10] <- round(exp(log(smoothMSI[y,7])/(nyear-y)), digits=4)		# = CI+ YCR
}
for (y in 1:(nyear-1)) {
  if (smoothMSI[y,9] > 1.05) {smoothMSI[y,11] <- 1} else
    if (smoothMSI[y,10] < 0.95) {smoothMSI[y,11] <- 6} else
      if (smoothMSI[y,9] > 1.00) {smoothMSI[y,11] <- 2} else
        if (smoothMSI[y,10] < 1.00) {smoothMSI[y,11] <- 5} else
          if ((smoothMSI[y,9] - 0.95)*(1.05 - smoothMSI[y,10]) < 0.00) {smoothMSI[y,11] <- 3} else
            if ((smoothMSI[y,10]) - (smoothMSI[y,9]) > 0.10) {smoothMSI[y,11] <- 3} else
            {smoothMSI[y,11] <- 4}
}
TrendClass_flex <- matrix(NA, nrow= nyear, ncol=1)
for (y in 1:(nyear-1)) {
  if (smoothMSI[y,9] > 1.05) {TrendClass_flex[y] <- "strong_increase" } else
    if (smoothMSI[y,10] < 0.95) { TrendClass_flex[y] <- "steep_decline" } else
      if (smoothMSI[y,9] > 1.00) { TrendClass_flex[y] <- "moderate_increase"} else
        if (smoothMSI[y,10] < 1.00) { TrendClass_flex[y] <- "moderate_decline" } else
          if ((smoothMSI[y,9] - 0.95)*(1.05 - smoothMSI[y,10]) < 0.00) { TrendClass_flex[y] <- "uncertain"} else
            if ((smoothMSI[y,10]) - (smoothMSI[y,9]) > 0.10) { TrendClass_flex[y] <- "uncertain" } else
            {TrendClass_flex[y] <- "stable"}
}

# rescaling (for presentation of plot)
rescale <- NA
if (index_smooth =="INDEX") {rescale <- 100/meanMSI[plotbaseyear]} else
  if (index_smooth =="SMOOTH") {rescale <- 100/exp(smoothMSI[plotbaseyear,1])} else
  {rescale <- NA}
simMSImean <- round(as.vector(rescale*meanMSI), digits=2)
simMSIsd <- round(as.vector(rescale*stdevMSI), digits=2)
uppCI_MSI <- round(rescale*CI[,2], digits=2)
lowCI_MSI <- round(rescale*CI[,1], digits=2)
trend_flex <- round(rescale*exp(smoothMSI[,1]), digits=2)
lowCI_trend_flex <- round(rescale*exp(smoothMSI[,12]), digits=2)
uppCI_trend_flex <- round(rescale* exp(smoothMSI[,13]), digits=2)

# create output file for MSI + smoothed trend
jobnameRESULTS <- paste (jobname, "_RESULTS.csv", sep = "")
RES <- as.data.frame(cbind(uyear, simMSImean, simMSIsd, lowCI_MSI, uppCI_MSI, trend_flex, lowCI_trend_flex, uppCI_trend_flex))
RES$trend_class <- TrendClass_flex
names(RES) <- c("year", "MSI", "sd_MSI", "lower_CL_MSI", "upper_CL_MSI", "Trend", "lower_CL_trend", "upper_CL_trend", "trend_class")
write.csv2(RES, file=paste0(results_folder, "/", jobnameRESULTS), row.names=FALSE, quote=FALSE)

# create output file with all linear trends
SIMTRENDS <- t(rbind(lrMSI[1,],lrMSI_short[1,]))
jobnameSIMTRENDS <- paste (jobname, "_SIMTRENDS.csv", sep = "")
write.csv2(SIMTRENDS, file=paste0(results_folder, "/", jobnameSIMTRENDS), row.names=FALSE)

# create output for linear trend estimates and % change
rownames <- rbind("overall trend","SE overall trend", "trend last years", "SE trend last years", "changepoint",
                  "trend before changepoint", "SE trend before changepoint", "trend after changepoint", "SE trend after changepoint",
                  "% change", "SE % change", "% change last years", "SE % change last years")
output <- cbind(SLOPE_mult, sdSLOPE_mult, SLOPE_short_mult, sdSLOPE_short_mult,
                changepoint, SLOPE_before_mult, sdSLOPE_before_mult, SLOPE_after_mult, sdSLOPE_after_mult,
                pct_CHANGE_long, sd_pct_CHANGE_long, pct_CHANGE_short, sd_pct_CHANGE_short)
TRENDS <- as.data.frame(t(output), row.names=rownames)
TRENDS$significance <- ""
TRENDS["changepoint", "significance"] <- significance
TRENDS[1, "significance"] <- TrendClass
TRENDS[3, "significance"] <- TrendClass_short
TRENDS[6, "significance"] <- TrendClass_before
TRENDS[8, "significance"] <- TrendClass_after
TRENDS[10, "significance"] <- significance_PCT_long
TRENDS[12, "significance"] <- significance_PCT_short
names(TRENDS) <- c("value", "significance")
jobnameTRENDS <- paste (jobname, "_TRENDS.csv", sep = "")
write.csv2(TRENDS, file=paste0(results_folder, "/", jobnameTRENDS))

# graph without error bars
limits <- aes(ymax = simMSImean+simMSIsd, ymin=simMSImean-simMSIsd)
jobnameGRAPH <- paste (jobname, "_GRAPH.jpg", sep = "")
x_position <- ifelse(SLOPE>0, maxyear-nyear/1.5, minyear+1)
y_position <- 50
legend10 <- paste(nspecies, "species")
legend11 <- paste("overall trend:", round(SLOPE_mult*100-100, digits=1), "% / yr,", TrendClass)
legend12 <- paste("last", lastyears, "years:", round(SLOPE_short_mult*100-100, digits=1), "% / yr,", TrendClass_short)
ylab <- paste("MSI (",plotbaseyear+minyear-1,"= 100 )")
lastyear01 <- c(rep(0,nyear-lastyears), rep(1,lastyears))
ggplot(RES, aes(x=year, y=MSI))+
  scale_color_manual(values=c("blue", "dark green"))+
  geom_point(colour = "dark green",size=3)+
  ylim(0, NA)+
  ylab(ylab)+
  ggtitle(jobname)+
  theme(plot.title = element_text(size = 25, face = "bold"),
        axis.title.x=element_blank(),
        axis.title.y=element_text(size=20,face="bold"),
        axis.text = element_text(size = 20),
        panel.background = element_blank(),
        panel.border = element_rect(colour = "black", fill=NA, size=1))+
  geom_ribbon(aes(ymin=lowCI_trend_flex, ymax=uppCI_trend_flex), alpha=0.2)+
  geom_line(aes(y=trend_flex), colour="dark green", size=1)+
  annotate("text", x=x_position, y=y_position, label = legend10, size=7, fontface=2, hjust=0)+
  annotate("text", x=x_position, y=y_position-15, label = legend11, size=7, hjust=0)+
  annotate("text", x=x_position, y=y_position-30, label = legend12, size=7, hjust=0)
ggsave(paste0(results_folder, "/", jobnameGRAPH), width = 10, height = 6)


# graph with error bars
# limits <- aes(ymax = simMSImean+simMSIsd, ymin=simMSImean-simMSIsd)
jobnameGRAPH2 <- paste (jobname, "_GRAPH2.jpg", sep = "")
ggplot(RES, aes(x=year, y=MSI))+
  scale_color_manual(values=c("blue", "dark green"))+
  geom_point(colour = "dark green",size=3)+
  ylim(0, NA)+
  ylab(ylab)+
  ggtitle(jobname)+
  theme(plot.title = element_text(size = 25, face = "bold"),
        axis.title.x=element_blank(),
        axis.title.y=element_text(size=20,face="bold"),
        axis.text = element_text(size = 20),
        panel.background = element_blank(),
        panel.border = element_rect(colour = "black", fill=NA, size=1))+
  geom_ribbon(aes(ymin=lowCI_trend_flex, ymax=uppCI_trend_flex), alpha=0.2)+
  geom_line(aes(y=trend_flex), colour="dark green", size=1)+
  geom_pointrange(limits, colour="dark green")+
  annotate("text", x=x_position, y=y_position, label = legend10, size=7, fontface=2, hjust=0)+
  annotate("text", x=x_position, y=y_position-15, label = legend11, size=7, hjust=0)+
  annotate("text", x=x_position, y=y_position-30, label = legend12, size=7, hjust=0)
ggsave(paste0(results_folder, "/", jobnameGRAPH2), width = 10, height = 6)

write.csv(meanMSI, paste0(results_folder, "/", jobname,'_meanMSI.csv'), row.names = F)
write.csv(stdevMSI, paste0(results_folder, "/", jobname,'_sdMSI.csv'), row.names = F)

# Add index name and return results
RES$IndexName <- IndexName


# Save the results for the selected habitat.
write.csv(RES, file.path(results_folder, paste0("Results_", IndexName, "_MSI_OCDE_data_til_", analysis_year, ".csv")), row.names=F)


#===============================================================================#


#===============================================================================#
# re-do the graph for mountain birds - no combined time-series
#===============================================================================#


# 8. Mountain plot ------------------------------------------------------------
if (IndexName == 'Mountain') {
# Mountain bird MSI plot — run after calculating the mountain MSI
mountain_plot <- local({
  base_year <- 2008L
  base_type <- "SMOOTH"  # Use "INDEX" to anchor the annual point instead.
  years <- as.integer(uyear)
  draws <- as.matrix(simMSI)  # Log-scale MSI simulations: years by simulations.
  expected_years <- sort(unique(IndSpecies.dat_mountain$Year))
  expected_species <- length(unique(IndSpecies.dat_mountain$Code))

  if (!identical(years, as.integer(expected_years)) ||
      nrow(draws) != length(years) || ncol(draws) < 2L ||
      length(meanMSI) != length(years) || length(stdevMSI) != length(years) ||
      expected_species != 8L || nspecies != expected_species) {
    stop("Run the mountain MSI first. The current results do not match its years and species count.")
  }

  ref <- match(base_year, years)
  if (is.na(ref)) stop("The mountain MSI has no 2008 reference year.")
  if (any(!is.finite(meanMSI)) || any(!is.finite(stdevMSI)) ||
      any(meanMSI <= 0) || any(stdevMSI < 0)) {
    stop("Check the annual mountain MSI values and standard deviations.")
  }

  # Smooth each simulation on the log scale.
  smoothed <- vapply(seq_len(ncol(draws)), function(j) {
    fit_data <- data.frame(year = years, log_msi = draws[, j])
    fit_data <- fit_data[is.finite(fit_data$log_msi), , drop = FALSE]
    if (nrow(fit_data) < 4L) return(rep(NA_real_, length(years)))

    fit <- stats::loess(
      log_msi ~ year, data = fit_data, span = 0.75, degree = 2
    )
    as.numeric(stats::predict(fit, newdata = data.frame(year = years)))
  }, numeric(length(years)))

  if (any(rowSums(is.finite(smoothed)) < 2L)) {
    stop("Fewer than two finite LOESS predictions in one or more years.")
  }

  log_trend <- rowMeans(smoothed, na.rm = TRUE)
  log_trend_sd <- apply(smoothed, 1L, stats::sd, na.rm = TRUE)

  multiplier <- switch(
    base_type,
    SMOOTH = 100 / exp(log_trend[ref]),
    INDEX = 100 / meanMSI[ref],
    stop("base_type must be SMOOTH or INDEX.")
  )

  annual <- multiplier * as.numeric(meanMSI)
  annual_sd <- multiplier * as.numeric(stdevMSI)

  plot_data <- data.frame(
    year = years,
    annual = annual,
    annual_lower = annual - annual_sd,
    annual_upper = annual + annual_sd,
    trend = multiplier * exp(log_trend),
    trend_lower = multiplier * exp(log_trend - 1.96 * log_trend_sd),
    trend_upper = multiplier * exp(log_trend + 1.96 * log_trend_sd)
  )

  ggplot2::ggplot(plot_data, ggplot2::aes(x = year)) +
    ggplot2::geom_ribbon(
      ggplot2::aes(ymin = trend_lower, ymax = trend_upper),
      fill = "grey65", alpha = 0.45
    ) +
    ggplot2::geom_line(
      ggplot2::aes(y = trend), colour = "darkgreen", linewidth = 1
    ) +
    ggplot2::geom_pointrange(
      ggplot2::aes(y = annual, ymin = annual_lower, ymax = annual_upper),
      colour = "darkgreen"
    ) +
    ggplot2::expand_limits(y = 0) +
    ggplot2::annotate(
      "text", x = min(years) + 1, y = 50, hjust = 0, size = 6,
      fontface = "bold", label = paste(expected_species, "species")
    ) +
    ggplot2::annotate(
      "text", x = min(years) + 1, y = 35, hjust = 0, size = 6,
      label = paste0("overall trend: ", round(100 * (SLOPE_mult - 1), 1),
                     " % / yr, ", TrendClass)
    ) +
    ggplot2::annotate(
      "text", x = min(years) + 1, y = 20, hjust = 0, size = 6,
      label = paste0("last ", lastyears, " years: ",
                     round(100 * (SLOPE_short_mult - 1), 1),
                     " % / yr, ", TrendClass_short)
    ) +
    ggplot2::labs(
      title = "Mountain bird indicator",
      x = NULL,
      y = sprintf("MSI (%d = 100)", base_year),
      caption = "Annual points ± 1 SD. Shading shows the approximate 95% interval for the smoothed estimate."
    ) +
    ggplot2::theme_bw(base_size = 14)
})

print(mountain_plot)

ggplot2::ggsave(
  filename = file.path(results_folder, "MountainBirds_code63_GRAPH2.png"),
  plot = mountain_plot,
  width = 10, height = 6, dpi = 300
)

#===============================================================================#
#===============================================================================#
}
