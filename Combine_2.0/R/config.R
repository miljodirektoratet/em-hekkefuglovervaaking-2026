# R/config.R
# Loads all configuration, paths, and lookup tables into a single config list.
# This is the only place where hard-coded paths and settings live.

load_config <- function(combine_path, base_year, year_from, species_excluded = NA) {

  data_path   <- file.path(combine_path, "data")
  output_path <- file.path(combine_path, "output")
  dir.create(output_path, showWarnings = FALSE)

  dictionary     <- read.table(file.path(combine_path, "combine_dictionary.csv"),
                               sep = ";", dec = ".", header = TRUE)
  sp_countries   <- read.table(file.path(combine_path, "01_Popsize.csv"),
                               sep = ";", dec = ".", header = TRUE)
  countries_file <- read.table(file.path(combine_path, "Countries.csv"),
                               sep = ";", dec = ".", header = TRUE)
  species_file   <- read.table(file.path(combine_path, "Species.csv"),
                               sep = ";", dec = ".", header = TRUE, quote = "\"")



  list(
    combine_path     = combine_path,
    data_path        = data_path,
    output_path      = output_path,
    base_year        = base_year,
    year_from        = year_from,
    dictionary       = dictionary,
    sp_countries     = sp_countries,
    countries_file   = countries_file,
    species_file     = species_file,
    species_excluded = species_excluded
  )
}
