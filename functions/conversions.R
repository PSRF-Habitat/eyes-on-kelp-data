########## CONVERT LOGGER DATA UNITS ##########
# Conductivity to salinity, salinity corrected dissolved oxygen, calibrated PAR, absolute to sea pressure

########## SALINITY ##########
# ---- Single-point calibration to in-situ conductivity measurement with CTD ----
# Helper functions ----

#' Read CTD depth profile metadata rows
#'
#' @param path File path to CTD .csvs
#' @returns A 1 row dataframe with CTD metadata
#'
read_ctd_meta <- function(path){
  
  # Read file as character vector
  lines <- read_lines(path)
  
  # Extract and clean metadata lines
  meta_lines <- lines[str_starts(lines, "%")] |> # meta rows start with %
    str_remove("^%\\s*") |> # strip the leading % and following space
    keep(~ nzchar(.x)) # drop any blank lines
  
  # Split keys and values, separated by a comma
  meta_split <- str_split(meta_lines, ",", n = 2)
  
  # Convert to a tidy data frame
  tibble(key = map_chr(meta_split, 1), value = map_chr(meta_split, 2)) |>
    pivot_wider(names_from = key, values_from = value) |>
    clean_names()
  
} # END read_ctd_meta()


#' Read CTD depth profile data rows
#'
#' @param path File path to CTD .csvs
#'
#' @returns A dataframe with CTD depth profile data
#'
read_ctd <- function(path){
  
  # Read file as character vector
  lines <- read_lines(path)
  
  # Select first line after metadata rows, which contain a leading %
  data_start <- which(!str_starts(lines, "%"))[1]
  
  # Read CTD data as a dataframe, skipping all metadata rows
  read_csv(path, skip = data_start - 1, show_col_types = FALSE) |>
    clean_names()
  
} # END read_ctd



