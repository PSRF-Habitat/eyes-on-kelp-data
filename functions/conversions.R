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


#' Extract mean conductivity, sea pressure, and temperature measurements near logger depths
#'
#' @param ctd_profile The CTD depth profile dataframe
#' @param target_depth_m The desired depth (meters) at which to extract measurements
#' @param buffer_m Range around extraction depth to average salinity 
#'
#' @returns Dataframe 
#'
#' @examples
extract_at_depth <- function(ctd_profile, target_depth_m, buffer_m = 0.25){
  
  # Find measurements within desired depth window
  near <- ctd_profile |>
    filter(abs(depth_meter - target_depth_m) <= buffer_m)
  
  # Handle situations where no measurements are within desired depth window by grabbing closest option
  if (nrow(near) == 0){
    near <- ctd_profile |>
      slice(which.min(abs(depth_meter - target_depth_m)))
  }
  
  # Calculate mean conductivity, pressure, and temperature within desired depth window
  tibble(
    conductivity_uscm = mean(
      near$conductivity_micro_siemens_per_centimeter,
      na.rm = TRUE
    ),
    pressure_dbar = mean(
      near$pressure_decibar,
      na.rm = TRUE
    ),
    temp_c = mean(
      near$temperature_celsius,
      na.rm = TRUE
    )
  )
  
} # END extract_at_depth













