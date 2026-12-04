########## CONVERT LOGGER DATA UNITS ##########
# Conductivity to salinity, salinity corrected dissolved oxygen, calibrated PAR, absolute to sea pressure

########## SALINITY ##########

# ---- Single-point calibration to in-situ conductivity measurement with CTD ----

## ---- Read and extract CTD data ----
### Helper functions ----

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


### Extract surface and bottom CTD measurements ----

#' Extract cast values at target depths. Applies functions written above
#'
#' @param path Filepath to CTD depth profile .csvs
#' @param surface_depth_m Depth of buoy surface housing
#' @param bottom_depth_m Depth of buoy bottom housing
#'
#' @returns A 2 row dataframe containing surface and bottom conductivity, pressure, and temp measurements
#'
extract_cast_values <- function(path, surface_depth_m = 1, bottom_depth_m = NULL){
  
  # Read CTD profile
  ctd_profile <- read_ctd(path)
  
  # Extract maximum recorded depth
  # Assuming cast reaches the seafloor, max_depth - 1 is used when  buoy install depth unknown
  max_depth <- max(ctd_profile$depth_meter, na.rm = TRUE)
  
  # Determine bottom target depth
  # Use estimated buoy install depth - 1 when available. When NULL, use max cast depth - 1
  bottom_target <- if (is.null(bottom_depth_m)) {
    max_depth - 1
  } else {
    bottom_depth_m - 1
  }
  
  # Check if the bottom target exceeds the cast depth
  # Warns for scenarios when the cast may not have reached the bottom housing
  if (bottom_target > max_depth) {
    warning(basename(path), ": bottom target (", bottom_target,
            " m) is deeper than the cast (", max_depth,
            " m); using nearest point.")
  }
  
  # Extract surface and bottom measurements
  bind_rows(
    extract_at_depth(ctd_profile, surface_depth_m) |>
      mutate(position = "surface"),
    extract_at_depth(ctd_profile, bottom_target) |>
      mutate(position = "bottom")
  ) |>
    # Some extra info
    mutate(cast_filename = basename(path),
           cast_max_depth = max_depth)
  
} # END extract_cast_values















