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
read_ctd_meta <- function(){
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





