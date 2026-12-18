#######################################
# FUNCTIOSN FOR WORKING WITH NCEI ISD URLS
#######################################

### PACKAGES
box::use(
  arrow,
  httr2,
  purrr,
  r/core[...],
  stringr,
  tibble
  )


### URL BUILDER
#'@export
build_csv_url <- function(
  base_url = "https://ncei.noaa.gov/oa/global-historical-climatology-network",
  directory = "hourly",
  subdirectory = "access",
  by = "by-year",
  year,
  filetype = "psv",
  station_id
  ) {
  
   paste0(
    base_url,
    "/",
    directory,
    "/",
    subdirectory,
    "/",
    by,
    "/",
    year,
    "/",
    filetype,
    "/GHCNh_",
    station_id,
    "_",
    year,
    ".psv"
    )
  
  
}

#check url exists
#'@export
check_url <- function(url) {
  
  tryCatch({
    response <- httr2$request(url) |>
      httr2$req_perform()  # Attempt to perform the request
    
    # Check if the response status is 200 (OK)
    if (httr2$resp_status(response) == 200) {
      message("URL is valid: ", url)
      return(TRUE)
      } else {
        warning("URL returned status code: ", httr2$resp_status(response))
      return(FALSE)
        }
    }, error = function(e) {
      warning("Invalid URL: ", url, "\nError message: ", e$message)
      return(FALSE)
      })
}
