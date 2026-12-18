##############################
# FUNCTIONS FOR FETCHING DATA FROM NCEI
##############i##################

### PACKAGES
box::use(
  ../utils/urls,
  
  arrow,
  dplyr,
  r/core[...],
  )

### GET STATIONS
#'@export
get_stations <- function(
    url = "https://www.ncei.noaa.gov/oa/global-historical-climatology-network/hourly/doc/ghcnh-station-list.csv"
    ) {
  
  df <- read.csv(url) |>
    dplyr$select(GHCN_ID, LATITUDE, LONGITUDE, ELEVATION, NAME, WMO_ID, ICAO, ISO_CODE)
  
}

stations <- get_stations()

### STATION MAPPING
# sometimes, perhaps because of slight changes in location(?) the 'same' station has two IDs
# this is a step to try and match them and clean up our station list before processing data further
# we don't have an ID-to-ID map so are relying on coordinates and elevation to merge

#'@export
map_stations <- function(station_data = get_stations()) {
  
  #check station data is a df
  if(!is.data.frame(station_data)) {stop("`station_data` must be a dataframe.")}
  
  #creater an index for row identificatiopn plus boudnaries for similiarity
  #includes dealing with missing elevation data, in which case elevation is 
  # 'ignored' (via setting artificually high differences) as a consideration
  # note this workaround is asymmetric, and symmetric matching is handled later in the pipeline
  index_df <- station_data |>
    dplyr$mutate(
      ELEVATION = dplyr$if_else(abs(ELEVATION) >= 999, NA_real_, ELEVATION),
      index = dplyr$row_number(),
      LAT_LOW_BOUND = LATITUDE - 0.1,
      LAT_UP_BOUND = LATITUDE + 0.1,
      LON_LOW_BOUND = LONGITUDE - 0.1,
      LON_UP_BOUND = LONGITUDE + 0.1,
      ELE_LOW_BOUND = dplyr$if_else(is.na(ELEVATION), -Inf, ELEVATION - 5),
      ELE_UP_BOUND = dplyr$if_else(is.na(ELEVATION), Inf, ELEVATION + 5)
      )
  
  #check 'similar' rows
  check_df <- index_df |>
    dplyr$left_join(
      index_df,
      by = dplyr$join_by(
        between(LATITUDE, LAT_LOW_BOUND, LAT_UP_BOUND),
        between(LONGITUDE, LON_LOW_BOUND, LON_UP_BOUND),
        between(ELEVATION, ELE_LOW_BOUND, ELE_UP_BOUND)
        ),
      relationship = "many-to-many"
      ) |>
    dplyr$filter(
      index.x != index.y &
        !(is.na(ELEVATION.x) & is.na(ELEVATION.y))
      ) |>
    dplyr$transmute(
      GHCN_ID = GHCN_ID.x,
      MATCH_ID = GHCN_ID.y
      )
  
}

### DATA AVAILABILITY CHECK
try_catch_psv <- function(url) {
  
  tryCatch({
    # First attempt
    arrow$read_delim_arrow(
      url,
      delim = "|",
      col_select = c(
        "STATION", "Station_name",
        "DATE", "Year", "Month", "Day",
        "LATITUDE", "LONGITUDE", "ELEVATION",
        "temperature", "dew_point_temperature", "wet_bulb_temperature",
        "wind_direction", "wind_speed",
        "precipitation",
        "relative_humidity"
        )
      )
    }, error = function(e1) {
      message("First attempt failed: ", conditionMessage(e1))
      message("Retrying in three seconds...")
      Sys.sleep(3)
    
    # Second attempt
    tryCatch({
      arrow$read_delim_arrow(
        url,
        delim = "|",
        col_select = c(
          "STATION",
          "DATE", "Year", "Month", "Day",
          "temperature", "dew_point_temperature", "wet_bulb_temperature",
          "wind_direction", "wind_speed",
          "precipitation",
          "relative_humidity"
          )
        )
    }, error = function(e2) {
      message("Second attempt also failed: ", conditionMessage(e2))
      return(NULL)  # Or NA, or any other placeholder you'd like
    })
  })
}

### GET DATA
#'@export
get_data <- function(url) {
  
  #sleep: this function will be used in loops and we want to avoid throttling
  Sys.sleep(1)
  
  #make sure url is reachable
  check <- urls$check_url(url)
  
  if(check) {
    
    df <- try_catch_psv(url)
    
    return(df)
    
  }
  
}


