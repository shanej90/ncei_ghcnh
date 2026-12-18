##############################################
# FUNCTIONS FOR PROCESSING DATA AFTER DOWNLOAD
###########################################

### PACKAGES
box::use(
  ./get_data,
  
  dplyr,
  hms,
  lubridate,
  r/core[...],
  stringr
  )

### PROCESS MATCHING STATIONS
handle_duplicate_stations <- function(station_id, station_map = get_data$map_stations) {
  
  #TODO: test - remove
  station_id <- "UKI0000EGTE"
  station_map <- get_data$map_stations()
  
  #we can stop if not in table at all
  if(!station_id %in% station_map$MATCH_ID & !station_id %in% station_map$GHCN_ID) {
    
    message("Station '", station_id, "' not found in station_map; returning as-is.")
    return(station_id)
    
  }
  
  # check it apoears in the match column
  if(station_id %in% station_map$MATCH_ID) {
    
    match_rows <- which(station_map$MATCH_ID %in% station_id)
    match_ids <- station_map$GHCN_ID[match_rows]
    
  }
  
  #for symmetrical atching, come from the other end
  if(station_id %in% station_map$GHCN_ID) {
    
    id_rows <- which(station_map$GHNC_ID %in% station_id)
    id_ids <- station_map$MATCH_ID[id_rows]
    
    match_ids <- c(station_id, match_ids, id_ids) |> unique()
    
  }
  
}

#ROW-LEVEL CALCS
#'@export
calc_row_level_cols <- function(obs_df) {
  
  #TODO: remove - test
  obs_df <- get_data$get_data(url = "https://www.ncei.noaa.gov/oa/global-historical-climatology-network/hourly/access/by-year/2025/psv/GHCNh_UKM00003844_2025.psv")
  
  #all-caps headers
  col_heads <- colnames(obs_df) |> stringr$str_to_upper()
  colnames(obs_df) <- col_heads
  
  #calc cols and standardisation
  obs_df <- obs_df |>
    dplyr$transmute(
      STATION,
      TIME = hms$as_hms(DATE),
      DATE = lubridate$as_date(DATE),
      YEAR,
      MONTH,
      DAY,
      TEMPERATURE,
      DEW_POINT_TEMPERATURE,
      WET_BULB_TEMPERATURE,
      RELATIVE_HUMIDITY,
      WIND_DIRECTION,
      WIND_SPEED,
      PRECIPITATION,
      GT_025MM = ifelse(PRECIPITATION >= 0.25, 1, 0),
      GT_1MM = ifelse(PRECIPITATION >= 1, 1, 0),
      GT_10MM = ifelse(PRECIPITATION >= 10, 1, 0)
      )
  
  
}

### BIND YEARS
bind_years <- function(tbc, station_map = map_stations()) {
  
  #TODO: this step should probably end up in its own fucntion
  #flag overlapping stations and pick most recent, where applicable
  obs_df <- obs_df |>
    dplyr$left_join(station_map, by = c("STATION" = "GHCN_ID"))
  
  if(!is.na(unique(obs_df[["MATCH_ID"]]))) {
    
    
    
  }
  
  
}