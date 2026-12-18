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

#ROW-LEVEL CALCS
#'@export
calc_row_level_cols <- function(obs_df) {
  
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
  
  #flag overlapping stations and pick most recent, where applicable
  obs_df <- obs_df |>
    dplyr$left_join(station_map, by = c("STATION" = "GHCN_ID"))
  
  if(!is.na(unique(obs_df[["MATCH_ID"]]))) {
    
    
    
  }
  
  
}