###########################################
# FUNCTIONS FOR PARSING YAML PARAMETERS##
###############################################

###PACKAGES
box::use(
  r/core[...],
  yaml
  )

#read the yaml file
#' @export
read_params <-function(path = "config/parameters.yaml") {
  
  yaml$read_yaml(path)
  
}

#years
#'@export
parse_years <- function(params = read_params()) {
  
  #params
  year_params <- unlist(params$years)
  
  #get current year
  curr_date <- Sys.Date()
  curr_year <- as.integer(substr(as.character(curr_date), 1, 4))
  
  #include current year
  if(year_params$include_current) {
    years <- c((curr_year - year_params$lookback_years):(curr_year - 1))
  }
  else {
    years <- years <- c((curr_year - (year_params$lookback_years - 1)):(curr_year))
  }
  
  return(years)
  
}

#stations
#' @export
parse_stations <- function(params = read_params()) {
  
  unlist(params$stations)
  
}
