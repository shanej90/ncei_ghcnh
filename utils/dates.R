####################################
# FUNCTIONS FOR WORKING WITH DATES
####################################


### PACKAGES
box::use(
  r/core[...]
  )

### FORMAT DATE INTEGERS
#'@export
date_int_to_date <- function(date_int) {
  
  sprintf("%d", date_int) |> as.Date(format = "%Y%m%d")
  
}