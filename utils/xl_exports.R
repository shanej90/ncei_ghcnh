####################
# FUNCTIONS FOR WORKING WITH EXCEL EXPORTS
##########################

### PACKAGES
box::use(
  ../visualisation/plotting,
  
  ggplot2,
  openxlsx,
  stringr
  )

### CALCULATE COLUMN WIDTHS
#'@export
calc_col_widths <- function(df) {
  
  #col heads
  col_names <- names(df)
  
  #length of col names
  col_n_length <- stringr$str_length(col_names)
  
  #max data width
  col_data_widths <- c()
  
  #loop through each column
  for(c in c(1:length(col_names))) {
    
    #column data
    cd <- df[[c]]
    
    #find max length
    ml <- max(stringr$str_length(cd))
    
    #add to vector
    col_data_widths[c] <- ml
    
  }
  
  #final col_widths
  pmax(col_n_length, col_data_widths)
  
}

### RUN EXPORT

#'@export
export_data <- function(station, output_folder, station_df, month_list, annual_list) {
  
  #station metadata
  if(stringr$str_length(station) < 11) {
    station_name <- station_df$STATION.NAME[match(station, paste0(substring(station_df$USAF, 2, 1000), station_df$WBAN))]
    station_lat <- station_df$LAT[match(station, paste0(substring(station_df$USAF, 2, 1000), station_df$WBAN))]
    station_lon <- station_df$LON[match(station, paste0(substring(station_df$USAF, 2, 1000), station_df$WBAN))]
    station_elev <- station_df$ELEV.M.[match(station, paste0(substring(station_df$USAF, 2, 1000), station_df$WBAN))]
  } else {
    station_name <- station_df$STATION.NAME[match(station, paste0(station_df$USAF, station_df$WBAN))]
    station_lat <- station_df$LAT[match(station, paste0(station_df$USAF, station_df$WBAN))]
    station_lon <- station_df$LON[match(station, paste0(station_df$USAF, station_df$WBAN))]
    station_elev <- station_df$ELEV.M.[match(station, paste0(station_df$USAF, station_df$WBAN))]
    
  }
  
  #create workbook
  wb <- openxlsx$createWorkbook()
  
  #add sheets
  openxlsx$addWorksheet(wb, "Metadata", gridLines = F)
  openxlsx$addWorksheet(wb, "Monthly", gridLines = F)
  openxlsx$addWorksheet(wb, "Annual", gridLines = F)
  
  #write metadata
  openxlsx$writeData(wb, sheet = 1, x = paste0("STATION ID: ", station))
  openxlsx$writeData(wb, sheet = 1, x = paste0("STATION NAME: ", station_name), startRow = 2)
  openxlsx$writeData(wb, sheet = 1, x = paste0("STATION LATITUDE: ", station_lat), startRow = 3)
  openxlsx$writeData(wb, sheet = 1, x = paste0("STATION LONGITUDE: ", station_lon), startRow = 4)
  openxlsx$writeData(wb, sheet = 1, x = paste0("STATION ELEVATION: ", station_elev), startRow = 5)
  
  #write monthly data
  openxlsx$writeDataTable(
    wb,
    sheet = 2,
    x = month_list[[station]]
    )
  
  #write annual data
  openxlsx$writeDataTable(
    wb,
    sheet = 3,
    x = annual_list[[station]]
    )
  
  #set column lengths
  monthly_column_widths <- calc_col_widths(month_list[[station]])
  openxlsx$setColWidths(wb, 2, cols = 1:ncol(month_list[[station]]), widths = monthly_column_widths)
  
  annual_column_widths <- calc_col_widths(annual_list[[station]])
  openxlsx$setColWidths(wb, 3, cols = 1:ncol(annual_list[[station]]), widths = annual_column_widths)
  
  #generate and print plots
  p <- plotting$plot_map(station_lat, station_lon)
  ggplot2$ggsave("map.jpg", plot = p, device = "jpeg", width = 24, height = 18, units = "cm", dpi = 300)
  openxlsx$insertImage(wb, 1, width = 24, file = "map.jpg", height = 18, units = "cm", startRow = 7, startCol = 1)
  
  p <- plotting$plot_temp_by_month(month_list[[station]])
  ggplot2$ggsave("plot1.jpg", plot = p, device = "jpeg", width = 12, height = 9, units = "cm", dpi = 300)
  openxlsx$insertImage(wb, 2, width = 12, file = "plot1.jpg", height = 9, units = "cm", startRow = 15, startCol = 1)
  
  p <- plotting$plot_days_below_threshold(month_list[[station]]) 
  ggplot2$ggsave("plot2.jpg", plot = p, device = "jpeg", width = 12, height = 9, units = "cm", dpi = 300)
  openxlsx$insertImage(wb, 2, file = "plot2.jpg", width = 12, height = 9, units = "cm", startRow = 15, startCol = 10)
  
  p <- plotting$plot_days_above_threshold(month_list[[station]])
  ggplot2$ggsave("plot3.jpg", plot = p, device = "jpeg", width = 12, height = 9, units = "cm", dpi = 300)
  openxlsx$insertImage(wb, 2, file = "plot3.jpg",  width = 12, height = 9, units = "cm", startRow = 15, startCol = 16)
  
  p <- plotting$plot_prcp(month_list[[station]])
  ggplot2$ggsave("plot4.jpg", plot = p, device = "jpeg", width = 12, height = 9, units = "cm", dpi = 300)
  openxlsx$insertImage(wb, 2, width = 16, file = "plot4.jpg", height = 12, units = "cm", startRow = 34, startCol = 1)
  
  p <- plotting$plot_days_above_prcp_threshold(month_list[[station]])
  ggplot2$ggsave("plot5.jpg", plot = p, device = "jpeg", width = 12, height = 9, units = "cm", dpi = 300)
  openxlsx$insertImage(wb, 2, width = 16, file = "plot5.jpg", height = 12, units = "cm", startRow = 34, startCol = 12)
  
  #export
  openxlsx$saveWorkbook(
    wb,
    paste0(
      "outputs/", 
      output_folder, 
      "/", 
      stringr$str_to_lower(station_name) |> stringr$str_replace_all("/", "-") |> stringr$str_replace_all(":", ""),
      ".xlsx"
      ),
    overwrite = T
    )
  
  file.remove("map.jpg")
  file.remove("plot1.jpg")
  file.remove("plot2.jpg")
  file.remove("plot3.jpg")
  file.remove("plot4.jpg")
  file.remove("plot5.jpg")
  
} 
