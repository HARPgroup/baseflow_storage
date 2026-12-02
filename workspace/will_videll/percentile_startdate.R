library(hydrotools)
library(agws)
library(tidyverse)
basepath <- "/var/www/R"
source("/var/www/R/config.R")
gage_obj <- WaterGageDaily$new(gage_id = "03524000", ds_in = ds)

get_percentile_startdate <- function(gage_obj, year){
  gage_data <- gage_obj$gage_data |>

    # filter flows to the given year in months April to July
    filter(year(time) == year & month(time) %in% c(4,5,6,7))

  gage_data$percentile <- gage_obj$calculate_value_percentile(gage_data$value, gage_data$time, percentile_agg = "month")

  sd <- gage_data$time[which.min(gage_data$percentile)]
  return(sd)
}

## Change this variable for testing
year <- 2026

#Start date chosen by min flow
gage_obj$plot_baseflow_forecast(as.Date(paste0(year,"-11-04")), adjust_start_date = c(paste0(year, "-04-01"), paste0(year, "-07-31")), forecast_days = 0:120, AGWRC = )

#Start date chosen by percentile
percentile_sd <- get_percentile_startdate(gage_obj, year)
gage_obj$plot_baseflow_forecast(percentile_sd, forecast_days = 0:120)




library(dataRetrieval)
va_sites <- read_waterdata_monitoring_location(state_name = "Virginia") |>
  filter(agency_code == "USGS")

