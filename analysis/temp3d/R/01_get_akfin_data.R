library(coldpool)

channel <- coldpool:::get_connected(schema = "AFSC")

sid <- c(47, 52)

for(ii in sid) {
  
  survey_definition_id <- ii
  
# Setup
if(all(survey_definition_id == 47)) {
  utmcrs <- "EPSG:32605"
  region <- "GOA"
  min_year <- 1996
  subarea_levels <- c("Western Gulf of Alaska", "Eastern Gulf of Alaska") # Panel/timeseries order
}

if(all(survey_definition_id == 52)) {
  utmcrs <- "EPSG:32660"
  region <- "AI"
  min_year <- 1994
  subarea_levels <- c("Western Aleutians", "Central Aleutians", "Eastern Aleutians") # Panel/timeseries order
}

haul_data <- 
  RODBC::sqlQuery(
    channel = channel,
    query = 
      paste0("select 
      c.survey_definition_id,
      c.vessel_id as vessel, 
      c.cruise, 
      c.year,
      h.haul, 
      h.latitude_dd_start, 
      h.latitude_dd_end, 
      h.longitude_dd_start, 
      h.longitude_dd_end, 
      h.date_time_start,
      h.station, 
      h.stratum,
      h.depth_gear_m, 
      h.depth_m, 
      h.surface_temperature_c, 
      h.gear_temperature_c 
      from 
      gap_products.cruise c,
      gap_products.haul h 
             where survey_definition_id = ", survey_definition_id,
             " and c.cruisejoin = h.cruisejoin 
             and year >= ", min_year
      )
  )

# Remove late July-August central AI hauls from near Seguam and Amukta Passes

if(region == "AI") {
  dplyr::filter(haul_data, lubridate::yday(DATE_TIME_START) > 205, LONGITUDE_DD_START < 0)
}

saveRDS(haul_data, file = here::here("data", region, paste0(region, "_akfin_haul.rds")))

}
