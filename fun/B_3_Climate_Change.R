

## Climate Change INFORM
get_wb_b_3_climate_change <- function(countries, years) {
  wb_base_url <- "https://data360api.worldbank.org"
  wb_endpoint <- "/data360/data"
  
  # countries <- c("AFG", "PAK", "IRN")
  # years <- c(2018, 2020, 2022)
  # Build and execute the request
  
  records <- data360_get_all("IMF_CDIR", "IMF_CDIR_ECFRMR", countries)
  
  # response_data <- req_wb |>
  #   resp_body_json()
  # data_values <- response_data$value |>
  #       bind_rows()
  #     #  filter(REF_AREA %in% countries)
  #
  # data_values
  
  
  if (!is.null(records)) {
    data_values <- records |>
      bind_rows() |>
      filter(TIME_PERIOD %in% years) |>
      select(OBS_VALUE, REF_AREA, TIME_PERIOD) |>
      rename(
        value = OBS_VALUE,
        code = REF_AREA,
        year = TIME_PERIOD
      ) |>
      mutate(
        value = as.numeric(value),
        year = as.numeric(year)
      )
    return(data_values)
  } else {
    return(NULL)
  }
}

climate_change_label = c("Very Low", "Low", "Medium", "High", "Very High")
climate_change_min   = c(0,      2,         4,      6,      8)
climate_change_max   = c(2,     4,         6,      8,      10)
climate_change_color = c("#0d8b96" , "#60b3b1", "#f2a758", "#ef7d00", "#823a53")
