
## C_4_Core Civil Society Index
get_wb_c_4_ccsi <- function(countries, years) {
  wb_base_url <- "https://data360api.worldbank.org"
  wb_endpoint <- "/data360/data"
  
  # countries <- c("AFG", "PAK", "IRN")
  # years <- c(2018, 2020, 2022)
  # Build and execute the request
  
  records <- data360_get_all("VDEM_CORE", "VDEM_CORE_V2XCS_CCSI", countries)
  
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

ccsi_label = c("Very Weak", "Weak", "Moderately Robust", "Robust", "Very Robust")
ccsi_min   = c(0,      0.2,         0.4,      0.6,      0.8)
ccsi_max   = c(0.2,     0.4,         0.6,      0.8,      1)
ccsi_color = c("#823a53", "#ef7d00", "#f2a758", "#60b3b1", "#0d8b96")
