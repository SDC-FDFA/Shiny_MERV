
# GNI per capita

get_wb_b_1_gni_pc <- function(countries, years) {
  wb_base_url <- "https://data360api.worldbank.org"
  wb_endpoint <- "/data360/data"
  
  # countries <- c("AFG", "PAK", "IRN")
  # years <- c(2018, 2020, 2022)
  # Build and execute the request
  
  records <- data360_get_all("WB_WDI", "WB_WDI_NY_GNP_PCAP_CD", countries)
  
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

gni_pc_label = c("Low Income", "Lower-Middle", "Upper-Middle", "High Income")
gni_pc_min   = c(0,      1136,         4496,      13935)
gni_pc_max   = c(1136,     4496,         13935,      20000)
gni_pc_color = c("#823a53", "#ef7d00", "#60b3b1", "#0d8b96")
