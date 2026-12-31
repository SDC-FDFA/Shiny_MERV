# Freedom House "Functioning of Government" (QoG variable fh_fog), fetched
# from the World Bank Data360 API (database FH_FIW, indicator FH_FIW_C),
# same pattern as the other Data360-backed fetchers (no GitHub raw copy).
#
# NOTE on year labels: Data360 labels this series by Freedom House EDITION
# year (edition N covers calendar year N-1), whereas the QoG standard
# dataset labels it by COVERAGE year. The underlying scores are identical;
# only the year convention differs by +1.

get_fhfgi_c_2_data <- function(countries, years) {
  # countries <- c("AFG", "BGD", "BGR")
  # years <- c(2018, 2020, 2022)
  # Build and execute the request

  records <- data360_get_all("FH_FIW", "FH_FIW_C", countries)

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

fhfgi_label = c("Dysfunctional", "Flawed", "Moderate", "Robust")
fhfgi_min   = c(0,      3,         6,      9)
fhfgi_max   = c(3,      6,         9,      12)
fhfgi_color = c("#823a53", "#ef7d00", "#60b3b1", "#0d8b96")