

## A_1 Fragile States Index (Fund for Peace)
# FFP publishes no API — the index appears once a year as a spreadsheet.
# We keep a committed copy at rawdata/FSI.csv (read relative to the project
# root, like the rest of the codebase) and refresh it by commit when FFP
# publishes a new edition.
get_a_1_fs_index <- function(countries, years) {
  data_values <- read.delim("rawdata/FSI.csv", sep = ";") |>
    filter(year %in% years) |>
    filter(code %in% countries) |>
    mutate(
      value = as.numeric(value),
      year = as.numeric(year)
    )
  return(data_values)
}


# countries <- c("AFG", "PAK", "IRN")
# years <- c(2018, 2020, 2022)
# CLASSIFICATION

fsi_label = c("Sustainable", "Stable", "Warning", "Alert")
fsi_min   = c(0,      30,         60,      90)
fsi_max   = c(30,     60,         90,      120)
fsi_color = c("#0d8b96", "#60b3b1", "#ef7d00", "#823a53")

