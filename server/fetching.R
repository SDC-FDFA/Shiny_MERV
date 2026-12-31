# server/fetching.R — IC-template panel: loads indicator data from the
# SQLite database (app/data/merv.db) into per-session reactiveVals.
#
# fetching_server() is called once per session from app.R's server(). It
# wires the "Fetch data" button and returns this session's reactiveVals as
# a named list, consumed by ic_monitoring_plots_server() and
# ic_monitoring_word_server() (see app.R).

# Loads each indicator from the database into its reactiveVal.
# specs: list of list(id, label, target), where target is a reactiveVal.
# Returns the labels of indicators with no stored data for the selection.
# Pure helper (no session state); also used by fetching_regional_server().
load_indicators_from_db <- function(specs, codes, years) {
  failed <- character(0)
  for (s in specs) {
    df <- read_indicator(s$id, codes, years)
    if (nrow(df) > 0) {
      s$target(df)
    } else {
      s$target(NULL)
      failed <- c(failed, s$label)
    }
  }
  failed
}

fetching_server <- function(input, output, session) {
  # Reactive values holding the data loaded from the database (app/data/merv.db)
  fetched_ic <- reactiveVal(FALSE)
  fsi_data <- reactiveVal(NULL)
  civil_lib_data <- reactiveVal(NULL)
  stability_data <- reactiveVal(NULL)
  rol_data <- reactiveVal(NULL)
  elect_data <- reactiveVal(NULL)
  # regime_data <- reactiveVal(NULL)
  gdp_growth_data <- reactiveVal(NULL)
  gni_pc_data <- reactiveVal(NULL)
  hdi_data <- reactiveVal(NULL)
  gii_data <- reactiveVal(NULL)
  climate_change_data <- reactiveVal(NULL)
  risk_index_data <- reactiveVal(NULL)
  cpi_data <- reactiveVal(NULL)
  fhfgi_data <- reactiveVal(NULL)
  # fgi_data <- reactiveVal(NULL)
  # gov_effectiveness_data <- reactiveVal(NULL)
  # ctrl_corruption_data <- reactiveVal(NULL)
  oda_gni_data <- reactiveVal(NULL)
  ccsi_data <- reactiveVal(NULL)
  bready_resolution_data <- reactiveVal(NULL)

  # Load data from the database when the button is clicked (no API calls)
  observeEvent(input$fetch_data, {
    req(input$main_country, input$years)

    countries <- c(input$main_country, input$comparison_countries)
    years <- as.numeric(input$years)

    specs <- list(
      list(id = "fsi", label = "Fragile States Index", target = fsi_data),
      list(id = "political_stability", label = "Political Stability Index", target = stability_data),
      list(id = "electoral_democracy", label = "Electoral Democracy Index", target = elect_data),
      list(id = "civil_liberties", label = "Political civil liberties index", target = civil_lib_data),
      list(id = "rule_of_law", label = "Rule of Law Index", target = rol_data),
      list(id = "gdp_growth", label = "GDP growth", target = gdp_growth_data),
      list(id = "income_class", label = "Income classification", target = gni_pc_data),
      list(id = "hdi", label = "Human Development Index", target = hdi_data),
      list(id = "gender_ineq", label = "Gender Inequality Index", target = gii_data),
      list(id = "climate_change", label = "INFORM Climate Change", target = climate_change_data),
      list(id = "risk_index", label = "INFORM Risk Index", target = risk_index_data),
      list(id = "cpi", label = "Corruption Perceptions Index", target = cpi_data),
      list(id = "fog_freedom_house", label = "Functioning of Government", target = fhfgi_data),
      list(id = "oda_gni", label = "ODA/GNI", target = oda_gni_data),
      list(id = "ccsi", label = "Core Civil Society Index", target = ccsi_data),
      list(id = "bready_dispute_resolution", label = "B-READY Dispute Resolution", target = bready_resolution_data)
    )

    showNotification("Loading data from database...", type = "message", duration = 2, id = "fetch")

    failed <- load_indicators_from_db(specs, countries, years)

    fetched_ic(TRUE)

    removeNotification(id = "fetch")
    if (length(failed) == 0) {
      showNotification("All indicators loaded.", type = "message", duration = 2)
    } else {
      showNotification(
        paste0("No stored data for: ", paste(failed, collapse = "; "),
               ". Please refresh by selecting countries and clicking Fetch data."),
        type = "warning", duration = 10
      )
    }
  })

  # This session's reactiveVals, as a named list (keys = variable names).
  list(
    fetched_ic = fetched_ic,
    fsi_data = fsi_data,
    civil_lib_data = civil_lib_data,
    stability_data = stability_data,
    rol_data = rol_data,
    elect_data = elect_data,
    gdp_growth_data = gdp_growth_data,
    gni_pc_data = gni_pc_data,
    hdi_data = hdi_data,
    gii_data = gii_data,
    climate_change_data = climate_change_data,
    risk_index_data = risk_index_data,
    cpi_data = cpi_data,
    fhfgi_data = fhfgi_data,
    oda_gni_data = oda_gni_data,
    ccsi_data = ccsi_data,
    bready_resolution_data = bready_resolution_data
  )
}