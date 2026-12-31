# server/fetching_regional.R — Regional panel: loads indicator data from the
# SQLite database (app/data/merv.db) into per-session reactiveVals.
#
# fetching_regional_server() is called once per session from app.R's server().
# It wires the "Fetch data" button and returns this session's reactiveVals as
# a named list, consumed by regional_plots_server() (see app.R).

fetching_regional_server <- function(input, output, session) {
  # Reactive values holding the data loaded from the database (app/data/merv.db)
  fetched_reg <- reactiveVal(FALSE)
  fsi_data_reg <- reactiveVal(NULL)
  civil_lib_data_reg <- reactiveVal(NULL)
  stability_data_reg <- reactiveVal(NULL)
  rol_data_reg <- reactiveVal(NULL)
  elect_data_reg <- reactiveVal(NULL)
  # regime_data_reg <- reactiveVal(NULL)
  gdp_growth_data_reg <- reactiveVal(NULL)
  gni_pc_data_reg <- reactiveVal(NULL)
  hdi_data_reg <- reactiveVal(NULL)
  gii_data_reg <- reactiveVal(NULL)
  climate_change_data_reg <- reactiveVal(NULL)
  risk_index_data_reg <- reactiveVal(NULL)
  cpi_data_reg <- reactiveVal(NULL)
  fhfgi_data_reg <- reactiveVal(NULL)
  # fgi_data_reg <- reactiveVal(NULL)
  # gov_effectiveness_data_reg <- reactiveVal(NULL)
  # ctrl_corruption_data_reg <- reactiveVal(NULL)
  oda_gni_data_reg <- reactiveVal(NULL)
  ccsi_data_reg <- reactiveVal(NULL)
  bready_resolution_data_reg <- reactiveVal(NULL)

  # Load data from the database when the button is clicked (no API calls).
  # load_indicators_from_db() is defined in server/fetching.R, which is sourced first.
  observeEvent(input$fetch_data_reg, {
    req(input$years_ref)

    countries <- c(input$comparison_countries_reg)
    years <- as.numeric(input$years_ref)

    specs <- list(
      list(id = "fsi", label = "Fragile States Index", target = fsi_data_reg),
      list(id = "political_stability", label = "Political Stability Index", target = stability_data_reg),
      list(id = "electoral_democracy", label = "Electoral Democracy Index", target = elect_data_reg),
      list(id = "civil_liberties", label = "Political civil liberties index", target = civil_lib_data_reg),
      list(id = "rule_of_law", label = "Rule of Law Index", target = rol_data_reg),
      list(id = "gdp_growth", label = "GDP growth", target = gdp_growth_data_reg),
      list(id = "income_class", label = "Income classification", target = gni_pc_data_reg),
      list(id = "hdi", label = "Human Development Index", target = hdi_data_reg),
      list(id = "gender_ineq", label = "Gender Inequality Index", target = gii_data_reg),
      list(id = "climate_change", label = "INFORM Climate Change", target = climate_change_data_reg),
      list(id = "risk_index", label = "INFORM Risk Index", target = risk_index_data_reg),
      list(id = "cpi", label = "Corruption Perceptions Index", target = cpi_data_reg),
      list(id = "fog_freedom_house", label = "Functioning of Government", target = fhfgi_data_reg),
      list(id = "oda_gni", label = "ODA/GNI", target = oda_gni_data_reg),
      list(id = "ccsi", label = "Core Civil Society Index", target = ccsi_data_reg),
      list(id = "bready_dispute_resolution", label = "B-READY Dispute Resolution", target = bready_resolution_data_reg)
    )

    showNotification("Loading data from database...", type = "message", duration = 2, id = "fetch_reg")

    failed <- load_indicators_from_db(specs, countries, years)

    fetched_reg(TRUE)

    removeNotification(id = "fetch_reg")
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
    fetched_reg = fetched_reg,
    fsi_data_reg = fsi_data_reg,
    civil_lib_data_reg = civil_lib_data_reg,
    stability_data_reg = stability_data_reg,
    rol_data_reg = rol_data_reg,
    elect_data_reg = elect_data_reg,
    gdp_growth_data_reg = gdp_growth_data_reg,
    gni_pc_data_reg = gni_pc_data_reg,
    hdi_data_reg = hdi_data_reg,
    gii_data_reg = gii_data_reg,
    climate_change_data_reg = climate_change_data_reg,
    risk_index_data_reg = risk_index_data_reg,
    cpi_data_reg = cpi_data_reg,
    fhfgi_data_reg = fhfgi_data_reg,
    oda_gni_data_reg = oda_gni_data_reg,
    ccsi_data_reg = ccsi_data_reg,
    bready_resolution_data_reg = bready_resolution_data_reg
  )
}