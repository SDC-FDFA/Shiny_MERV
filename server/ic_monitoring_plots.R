# server/ic_monitoring_plots.R — server functions for the IC-template panel's
# charts. Called once per session from app.R's server(); `data` is the named
# list of reactiveVals returned by fetching_server().
ic_monitoring_plots_server <- function(data, input, output) {
  # Per-session reactiveVals, brought into local scope so the render blocks
  # below can reference them by name.
  fetched_ic <- data$fetched_ic
  fsi_data <- data$fsi_data
  stability_data <- data$stability_data
  elect_data <- data$elect_data
  civil_lib_data <- data$civil_lib_data
  rol_data <- data$rol_data
  gdp_growth_data <- data$gdp_growth_data
  hdi_data <- data$hdi_data
  gii_data <- data$gii_data
  climate_change_data <- data$climate_change_data
  risk_index_data <- data$risk_index_data
  cpi_data <- data$cpi_data
  fhfgi_data <- data$fhfgi_data
  oda_gni_data <- data$oda_gni_data
  ccsi_data <- data$ccsi_data
  bready_resolution_data <- data$bready_resolution_data

get_country_name <- reactive({
  names(country_list)[country_list == input$main_country]
})

# Helper: create an "empty state" chart when data is NULL/missing.
# Before any fetch, show a blank plot; after a fetch, show the
# "No data available" message so users know data was fetched but missing.
empty_girafe_chart <- function(title) {
  p <- ggplot() +
    coord_fixed(ratio = 1/3) +
    theme_void() +
    theme(plot.margin = margin(20, 20, 20, 20))

  if (fetched_ic()) {
    p <- p +
      annotate("text", x = 0.5, y = 0.5,
               label = paste0("No data available for ", title),
               size = 6, family = "arial")
  }
  
  girafe(
    ggobj = p,
    width_svg = 9,
    height_svg = 3,
    options = list(opts_sizing(rescale = TRUE))
  )
}

# A_1_Fragile States Index Plot
output$fsi_plot <- renderGirafe({
  df_fsi <- fsi_data()
  
  if (is.null(df_fsi) || nrow(df_fsi) == 0) {
    return(empty_girafe_chart("Fragile States Index"))
  }
  
  df_fsi <- df_fsi |>
    left_join(country_tibble, by = "code")
  
  nyears <- length(unique(df_fsi$year))
  main_country <- input$main_country
  
  # country <- get_country_name()
  
  draw_plot_girafe(df_fsi, main_country, nyears, "Fragile States Index", "Fund for Peace")
  
}
# res = 96
)

# A_2_Political Stability Plot
output$stability_plot <- renderGirafe({
  df_stability <- stability_data()
  
  if (is.null(df_stability) || nrow(df_stability) == 0) {
    return(empty_girafe_chart("Political Stability Index"))
  }
  
  df_stability <- df_stability |>
    left_join(country_tibble, by = "code")
  
  nyears <- length(unique(df_stability$year))
  main_country <- input$main_country
  
  # country <- get_country_name()
  
  draw_plot_girafe(df_stability, main_country, nyears, "Political Stability Index", wb_wgi)
  
}
# res = 96
)

# A_2_Elect. Democracy Plot
output$elect_plot <- renderGirafe({
  df_elect <- elect_data()
  
  if (is.null(df_elect) || nrow(df_elect) == 0) {
    return(empty_girafe_chart("Electoral Democracy Index"))
  }
  
  df_elect <- df_elect |>
    left_join(country_tibble, by = "code")
  
  nyears <- length(unique(df_elect$year))
  main_country <- input$main_country
  
  # country <- get_country_name()
  
  draw_plot_girafe(df_elect, main_country, nyears, "Electoral Democracy Index", v_dem)
  
}
# res = 96
)


# A_3_Civic Summary text
# output$civic_summary <- renderUI({
#   req(civic_classification())
# 
#   civic <- civic_classification()
# 
#   if (nrow(civic) > 0) {
#     HTML(sprintf(
#       "The Civic Space classification for <strong>%s</strong> is, as of <strong>%s</strong>, estimated at <strong>%s</strong>, which is classified as <strong>%s</strong>.",
#       get_country_name(),
#       civic$year[1],
#       round(civic$value[1], 3),
#       civic$classification[1]
#     ))
#   }
# })

# A_3_Civil Liberties Plot
output$civil_lib_plot <- renderGirafe({
  df <- civil_lib_data()
  
  if (is.null(df) || nrow(df) == 0) {
    return(empty_girafe_chart("Political civil liberties index"))
  }
  
  df <- df |>
    left_join(country_tibble, by = "code")
  
  nyears <- length(unique(df$year))
  main_country <- input$main_country
  
  # country <- get_country_name()
  
  draw_plot_girafe(df, main_country, nyears, "Political civil liberties index", v_dem)
  
})


# A_4_Rule of law  Plot
output$rol_plot <- renderGirafe({
  df_rol <- rol_data()
  
  if (is.null(df_rol) || nrow(df_rol) == 0) {
    return(empty_girafe_chart("Rule of Law Index"))
  }
  
  df_rol <- df_rol |>
    left_join(country_tibble, by = "code")
  
  nyears <- length(unique(df_rol$year))
  main_country <- input$main_country
  
  # country <- get_country_name()
  
  draw_plot_girafe(df_rol, main_country, nyears, "Rule of Law Index", v_dem)
  
})

# B_1_GDP growth Plot
output$gdp_growth_plot <- renderGirafe({
  df_gdp_growth <- gdp_growth_data()
  
  if (is.null(df_gdp_growth) || nrow(df_gdp_growth) == 0) {
    return(empty_girafe_chart("GDP Growth (% change)"))
  }
  
  df_gdp_growth <- df_gdp_growth |>
    left_join(country_tibble, by = "code")
  
  nyears <- length(unique(df_gdp_growth$year))
  main_country <- input$main_country
  
  # country <- get_country_name()
  
  draw_plot_girafe(df_gdp_growth, main_country, nyears, "GDP Growth (% change)", "World Development Indicators (WDI)")
  
})


# B_2_HDI Summary text
# output$hdi_summary <- renderUI({
#   req(hdi_classification())
# 
#   hdi <- hdi_classification()
# 
#   if (nrow(hdi) > 0) {
#     HTML(sprintf(
#       "The HDI for <strong>%s</strong> is, as of <strong>%s</strong>, estimated at <strong>%s</strong>, which is classified as <strong>%s</strong>.",
#       hdi$country[1],
#       hdi$year[1],
#       round(hdi$value[1], 3),
#       hdi$classification[1]
#     ))
#   }
# })

# B_2_HDI Plot
output$hdi_plot <- renderGirafe({
  df_hdi <- hdi_data()
  
  if (is.null(df_hdi) || nrow(df_hdi) == 0) {
    return(empty_girafe_chart("Human Development Index (HDI)"))
  }
  
  df_hdi <- df_hdi |>
    left_join(country_tibble, by = "code")
  
  nyears <- length(unique(df_hdi$year))
  main_country <- input$main_country
  
  # country <- get_country_name()
  
  draw_plot_girafe(df_hdi, main_country, nyears, "Human Development Index (HDI)", undp)
  
})

# B_2_GII Plot
output$gii_plot <- renderGirafe({
  df_gii <- gii_data()
  
  if (is.null(df_gii) || nrow(df_gii) == 0) {
    return(empty_girafe_chart("Gender Inequality Index"))
  }
  
  df_gii <- df_gii |>
    left_join(country_tibble, by = "code")
  
  nyears <- length(unique(df_gii$year))
  main_country <- input$main_country
  
  # country <- get_country_name()
  
  draw_plot_girafe(df_gii, main_country, nyears, "Gender Inequality Index", undp)
  
})

# B_3_Climate Change Plot
output$climate_change_plot <- renderGirafe({
  df_climate_change <- climate_change_data()
  
  if (is.null(df_climate_change) || nrow(df_climate_change) == 0) {
    return(empty_girafe_chart("Climate Change Risk Index"))
  }
  
  df_climate_change <- df_climate_change |>
    left_join(country_tibble, by = "code")
  
  nyears <- length(unique(df_climate_change$year))
  main_country <- input$main_country
  
  # country <- get_country_name()
  
  draw_plot_girafe(df_climate_change, main_country, nyears, "Climate Change Risk Index", "INFORM")
  
})

# C_1_Risk Index Plot
output$risk_index_plot <- renderGirafe({
  df_risk_index <- risk_index_data()
  
  if (is.null(df_risk_index) || nrow(df_risk_index) == 0) {
    return(empty_girafe_chart("Risk Index"))
  }
  
  df_risk_index <- df_risk_index |>
    left_join(country_tibble, by = "code")
  
  nyears <- length(unique(df_risk_index$year))
  main_country <- input$main_country
  
  # country <- get_country_name()
  
  draw_plot_girafe(df_risk_index, main_country, nyears, "Risk Index", "INFORM")
  
})

# C_2_Corruption perceptions Plot
output$cpi_plot <- renderGirafe({
  df_cpi <- cpi_data()
  
  if (is.null(df_cpi) || nrow(df_cpi) == 0) {
    return(empty_girafe_chart("Corruption Perceptions Index"))
  }
  
  df_cpi <- df_cpi |>
    left_join(country_tibble, by = "code")
  
  nyears <- length(unique(df_cpi$year))
  main_country <- input$main_country
  
  # country <- get_country_name()
  
  draw_plot_girafe(df_cpi, main_country, nyears, "Corruption Perceptions Index", "Transparency International")
  
})

# C_2_Quality of Government Plot
output$fhfgi_plot <- renderGirafe({
  df_fhfgi <- fhfgi_data()

  if (is.null(df_fhfgi) || nrow(df_fhfgi) == 0) {
    return(empty_girafe_chart("Functioning of Government"))
  }

  df_fhfgi <- df_fhfgi |>
    left_join(country_tibble, by = "code")

  nyears <- length(unique(df_fhfgi$year))
  main_country <- input$main_country

  # country <- get_country_name()

  draw_plot_girafe(df_fhfgi, main_country, nyears, "Functioning of Government", "Freedom House")

})

# C_2_Functioning government index Plot
# output$fgi_plot <- renderGirafe({
#   req(fgi_data())
#   
#   df_fgi <- fgi_data() |>
#     left_join(country_tibble, by = "code")
#   
#   nyears <- length(unique(df_fgi$year))
#   main_country <- input$main_country
#   
#   # country <- get_country_name()
#   
#   draw_plot_girafe(df_fgi, main_country, nyears, "Functioning Government Index", "Economist Intelligence Unit processed by Our World in Data")
#   
# })
# # C_2_Government effectiveness Plot
# output$gov_effectiveness_plot <- renderPlot({
#   req(gov_effectiveness_data())
#   
#   df_gov_effectiveness <- gov_effectiveness_data() |>
#     left_join(country_tibble, by = "code")
#   
#   nyears <- length(unique(df_gov_effectiveness$year))
#   main_country <- input$main_country
#   
#   # country <- get_country_name()
#   
#   draw_plot(df_gov_effectiveness, main_country, nyears, "Government Effectiveness: Estimate", "World Bank")
#   
# })
# 



# # C_2_Control of corruption Plot
# output$ctrl_corruption_plot <- renderPlot({
#   req(ctrl_corruption_data())
#   
#   df_ctrl_corruption <- ctrl_corruption_data() |>
#     left_join(country_tibble, by = "code")
#   
#   nyears <- length(unique(df_ctrl_corruption$year))
#   main_country <- input$main_country
#   
#   # country <- get_country_name()
#   
#   draw_plot(df_ctrl_corruption, main_country, nyears, "Control of corruption: Estimate", "World Bank")
#   
# })

# C_3_ODA percent of GNI Plot
output$oda_gni_plot <- renderGirafe({
  df_oda_gni <- oda_gni_data()
  
  if (is.null(df_oda_gni) || nrow(df_oda_gni) == 0) {
    return(empty_girafe_chart("Net ODA received (% of GNI)"))
  }
  
  df_oda_gni <- df_oda_gni |>
    left_join(country_tibble, by = "code")
  
  nyears <- length(unique(df_oda_gni$year))
  main_country <- input$main_country
  
  # country <- get_country_name()
  
  draw_plot_girafe(df_oda_gni, main_country, nyears, "Net ODA received (% of GNI)", "OECD")
  
})

# C_4_Core Civil Society Index
output$ccsi_plot <- renderGirafe({
  df_ccsi <- ccsi_data()
  
  if (is.null(df_ccsi) || nrow(df_ccsi) == 0) {
    return(empty_girafe_chart("Civil Society Participation Index"))
  }
  
  df_ccsi <- df_ccsi |>
    left_join(country_tibble, by = "code")
  
  nyears <- length(unique(df_ccsi$year))
  main_country <- input$main_country
  
  # country <- get_country_name()
  
  draw_plot_girafe(df_ccsi, main_country, nyears, "Civil Society Participation Index", v_dem)
  
})

# C_4_B-Ready Dispute Resolution
output$bready_resolution_plot <- renderGirafe({
  df_bready_resolution <- bready_resolution_data()
  
  if (is.null(df_bready_resolution) || nrow(df_bready_resolution) == 0) {
    return(empty_girafe_chart("B-READY: Dispute Resolution"))
  }
  
  df_bready_resolution <- df_bready_resolution |>
    left_join(country_tibble, by = "code")
  
  nyears <- length(unique(df_bready_resolution$year))
  main_country <- input$main_country
  
  # country <- get_country_name()
  
  draw_plot_girafe(df_bready_resolution, main_country, nyears, "B-READY: Dispute Resolution", "B-READY")
 
})
}