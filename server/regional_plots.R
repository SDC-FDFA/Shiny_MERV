
# server/regional_plots.R — server functions for the Regional panel's charts.
# Called once per session from app.R's server(); `data` is the named list of
# reactiveVals returned by fetching_regional_server().
regional_plots_server <- function(data, input, output) {
  # Per-session reactiveVals, brought into local scope so the render blocks
  # below can reference them by name.
  fetched_reg <- data$fetched_reg
  fsi_data_reg <- data$fsi_data_reg
  stability_data_reg <- data$stability_data_reg
  elect_data_reg <- data$elect_data_reg
  civil_lib_data_reg <- data$civil_lib_data_reg
  rol_data_reg <- data$rol_data_reg
  gdp_growth_data_reg <- data$gdp_growth_data_reg
  hdi_data_reg <- data$hdi_data_reg
  gii_data_reg <- data$gii_data_reg
  climate_change_data_reg <- data$climate_change_data_reg
  risk_index_data_reg <- data$risk_index_data_reg
  cpi_data_reg <- data$cpi_data_reg
  fhfgi_data_reg <- data$fhfgi_data_reg
  oda_gni_data_reg <- data$oda_gni_data_reg
  ccsi_data_reg <- data$ccsi_data_reg
  bready_resolution_data_reg <- data$bready_resolution_data_reg

# Helper: create an "empty state" chart when data is NULL/missing.
# Before any fetch, show a blank plot; after a fetch, show the
# "No data available" message so users know data was fetched but missing.
empty_girafe_chart_reg <- function(title) {
  p <- ggplot() +
    coord_fixed(ratio = 1/3) +
    theme_void() +
    theme(plot.margin = margin(20, 20, 20, 20))

  if (fetched_reg()) {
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
output$fsi_plot_reg <- renderGirafe({
  df_fsi <- fsi_data_reg()
  
  if (is.null(df_fsi) || nrow(df_fsi) == 0) {
    return(empty_girafe_chart_reg("Fragile States Index"))
  }
  
  df_fsi <- df_fsi |>
    left_join(country_tibble, by = "code")
  
  nyears <- length(unique(df_fsi$year))
  main_country <- input$main_country
  
  # country <- get_country_name()
  
  draw_plot_girafe_reg(df_fsi, nyears, "Fragile States Index", "Fund for Peace")
  
}
# res = 96
)

# A_2_Political Stability Plot
output$stability_plot_reg <- renderGirafe({
  df_stability <- stability_data_reg()
  
  if (is.null(df_stability) || nrow(df_stability) == 0) {
    return(empty_girafe_chart_reg("Political Stability Index"))
  }
  
  df_stability <- df_stability |>
    left_join(country_tibble, by = "code")
  
  nyears <- length(unique(df_stability$year))
  main_country <- input$main_country
  
  # country <- get_country_name()
  
  draw_plot_girafe_reg(df_stability, nyears, "Political Stability Index", wb_wgi)
  
}
# res = 96
)

# A_2_Elect. Democracy Plot
output$elect_plot_reg <- renderGirafe({
  df_elect <- elect_data_reg()
  
  if (is.null(df_elect) || nrow(df_elect) == 0) {
    return(empty_girafe_chart_reg("Electoral Democracy Index"))
  }
  
  df_elect <- df_elect |>
    left_join(country_tibble, by = "code")
  
  nyears <- length(unique(df_elect$year))
  main_country <- input$main_country
  
  # country <- get_country_name()
  
  draw_plot_girafe_reg(df_elect, nyears, "Electoral Democracy Index", v_dem)
  
}
# res = 96
)



# A_3_Civil Liberties Plot
output$civil_lib_plot_reg <- renderGirafe({
  df <- civil_lib_data_reg()
  
  if (is.null(df) || nrow(df) == 0) {
    return(empty_girafe_chart_reg("Political civil liberties index"))
  }
  
  df <- df |>
    left_join(country_tibble, by = "code")
  
  nyears <- length(unique(df$year))
  main_country <- input$main_country
  
  # country <- get_country_name()
  
  draw_plot_girafe_reg(df, nyears, "Political civil liberties index", v_dem)
  
})


# A_4_Rule of law  Plot
output$rol_plot_reg <- renderGirafe({
  df_rol <- rol_data_reg()
  
  if (is.null(df_rol) || nrow(df_rol) == 0) {
    return(empty_girafe_chart_reg("Rule of Law Index"))
  }
  
  df_rol <- df_rol |>
    left_join(country_tibble, by = "code")
  
  nyears <- length(unique(df_rol$year))
  main_country <- input$main_country
  
  # country <- get_country_name()
  
  draw_plot_girafe_reg(df_rol, nyears, "Rule of Law Index", v_dem)
  
})

# B_1_GDP growth Plot
output$gdp_growth_plot_reg <- renderGirafe({
  df_gdp_growth <- gdp_growth_data_reg()
  
  if (is.null(df_gdp_growth) || nrow(df_gdp_growth) == 0) {
    return(empty_girafe_chart_reg("GDP Growth (% change)"))
  }
  
  df_gdp_growth <- df_gdp_growth |>
    left_join(country_tibble, by = "code")
  
  nyears <- length(unique(df_gdp_growth$year))
  main_country <- input$main_country
  
  # country <- get_country_name()
  
  draw_plot_girafe_reg(df_gdp_growth, nyears, "GDP Growth (% change)", "World Development Indicators (WDI)")
  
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
output$hdi_plot_reg <- renderGirafe({
  df_hdi <- hdi_data_reg()
  
  if (is.null(df_hdi) || nrow(df_hdi) == 0) {
    return(empty_girafe_chart_reg("Human Development Index (HDI)"))
  }
  
  df_hdi <- df_hdi |>
    left_join(country_tibble, by = "code")
  
  nyears <- length(unique(df_hdi$year))
  main_country <- input$main_country
  
  # country <- get_country_name()
  
  draw_plot_girafe_reg(df_hdi, nyears, "Human Development Index (HDI)", undp)
  
})

# B_2_GII Plot
output$gii_plot_reg <- renderGirafe({
  df_gii <- gii_data_reg()
  
  if (is.null(df_gii) || nrow(df_gii) == 0) {
    return(empty_girafe_chart_reg("Gender Inequality Index"))
  }
  
  df_gii <- df_gii |>
    left_join(country_tibble, by = "code")
  
  nyears <- length(unique(df_gii$year))
  main_country <- input$main_country
  
  # country <- get_country_name()
  
  draw_plot_girafe_reg(df_gii, nyears, "Gender Inequality Index", undp)
  
})

# B_3_Climate Change Plot
output$climate_change_plot_reg <- renderGirafe({
  df_climate_change <- climate_change_data_reg()
  
  if (is.null(df_climate_change) || nrow(df_climate_change) == 0) {
    return(empty_girafe_chart_reg("Climate Change Risk Index"))
  }
  
  df_climate_change <- df_climate_change |>
    left_join(country_tibble, by = "code")
  
  nyears <- length(unique(df_climate_change$year))
  main_country <- input$main_country
  
  # country <- get_country_name()
  
  draw_plot_girafe_reg(df_climate_change, nyears, "Climate Change Risk Index", "INFORM")
  
})

# C_1_Risk Index Plot
output$risk_index_plot_reg <- renderGirafe({
  df_risk_index <- risk_index_data_reg()
  
  if (is.null(df_risk_index) || nrow(df_risk_index) == 0) {
    return(empty_girafe_chart_reg("Risk Index"))
  }
  
  df_risk_index <- df_risk_index |>
    left_join(country_tibble, by = "code")
  
  nyears <- length(unique(df_risk_index$year))
  main_country <- input$main_country
  
  # country <- get_country_name()
  
  draw_plot_girafe_reg(df_risk_index, nyears, "Risk Index", "INFORM")
  
})

# C_2_Corruption perceptions Plot
output$cpi_plot_reg <- renderGirafe({
  df_cpi <- cpi_data_reg()
  
  if (is.null(df_cpi) || nrow(df_cpi) == 0) {
    return(empty_girafe_chart_reg("Corruption Perceptions Index"))
  }
  
  df_cpi <- df_cpi |>
    left_join(country_tibble, by = "code")
  
  nyears <- length(unique(df_cpi$year))
  main_country <- input$main_country
  
  # country <- get_country_name()
  
  draw_plot_girafe_reg(df_cpi, nyears, "Corruption Perceptions Index", "Transparency International")
  
})

# C_2_Quality of Government index Plot
output$fhfgi_plot_reg <- renderGirafe({
  req(fhfgi_data_reg())

  df_fhfgi <- fhfgi_data_reg() |>
    left_join(country_tibble, by = "code")

  nyears <- length(unique(df_fhfgi$year))
  main_country <- input$main_country

  # country <- get_country_name()

  draw_plot_girafe_reg(df_fhfgi, nyears, "Functioning of Government", "Freedom House")

})

# # C_2_Functioning government index Plot
# output$fgi_plot_reg <- renderGirafe({
#   req(fgi_data_reg())
#   
#   df_fgi <- fgi_data_reg() |>
#     left_join(country_tibble, by = "code")
#   
#   nyears <- length(unique(df_fgi$year))
#   main_country <- input$main_country
#   
#   # country <- get_country_name()
#   
#   draw_plot_girafe_reg(df_fgi, nyears, "Functioning Government Index", "Economist Intelligence Unit processed by Our World in Data")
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
#   draw_plot(df_gov_effectiveness, nyears, "Government Effectiveness: Estimate", "World Bank")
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
#   draw_plot(df_ctrl_corruption, nyears, "Control of corruption: Estimate", "World Bank")
#   
# })

# C_3_ODA percent of GNI Plot
output$oda_gni_plot_reg <- renderGirafe({
  req(oda_gni_data_reg())
  
  df_oda_gni <- oda_gni_data_reg() |>
    left_join(country_tibble, by = "code")
  
  nyears <- length(unique(df_oda_gni$year))
  main_country <- input$main_country
  
  # country <- get_country_name()
  
  draw_plot_girafe_reg(df_oda_gni, nyears, "Net ODA received (% of GNI)", "OECD")
  
})

# C_4_Core Civil Society Index
output$ccsi_plot_reg <- renderGirafe({
  req(ccsi_data_reg())
  
  df_ccsi <- ccsi_data_reg() |>
    left_join(country_tibble, by = "code")
  
  nyears <- length(unique(df_ccsi$year))
  main_country <- input$main_country
  
  # country <- get_country_name()
  
  draw_plot_girafe_reg(df_ccsi, nyears, "Civil Society Participation Index", v_dem)
  
})

# C_4_B-Ready Dispute Resolution
output$bready_resolution_plot_reg <- renderGirafe({
  req(bready_resolution_data_reg())
  
  df_bready_resolution <- bready_resolution_data_reg() |>
    left_join(country_tibble, by = "code")
  
  nyears <- length(unique(df_bready_resolution$year))
  main_country <- input$main_country
  
  # country <- get_country_name()
  
  draw_plot_girafe_reg(df_bready_resolution, nyears, "B-READY: Dispute Resolution", "B-READY")
 
})
}