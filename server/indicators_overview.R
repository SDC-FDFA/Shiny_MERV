# ==============================================================================
# indicators_overview.R — server side of the Indicators tab: renders the
# registry-driven overview every minute (same pattern as the removed
# per-indicator status blocks).
# ==============================================================================

indicators_overview_server <- function(input, output, session) {
  output$indicators_overview <- renderUI({
    invalidateLater(60 * 1000)
    indicators_overview_ui()
  })
}