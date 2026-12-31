library(shiny)
# Only the tidyverse packages the app actually uses (instead of the full
# tidyverse, which loads ~10 more packages at every startup):
library(ggplot2)
library(dplyr)
library(stringr)
library(tibble)
library(ggfittext)
library(httr2)
library(ggrepel)
library(officer)
library(flextable)
library(config)
library(ggiraph)
library(bslib)
library(shinycssloaders)
library(DBI)
library(RSQLite)

# --- Data Commons chat tab (experimental; remove these 2 lines + the
# --- source() lines below to revert) ---
library(shinychat)
library(ellmer)
source("fun/mcp_undata.R")
source("fun/mcp_tools_undata.R")
source("fun/chat_charts.R")
source("fun/chat_sources.R")

source("app/db.R")
source("fun/indicator_registry.R")
source("functions.R")
source("text.R")
source("comments.R")
source("ui/panel_ic_monitoring.R")
source("ui/panel_regional.R")
source("ui/panel_about.R")
source("ui/panel_chat.R")

# Server-side logic: each server/*.R file defines a function that is parsed
# once at startup and called once per session from server() below.
source("server/fetching.R")
source("server/fetching_regional.R")
source("server/indicators_overview.R")
source("server/ic_monitoring_plots.R")
source("server/regional_plots.R")
source("server/ic_monitoring_word.R")
source("server/chat_undata.R")

# Build custom CSS inline to inject after bslib theme rules
custom_css <- readLines("www/styles.css", warn = FALSE) |> paste(collapse = "\n")

# Load the shinychat copy-button script (adds a copy button to each bubble)
chat_copy_js <- readLines("www/chat_copy.js", warn = FALSE) |> paste(collapse = "\n")

# Load the chat sources footer script (renders source links under assistant
# messages; see fun/chat_sources.R and TODO_chat_source_links.md)
chat_sources_js <- readLines("www/chat_sources.js", warn = FALSE) |> paste(collapse = "\n")

# Create the theme with all custom rules chained — this puts them AFTER base styles in cascade
app_theme <- bs_theme(bootswatch = NULL, 
                      heading_font = font_collection("Arial"),
                      base_font = font_collection("Arial")) |> 
  bs_add_rules(custom_css)

ui <- page_navbar(
  title = "International Cooperation (IC) Context Monitoring",
  theme = app_theme,
  nav_spacer(),
  panel_ic_monitoring,
  panel_regional,
  panel_chat,
  panel_about,
  tags$script(HTML(chat_copy_js)),
  tags$script(HTML(chat_sources_js))
)

server <- function(input, output, session) {
  # fetching_server() / fetching_regional_server() create this session's
  # reactiveVals and return them as named lists for the plot/report functions.
  ic_data <- fetching_server(input, output, session)
  reg_data <- fetching_regional_server(input, output, session)

  indicators_overview_server(input, output, session)
  ic_monitoring_plots_server(ic_data, input, output)
  regional_plots_server(reg_data, input, output)
  ic_monitoring_word_server(ic_data, input, output)
  chat_undata_server(input, output, session)
}

shinyApp(ui = ui, server = server)
