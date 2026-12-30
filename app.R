library(shiny)
library(tidyverse)
library(httr2)
library(ggrepel)
library(officer)
library(flextable)
library(config)
library(ggiraph)
library(bslib)
library(shinycssloaders)
library(RColorBrewer)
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
  source("server/fetching.R",      local = TRUE)
  source("server/fetching_regional.R",      local = TRUE)
  source("server/indicators_overview.R",      local = TRUE)
  source("server/ic_monitoring_plots.R",      local = TRUE)
  source("server/regional_plots.R",      local = TRUE)
  source("server/ic_monitoring_word.R",      local = TRUE)
  source("server/chat_undata.R", local = TRUE)
}

shinyApp(ui = ui, server = server)
