# Chat tab UI. Minimal: a shinychat chat area filling the nav panel.
#
# The shinychat package only ships a copy button for code blocks, so we add a
# custom "copy to clipboard" button per message bubble. The script (www/chat_copy.js)
# is loaded via tags$script in app.R. Styles live in www/styles.css.
#
# If the chat configuration (llm/mcp sections) is missing or invalid, the panel
# degrades to a static message instead of crashing the app. See
# fun/mcp_undata.R::chat_config_status() and config.yml.example.

chat_panel_status <- chat_config_status()

chat_panel_body <- if (isTRUE(chat_panel_status$ok)) {
  tagList(
    div(
      class = "d-flex align-items-center p-2",
      tags$span(
        style = "color: gray; font-style: italic; font-size: 0.85rem; margin-right: auto;",
        "Disclaimer: From finding Aromat mines in Olten to miscounting the number of 'R's in strawberry, AI can be confidently wrong. Please double-check any data it provides against the source before relying on it."
      ),
      actionButton(
        "undata_chat_reset",
        "Clear conversation",
        icon = icon("trash"),
        class = "btn-sm btn-outline-secondary"
      ),
      # downloadButton(
      #   "undata_chat_download",
      #   "Download conversation",
      #   icon = icon("download"),
      #   class = "btn-sm btn-outline-secondary"
      # )
    ),
    shinychat::chat_ui(
      "undata_chat",
      placeholder = "Ask about UN statistics (e.g. 'What is the life expectancy in Rwanda?')..."
    )
  )
} else {
  tagList(
    div(
      class = "p-4",
      h4("Data Commons chat is unavailable"),
      p("The chat tab could not be started because of configuration problems:"),
      tags$ul(
        lapply(chat_panel_status$problems, function(problem) tags$li(problem))
      ),
      p("Copy ", tags$code("config.yml.example"), " to ", tags$code("config.yml"),
        " and fill in the missing values, then restart the app.")
    )
  )
}

panel_chat <- nav_panel(
  title = "Data Commons Chat (beta)",
  icon = icon("comments"),
  chat_panel_body
)