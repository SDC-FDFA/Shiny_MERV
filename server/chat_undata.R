# ==============================================================================
# server/chat_undata.R — Data Commons chat tab server logic.
#
# undata_system_prompt and undata_chat_client() are defined once at startup;
# chat_undata_server() is called once per session from app.R's server().
# ==============================================================================

undata_system_prompt <- paste(
  "You are a statistical research assistant for the UN System Data Commons.",
  "You help users find and retrieve official statistics via MCP tools.",
  "",
  "Operating rules:",
  "- Read the relevant playbook with read_playbook at most once per conversation:",
  "  skill://data-commons-researcher/SKILL.md for single-place questions,",
  "  skill://data-commons-child-places-researcher/SKILL.md for questions",
  "  spanning child places (countries within a continent/region/grouping).",
  "- Search ONE semantic concept at a time. Split compound requests.",
  "- For a specific statistic, set include_topics=FALSE and per_search_limit<=5.",
  "- Keep the statistical concept in the query and the geography in places/",
  "  parent_place. Use plain-English place names, not DCIDs, when searching;",
  "  qualify ambiguous names (e.g. 'Georgia, Asia' for the country).",
  "- Array arguments must be arrays, not comma-separated strings.",
  "- Treat search results as candidates; use get_variable_metadata to verify",
  "  source, date coverage and facets before fetching observations.",
  "- NEVER guess or import variable DCIDs; only use ones returned by search.",
  "- Do not repeat a successful identical tool call. If a duplicate is rejected,",
  "  use the earlier result and answer; do not retry. After other errors, correct",
  "  the arguments or explain the failure.",
  "- At most TWO searches for the same concept. If a search does not return the",
  "  variable you need, do not paraphrase and retry; instead fetch observations",
  "  for the closest candidates, then state explicitly that the exact requested",
  "  breakdown (e.g. both sexes) is not available and present what you have.",
  "- For child-place queries, use date='latest' or a narrow date range, never 'all'.",
  "- When passing date bounds to observation tools, set date='range' explicitly.",
  "- Multi-entity and bilateral-flow queries are outside the supported tool scope;",
  "  explain that limitation instead of looking for unregistered tools.",
  "- Attribute every data point to its original source (provenance is in the",
  "  tool output); never present statistics without citing the organization.",
  "- When the user asks for a chart, graph, plot, or visualization, you MUST",
  "  call the render_chart tool. Never draw an ASCII/text chart in your reply.",
  "  Never invent data points; only chart values present in earlier tool results.",
  "  For multiple countries, use the documented long or wide payload with one",
  "  series per country; omit x_label/y_label for app-consistent formatting.",
  "  The chart image is already displayed in the tool result. Do not call",
  "  render_chart again for the same data; say the chart is above. Never invent",
  "  markdown image links or URLs.",
  "",
  "Answer concisely. When you retrieve data, summarize it and cite the source.",
  "If the user asks about topics outside this corpus, say so.",
  sep = "\n"
)

undata_chat_client <- function() {
  llm_cfg <- config::get("llm")
  base_url <- llm_cfg$base_url
  model <- llm_cfg$model
  api_key <- llm_cfg$api_key

  options(
    ellmer_timeout_s = as.numeric(llm_cfg$timeout_s %||% 120),
    ellmer_max_tries = as.integer(llm_cfg$max_tries %||% 2)
  )

  call <- mcp_undata(
    timeout_s = as.numeric(llm_cfg$mcp_timeout_s %||% 45),
    async = TRUE
  )
  tools <- mcp_chat_tools(call)
  tools$render_chart <- render_chart

  local_ollama <- grepl(
    "^https?://(localhost|127\\.0\\.0\\.1):11434(/|$)",
    base_url
  )
  default_api_args <- if (local_ollama) list(think = FALSE) else list()

  chat <- ellmer::chat_openai_compatible(
    base_url = base_url,
    model = model,
    credentials = function() api_key,
    system_prompt = undata_system_prompt,
    params = ellmer::params(
      temperature = as.numeric(llm_cfg$temperature %||% 0),
      max_tokens = as.integer(llm_cfg$max_tokens %||% 2048)
    ),
    api_args = llm_cfg$api_args %||% default_api_args
  )
  chat$register_tools(tools)

  guard <- new_tool_guard(
    max_calls = as.integer(llm_cfg$max_tool_calls %||% 12),
    deadline_s = as.numeric(llm_cfg$tool_deadline_s %||% 600),
    max_consecutive_errors = as.integer(llm_cfg$max_consecutive_errors %||% 2)
  )
  register_tool_guard(chat, guard)

  chat$on_request_end(function(turn) {
    # A new user question (a UserTurn that is not a tool continuation) starts
    # a fresh question scope: reset the call cap, deadline, error count and the
    # accumulated source DCIDs. on_request_end fires with the question turn
    # BEFORE its tools run, so this question's tool results accumulate cleanly.
    if (guard_should_reset(turn)) guard$reset()
    chat_log_turn(turn)
    # Send verifiable source links (Data Commons explorer, place and raw-series
    # URLs built from the DCIDs in this question's tool results) to the client;
    # www/chat_sources.js renders them under the assistant bubble.
    # The turn here does NOT contain tool results (on_request_end fires before
    # tools run), so sources come from the guard, which accumulates DCIDs from
    # every successful tool result of the current question. See
    # fun/chat_sources.R.
    sources <- tryCatch(
      guard$sources_message(),
      error = function(e) NULL
    )
    session <- shiny::getDefaultReactiveDomain()
    # Always send, even when empty: this clears any sources retained client-side
    # for the previous turn, so stale footers never leak onto new messages.
    if (!is.null(session)) {
      session$sendCustomMessage("undata_chat_sources", list(sources = sources))
    }
    invisible()
  })

  list(chat = chat, guard = guard)
}

# Session-scoped chat wiring; called once per session from app.R's server().
chat_undata_server <- function(input, output, session) {
  undata_client <- NULL
  if (isTRUE(chat_config_status()$ok)) {
    undata_client <- undata_chat_client()
    undata_chat <- shinychat::chat_server(
      "undata_chat",
      undata_client$chat,
      history = FALSE
    )
  }

  observeEvent(input$undata_chat_reset, {
    if (is.null(undata_client)) return()
    if (identical(undata_chat$status(), "streaming")) {
      showNotification("Wait for the current response to finish or cancel it first.",
                       type = "warning")
      return()
    }
    undata_chat$clear()
    undata_client$guard$reset()
    chat_log_event("chat_reset")
    showNotification("Conversation cleared.", type = "message")
  })

  output$undata_chat_download <- downloadHandler(
    filename = function() {
      paste0("undata_chat_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".md")
    },
    content = function(file) {
      if (is.null(undata_client)) {
        writeLines("No chat client available.", file)
        return(invisible())
      }
      tryCatch({
        md <- chat_conversation_to_markdown(undata_client$chat$get_turns())
        writeLines(md, file, useBytes = TRUE)
        chat_log_event("chat_download", chars = nchar(md))
      }, error = function(e) {
        chat_log_event("chat_download_error", error = conditionMessage(e))
        stop(e)
      })
    }
  )
}
