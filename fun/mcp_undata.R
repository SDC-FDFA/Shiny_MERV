`%||%` <- function(x, y) if (is.null(x)) y else x

chat_log_event <- function(event, ...) {
  fields <- list(...)
  values <- vapply(fields, function(x) {
    if (inherits(x, "condition")) x <- conditionMessage(x)
    x <- gsub("[\r\n]+", " ", paste(as.character(x), collapse = " "))
    substr(x, 1, 500)
  }, character(1))
  details <- if (length(values)) {
    paste0(names(values), "=", values, collapse = " ")
  } else {
    ""
  }
  line <- paste(format(Sys.time(), "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC"),
                event, details)
  message(line)
  chat_log_file_append(line)
}

chat_log_file_append <- function(line) {
  dir <- chat_log_dir()
  if (is.null(dir)) return(invisible())
  tryCatch({
    dir.create(dir, showWarnings = FALSE, recursive = TRUE)
    path <- file.path(dir, paste0("chat_", format(Sys.Date()), ".log"))
    cat(line, "\n", file = path, append = TRUE)
  }, error = function(e) {
    chat_log_file_error <<- e
  })
}

chat_log_file_error <- NULL

chat_log_turn <- function(turn) {
  if (is.null(turn)) return(invisible())
  role <- chat_turn_role(turn)
  text <- turn@text
  text <- if (is.null(text)) "" else paste(as.character(text), collapse = "\n")
  thinking_chars <- 0L
  tool_calls <- character()
  for (content in turn@contents) {
    cls <- class(content)[1]
    if (cls == "ellmer::ContentThinking") {
      thinking <- as.character(content@thinking %||% "")
      thinking_chars <- thinking_chars + nchar(thinking)
    } else if (cls == "ellmer::ContentToolRequest") {
      tool_calls <- c(tool_calls, content@name %||% "unknown")
    }
  }
  chat_log_event("turn", role = role,
                 text_chars = nchar(text),
                 thinking_chars = thinking_chars,
                 tool_calls = paste(tool_calls, collapse = ","))
}

chat_log_dir <- function() {
  cfg <- tryCatch(config::get("chat_log_dir"), error = function(e) NULL)
  if (is.null(cfg) || isFALSE(cfg)) return(NULL)
  if (!is.character(cfg) || length(cfg) != 1 || !nzchar(cfg)) return(NULL)
  if (grepl("^~/", cfg)) cfg <- file.path(Sys.getenv("HOME"), substring(cfg, 2))
  if (!grepl("^(/|~|[A-Za-z]:)", cfg)) {
    cfg <- file.path(getwd(), cfg)
  }
  cfg
}

mcp_empty_object <- function() {
  structure(list(), names = character())
}

mcp_compact <- function(x) {
  Filter(Negate(is.null), x)
}

# Validate the chat-tab configuration. Returns list(ok, problems).
# `llm` and `mcp` may be supplied directly (for testing); otherwise they are
# read from the active config file.
chat_config_status <- function(llm, mcp) {
  if (missing(llm)) {
    llm <- tryCatch(config::get("llm"), error = function(e) NULL)
  }
  if (missing(mcp)) {
    mcp <- tryCatch(config::get("mcp"), error = function(e) NULL)
  }

  problems <- character()

  is_nonempty_string <- function(x) {
    length(x) == 1 && is.character(x) && !is.na(x) && nzchar(trimws(x))
  }
  is_finite_number <- function(x, min, inclusive) {
    num <- suppressWarnings(as.numeric(x))
    length(num) == 1 && is.finite(num) &&
      (if (inclusive) num >= min else num > min)
  }

  if (is.null(llm) || !is.list(llm) || !length(llm)) {
    problems <- c(problems, "`llm` section is missing or empty in config.yml")
  } else {
    for (key in c("base_url", "model", "api_key")) {
      if (!is_nonempty_string(llm[[key]])) {
        problems <- c(problems, paste0("`llm.", key, "` must be one non-empty string"))
      }
    }
    numeric_keys <- c("timeout_s", "max_tries", "mcp_timeout_s", "temperature",
                      "max_tokens", "max_tool_calls", "tool_deadline_s",
                      "max_consecutive_errors")
    for (key in numeric_keys) {
      value <- llm[[key]]
      if (is.null(value)) next
      min <- if (identical(key, "temperature")) 0 else 1
      inclusive <- identical(key, "temperature")
      if (!is_finite_number(value, min, inclusive)) {
        problems <- c(problems, paste0("`llm.", key, "` must be a valid number"))
      }
    }
  }

  if (is.null(mcp) || !is.list(mcp) || !length(mcp)) {
    problems <- c(problems, "`mcp` section is missing or empty in config.yml")
  } else if (!is_nonempty_string(mcp[["url"]]) ||
             !grepl("^https?://", mcp[["url"]])) {
    problems <- c(problems, "`mcp.url` must be an http(s) URL")
  }

  list(ok = !length(problems), problems = problems)
}

mcp_map_result <- function(x, fn) {
  if (promises::is.promise(x)) {
    promises::then(x, fn)
  } else {
    fn(x)
  }
}

mcp_parse_response <- function(res, expected_id) {
  raw <- httr2::resp_body_string(res)
  ct <- httr2::resp_content_type(res) %||% ""

  if (grepl("text/event-stream", ct, fixed = TRUE)) {
    events <- strsplit(raw, "\\r?\\n\\r?\\n", perl = TRUE)[[1]]
    payloads <- vapply(events, function(event) {
      lines <- strsplit(event, "\\r?\\n", perl = TRUE)[[1]]
      data <- lines[grepl("^data:", lines)]
      if (!length(data)) return(NA_character_)
      paste(sub("^data: ?", "", data), collapse = "\n")
    }, character(1))
    payloads <- payloads[!is.na(payloads) & nzchar(payloads)]
    parsed_events <- lapply(payloads, function(payload) {
      tryCatch(jsonlite::fromJSON(payload, simplifyVector = FALSE),
               error = function(e) NULL)
    })
    parsed_events <- Filter(Negate(is.null), parsed_events)
    if (!length(parsed_events)) stop("MCP returned no valid JSON event.", call. = FALSE)

    # Prefer an exact JSON-RPC id match; fall back to the last event carrying a
    # result/error (never a bare notification), so an unrelated event can't be
    # silently mistaken for this request's response.
    ids <- vapply(parsed_events, function(x) as.character(x$id %||% ""), character(1))
    id_matches <- which(ids == as.character(expected_id))
    if (length(id_matches)) {
      parsed <- parsed_events[[id_matches[1]]]
    } else {
      has_response <- vapply(parsed_events, function(x) {
        !is.null(x$result) || !is.null(x$error)
      }, logical(1))
      if (!any(has_response)) {
        stop("MCP SSE stream contained no response for id ", expected_id, ".",
             call. = FALSE)
      }
      response_indices <- which(has_response)
      parsed <- parsed_events[[response_indices[length(response_indices)]]]
    }
  } else {
    parsed <- jsonlite::fromJSON(raw, simplifyVector = FALSE)
  }

  if (!is.null(parsed$error)) {
    stop("MCP error: ", parsed$error$message %||% "unknown", call. = FALSE)
  }
  if (is.null(parsed$result)) {
    stop("MCP response did not contain a result.", call. = FALSE)
  }
  parsed$result
}

mcp_undata <- function(url = NULL, timeout_s = 45, async = TRUE) {
  if (is.null(url)) url <- config::get("mcp")$url
  timeout_s <- as.numeric(timeout_s)
  if (length(timeout_s) != 1 || is.na(timeout_s) || timeout_s <= 0) {
    stop("`timeout_s` must be a positive number.", call. = FALSE)
  }

  function(method, params = list()) {
    id <- sample.int(1e6, 1)
    if (!length(params)) params <- mcp_empty_object()
    body <- list(
      jsonrpc = "2.0",
      id = id,
      method = method,
      params = params
    )
    req <- httr2::request(url) |>
      httr2::req_headers(
        "Content-Type" = "application/json",
        "Accept" = "application/json, text/event-stream"
      ) |>
      httr2::req_body_json(body, auto_unbox = TRUE, null = "null") |>
      httr2::req_method("POST") |>
      httr2::req_timeout(timeout_s)
    started <- Sys.time()

    handle_error <- function(e) {
      chat_log_event("mcp_error", method = method,
                     duration_s = round(as.numeric(difftime(Sys.time(), started, units = "secs")), 2),
                     error = e)
      stop(e)
    }

    handle_response <- function(res) {
      tryCatch({
        chat_log_event("mcp_response", method = method,
                       status = httr2::resp_status(res),
                       duration_s = round(as.numeric(difftime(Sys.time(), started, units = "secs")), 2))
        mcp_parse_response(res, id)
      }, error = function(e) {
        chat_log_event("mcp_parse_error", method = method, error = e)
        stop(e)
      })
    }

    if (async) {
      promises::then(httr2::req_perform_promise(req), handle_response, handle_error)
    } else {
      res <- tryCatch(httr2::req_perform(req), error = handle_error)
      handle_response(res)
    }
  }
}

mcp_tools_call <- function(call, name, arguments) {
  arguments <- mcp_compact(arguments)
  if (!length(arguments)) arguments <- mcp_empty_object()
  result <- call("tools/call", list(name = name, arguments = arguments))
  mcp_map_result(result, function(result) {
    if (is.null(result$content)) {
      stop("MCP tool '", name, "' returned no content.", call. = FALSE)
    }
    texts <- vapply(result$content, function(b) {
      if (identical(b$type, "text")) b$text %||% "" else ""
    }, character(1))
    text <- paste(texts, collapse = "\n")
    if (isTRUE(result$isError)) {
      stop("MCP tool '", name, "' failed: ", text, call. = FALSE)
    }
    if (!nzchar(text)) {
      stop("MCP tool '", name, "' returned empty content.", call. = FALSE)
    }
    text
  })
}

mcp_resources_read <- function(call, uri) {
  result <- call("resources/read", list(uri = uri))
  mcp_map_result(result, function(result) {
    if (is.null(result$contents)) {
      stop("MCP resource '", uri, "' returned no contents.", call. = FALSE)
    }
    texts <- vapply(result$contents, function(b) b$text %||% "", character(1))
    text <- paste(texts, collapse = "\n")
    if (!nzchar(text)) stop("MCP resource '", uri, "' was empty.", call. = FALSE)
    text
  })
}

chat_cap_text <- function(text, cap = 4000) {
  if (is.null(text)) return("")
  text <- as.character(text)
  if (nchar(text) <= cap) return(text)
  paste0(substr(text, 1, cap), "\n\n[... truncated: ", nchar(text) - cap,
         " characters omitted ...]")
}

chat_turn_role <- function(turn) {
  cls <- class(turn)
  if ("ellmer::UserTurn" %in% cls) "User"
  else if ("ellmer::AssistantTurn" %in% cls) "Assistant"
  else if ("ellmer::SystemTurn" %in% cls) "System"
  else "Turn"
}

chat_content_to_markdown <- function(content) {
  cls <- class(content)[1]
  if (cls == "ellmer::ContentText") {
    return(as.character(content@text %||% ""))
  }
  if (cls == "ellmer::ContentThinking") {
    thinking <- as.character(content@thinking %||% "")
    if (!nzchar(thinking)) return("")
    return(paste0("### Thinking\n\n<details>\n<summary>Model thinking</summary>\n\n",
                  thinking, "\n\n</details>"))
  }
  if (cls == "ellmer::ContentToolRequest") {
    args <- tryCatch(
      as.character(jsonlite::toJSON(content@arguments, auto_unbox = TRUE,
                                     null = "null", digits = NA)),
      error = function(e) paste("<unserializable arguments:", conditionMessage(e), ">")
    )
    return(paste0("### Tool call: `", content@name %||% "unknown", "`\n\n```json\n",
                  chat_cap_text(args), "\n```"))
  }
  if (cls == "ellmer::ContentToolResult") {
    name <- if (is.null(content@request)) "unknown" else (content@request@name %||% "unknown")
    body <- if (!is.null(content@error)) {
      err <- content@error
      err_text <- if (inherits(err, "condition")) conditionMessage(err) else
        paste(as.character(err), collapse = " ")
      paste0("**Error:** ", chat_cap_text(err_text))
    } else {
      value <- content@value
      if (is.null(value)) "" else chat_cap_text(as.character(value))
    }
    return(paste0("### Tool result: `", name, "`\n\n", body))
  }
  if (grepl("ellmer::ContentImage", cls)) {
    return("[image content omitted]")
  }
  if (cls == "ellmer::ContentCitation") {
    source <- tryCatch(as.character(content@source), error = function(e) "")
    return(paste0("[citation: ", chat_cap_text(source, 500), "]"))
  }
  paste0("[", cls, " content omitted]")
}

chat_conversation_to_markdown <- function(turns) {
  lines <- c(
    "# Data Commons chat conversation",
    "",
    paste0("Exported: ", format(Sys.time(), "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC")),
    ""
  )
  for (turn in turns) {
    lines <- c(lines, "---", "", paste0("## ", chat_turn_role(turn)), "")
    contents <- turn@contents
    if (!length(contents)) {
      text <- turn@text
      if (!is.null(text) && nzchar(paste(as.character(text), collapse = ""))) {
        lines <- c(lines, as.character(text))
      }
      next
    }
    for (content in contents) {
      lines <- c(lines, chat_content_to_markdown(content), "")
    }
  }
  paste(lines, collapse = "\n")
}
