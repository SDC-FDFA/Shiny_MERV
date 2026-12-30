MAX_TOOL_CHARS <- 8000
MAX_PLAYBOOK_CHARS <- 24000
PLAYBOOK_URIS <- c(
  "skill://data-commons-researcher/SKILL.md",
  "skill://data-commons-child-places-researcher/SKILL.md"
)

truncate_text <- function(x, max_chars = MAX_TOOL_CHARS) {
  if (is.null(x) || !is.character(x) || length(x) != 1 || is.na(x)) return("")
  if (nchar(x) <= max_chars) return(x)
  paste0(substr(x, 1, max_chars),
         "\n... [truncated: ", nchar(x), " characters total]")
}

as_string <- function(x, name = "argument") {
  if (length(x) != 1 || is.na(x)) {
    stop("`", name, "` must be one non-empty string.", call. = FALSE)
  }
  x <- trimws(as.character(x))
  if (!nzchar(x)) {
    stop("`", name, "` must be one non-empty string.", call. = FALSE)
  }
  x
}

as_optional_string <- function(x, name = "argument") {
  if (is.null(x)) NULL else as_string(x, name)
}

# Arrays arrive from JSON as lists (simplifyVector = FALSE) and from ellmer as
# character vectors; both are normalised to a character vector. The AsIs class
# (I()) is kept so jsonlite serialises the value as a JSON array, not a scalar.
as_str_array <- function(x, name = "argument", required = TRUE) {
  if (is.null(x)) {
    if (required) stop("`", name, "` is required.", call. = FALSE)
    return(NULL)
  }
  if (is.list(x)) x <- unlist(x, recursive = FALSE, use.names = FALSE)
  if (!length(x)) {
    if (required) stop("`", name, "` must contain at least one string.", call. = FALSE)
    return(NULL)
  }
  x <- trimws(as.character(x))
  if (anyNA(x) || any(!nzchar(x))) {
    stop("`", name, "` must contain only non-empty strings.", call. = FALSE)
  }
  I(x)
}

as_int <- function(x, name = "argument", min = 1, max = 50) {
  if (is.null(x)) return(NULL)
  if (length(x) != 1) {
    stop("`", name, "` must be a single whole number.", call. = FALSE)
  }
  value <- suppressWarnings(as.numeric(x))
  if (!is.finite(value) || value != floor(value) || value < min || value > max) {
    stop("`", name, "` must be a whole number between ", min, " and ", max, ".",
         call. = FALSE)
  }
  as.integer(value)
}

as_lgl <- function(x, name = "argument") {
  if (is.null(x)) return(NULL)
  if (is.logical(x) && length(x) == 1 && !is.na(x)) return(x)
  if (is.numeric(x) && length(x) == 1 && x %in% c(0, 1)) return(as.logical(x))
  if (is.character(x) && length(x) == 1 && !is.na(x)) {
    value <- tolower(trimws(x))
    if (value %in% c("true", "t", "yes", "1")) return(TRUE)
    if (value %in% c("false", "f", "no", "0")) return(FALSE)
  }
  stop("`", name, "` must be TRUE or FALSE.", call. = FALSE)
}

# Normalise the date arguments shared by the observation tools. `date` is one
# of "latest", "all", a specific date, or "range"; bounds are only valid
# together with date = "range", and "all" is rejected for child-place
# queries to prevent payload saturation.
observation_dates <- function(date, date_range_start = NULL,
                              date_range_end = NULL, child = FALSE) {
  date <- as_string(date, "date")
  start <- as_optional_string(date_range_start, "date_range_start")
  end <- as_optional_string(date_range_end, "date_range_end")
  if (child && identical(date, "all")) {
    stop("date='all' is not allowed for child observations; use 'latest' or a narrow range.",
         call. = FALSE)
  }
  if (identical(date, "range")) {
    if (is.null(start) && is.null(end)) {
      stop("Set at least one date bound when date='range'.", call. = FALSE)
    }
  } else if (!is.null(start) || !is.null(end)) {
    stop("Set date='range' explicitly when supplying date bounds.", call. = FALSE)
  }
  list(date = date, start = start, end = end)
}

# Recursively cap the length of every JSON array, and cap the row count of
# {columns, rows} tables while preserving the original row count.
mcp_json_preview <- function(x, max_items) {
  if (!is.list(x)) return(x)
  nms <- names(x)
  if (!is.null(nms) && all(c("columns", "rows") %in% nms) && is.list(x$rows)) {
    total <- length(x$rows)
    x$rows <- utils::head(x$rows, max_items)
    x$totalRows <- total
    x$truncated <- total > length(x$rows)
    return(x)
  }
  if (length(x) > max_items) x <- utils::head(x, max_items)
  lapply(x, mcp_json_preview, max_items = max_items)
}

# JSON-aware truncation: keeps the payload parseable and preserves top-level
# keys so DCIDs and metadata survive truncation. Falls back to a plain
# TRUNCATED envelope for non-JSON text.
limit_tool_payload <- function(x, max_chars = MAX_TOOL_CHARS) {
  if (is.null(x) || !is.character(x) || length(x) != 1 || is.na(x)) return("")
  if (nchar(x) <= max_chars) return(x)
  original_chars <- nchar(x)
  parsed <- tryCatch(jsonlite::fromJSON(x, simplifyVector = FALSE),
                     error = function(e) NULL)
  if (is.null(parsed) || !is.list(parsed)) {
    preview_chars <- max(100, max_chars %/% 2)
    out <- list(
      status = "TRUNCATED",
      truncated = TRUE,
      totalCharacters = original_chars,
      content = substr(x, 1, preview_chars)
    )
    return(as.character(jsonlite::toJSON(out, auto_unbox = TRUE, null = "null")))
  }
  for (item_limit in c(20, 10, 5, 2, 1)) {
    preview <- mcp_json_preview(parsed, item_limit)
    preview$`_truncation` <- list(
      truncated = TRUE,
      totalCharacters = original_chars,
      itemLimit = item_limit,
      message = "Structured preview only; refine the query for complete results."
    )
    out <- as.character(jsonlite::toJSON(preview, auto_unbox = TRUE,
                                        null = "null", digits = NA))
    if (nchar(out) <= max_chars) return(out)
  }
  out <- list(
    status = "TRUNCATED",
    truncated = TRUE,
    totalCharacters = original_chars,
    fields = names(parsed),
    message = "Result exceeded the tool-output limit; refine the query."
  )
  as.character(jsonlite::toJSON(out, auto_unbox = TRUE, null = "null"))
}

mcp_tool_result <- function(call, name, arguments,
                            max_chars = MAX_TOOL_CHARS) {
  result <- mcp_tools_call(call, name, arguments)
  mcp_map_result(result, function(text) limit_tool_payload(text, max_chars))
}

# Stable identity for a tool request, independent of the JSON-RPC id and of
# argument order: tool name + canonical (name-sorted) JSON of the arguments.
tool_request_key <- function(request) {
  args <- request@arguments
  if (is.list(args) && !is.null(names(args))) args <- args[order(names(args))]
  paste(request@name,
        as.character(jsonlite::toJSON(args, auto_unbox = TRUE,
                                     null = "null", digits = NA)))
}

# True when a turn carries only tool results and no user text, i.e. it is a
# tool-continuation turn rather than a new question.
is_tool_continuation <- function(turn) {
  contents <- turn@contents
  if (!length(contents)) return(FALSE)
  all(vapply(contents, function(c) class(c)[1] == "ellmer::ContentToolResult",
             logical(1)))
}

# True when a turn starts a NEW question: a user turn carrying text (not a
# tool-continuation turn). Used to reset the per-question guard in
# server/chat_undata.R's on_request_end hook.
guard_should_reset <- function(turn) {
  identical(chat_turn_role(turn), "User") && !is_tool_continuation(turn)
}

# Per-question guard: caps total tool calls and wall-clock time, rejects
# duplicate calls that already succeeded, counts consecutive unrecoverable
# errors and blocks the question after too many. Also accumulates the
# variable/place DCIDs seen in successful tool results so the server can
# send verifiable source links (see fun/chat_sources.R).
new_tool_guard <- function(max_calls = 12, deadline_s = 600,
                           max_consecutive_errors = 2) {
  state <- new.env()
  state$max_calls <- as.integer(max_calls)[1]
  state$deadline_s <- as.numeric(deadline_s)[1]
  state$max_consecutive_errors <- as.integer(max_consecutive_errors)[1]
  if (is.na(state$max_calls) || state$max_calls < 1 ||
      is.na(state$deadline_s) || state$deadline_s <= 0 ||
      is.na(state$max_consecutive_errors) || state$max_consecutive_errors < 1) {
    stop("Invalid tool-guard limits.", call. = FALSE)
  }

  state$reset <- function() {
    state$calls <- 0L
    state$keys <- character()
    state$successful_keys <- character()
    state$rejected_duplicate_keys <- character()
    state$duplicates <- 0L
    state$consecutive_errors <- 0L
    state$blocked <- FALSE
    state$blocked_reason <- ""
    state$started <- Sys.time()
    state$dcids <- character()
    state$places <- character()
    state$dcid_names <- character()
    invisible()
  }

  state$record_sources <- function(text) {
    if (!length(text) || !nzchar(text)) return(invisible())
    new_dcids <- extract_dcids_from_text(text)
    new_places <- extract_places_from_text(text)
    new_names <- extract_dcid_names_from_text(text)
    state$dcids <- utils::head(unique(c(state$dcids, new_dcids)),
                                MAX_SOURCE_DCIDS)
    state$places <- utils::head(unique(c(state$places, new_places)),
                                MAX_SOURCE_PLACES)
    state$dcid_names <- merge_names(state$dcid_names, new_names)
    invisible()
  }

  state$sources_message <- function() {
    sources_message(state$dcids, state$places, state$dcid_names)
  }

  state$check_deadline <- function() {
    if (isTRUE(state$blocked)) {
      ellmer::tool_reject(state$blocked_reason)
    }
    elapsed <- as.numeric(difftime(Sys.time(), state$started, units = "secs"))
    if (elapsed > state$deadline_s) {
      ellmer::tool_reject(paste0(
        "The tool-call deadline of ", state$deadline_s,
        " seconds was exceeded. Start a new question or clear the conversation."
      ))
    }
    invisible()
  }

  state$is_duplicate_success <- function(request) {
    tool_request_key(request) %in% state$successful_keys
  }

  state$check_request <- function(request) {
    state$calls <- state$calls + 1L
    if (state$calls > state$max_calls) {
      ellmer::tool_reject(paste0(
        "The limit of ", state$max_calls,
        " tool calls for this question was exceeded. Refine the question or start a new chat."
      ))
    }
    state$check_deadline()
    key <- tool_request_key(request)
    duplicate <- key %in% state$keys
    duplicate_success <- key %in% state$successful_keys
    if (duplicate) state$duplicates <- state$duplicates + 1L
    state$keys <- c(state$keys, key)
    chat_log_event("tool_request", tool = request@name %||% "unknown",
                   call = state$calls, duplicate = duplicate,
                   duplicate_success = duplicate_success)
    if (duplicate_success) {
      state$rejected_duplicate_keys <- union(state$rejected_duplicate_keys, key)
      ellmer::tool_reject(
        "This exact call already succeeded; use the earlier result. No further call is needed."
      )
    }
    invisible()
  }

  state$record_result <- function(result) {
    failed <- !is.null(result@error)
    error_text <- if (failed) {
      err <- result@error
      if (inherits(err, "condition")) conditionMessage(err) else
        paste(as.character(err), collapse = " ")
    } else {
      ""
    }
    # A duplicate rejection is recognised structurally when the request object
    # is attached (its key was recorded at rejection time); fall back to
    # message matching when the request object is absent.
    request_key <- if (is.null(result@request)) NULL else
      tool_request_key(result@request)
    duplicate_rejection <- failed && !is.null(request_key) &&
      request_key %in% state$rejected_duplicate_keys
    if (failed && !duplicate_rejection) {
      duplicate_rejection <- grepl("exact call already succeeded", error_text,
                                   fixed = TRUE)
    }
    if (duplicate_rejection && !is.null(request_key)) {
      state$rejected_duplicate_keys <- setdiff(state$rejected_duplicate_keys,
                                                request_key)
    }
    recoverable <- failed && (isTRUE(result@extra$recoverable) ||
                                 duplicate_rejection)
    if (failed && !recoverable) {
      state$consecutive_errors <- state$consecutive_errors + 1L
    } else if (!failed) {
      state$consecutive_errors <- 0L
      state$record_sources(tool_result_text(result))
      if (!is.null(result@request)) {
        state$successful_keys <- union(state$successful_keys,
                                       tool_request_key(result@request))
      }
    }
    if (state$consecutive_errors >= state$max_consecutive_errors) {
      state$blocked <- TRUE
      state$blocked_reason <- paste0(
        state$max_consecutive_errors,
        " consecutive tool errors stopped this question. Start a new question or clear the conversation."
      )
    }
    chat_log_event("tool_result",
                   tool = if (is.null(result@request)) "unknown" else
                     result@request@name %||% "unknown",
                   status = if (failed) "error" else "ok",
                   recoverable = recoverable,
                   consecutive_errors = state$consecutive_errors,
                   error = error_text)
    invisible()
  }

  state$reset()
  state
}

# Hook the guard into an ellmer chat: on_tool_request can veto a call by
# throwing ellmer_tool_reject (ellmer turns that into a ContentToolResult
# carrying the request), and on_tool_result observes every result, including
# rejections.
register_tool_guard <- function(chat, guard) {
  guard$reset()
  chat$on_tool_request(function(request) guard$check_request(request))
  chat$on_tool_result(function(result) guard$record_result(result))
  invisible(chat)
}

# ellmer tool wrappers around the Data Commons MCP tools. Argument validation
# happens here so the model gets a clean error instead of an MCP failure;
# multi-entity observations are deliberately not exposed (out of scope).
mcp_chat_tools <- function(call) {
  tools <- list()

  tools$search_indicators <- ellmer::tool(
    function(query, places = NULL, per_search_limit = 5,
             include_topics = FALSE) {
      args <- list(
        query = as_string(query, "query"),
        places = as_str_array(places, "places", required = FALSE),
        per_search_limit = as_int(per_search_limit, "per_search_limit"),
        include_topics = as_lgl(include_topics, "include_topics")
      )
      mcp_tool_result(call, "search_indicators", args)
    },
    name = "search_indicators",
    description = paste(
      "Search the Data Commons Knowledge Graph for topics and statistical",
      "variables (indicators) matching a natural-language query. Returns",
      "candidate indicator DCIDs, names, and data-availability mappings. Keep",
      "the statistical concept in 'query' and geography in 'places' (use plain",
      "English short names like 'Rwanda', 'Georgia, Asia'); do not put place",
      "names in the query unless they are part of the concept itself."
    ),
    arguments = list(
      query = ellmer::type_string(
        "Natural-language concept, e.g. 'life expectancy'. Do NOT include place names in the query unless the place is part of the concept itself (e.g. 'refugees from Afghanistan').",
        required = TRUE
      ),
      places = ellmer::type_array(
        ellmer::type_string(),
        "Optional array of plain-English place names, e.g. c('Rwanda', 'Georgia, Asia'). Do not use a comma-separated string.",
        required = FALSE
      ),
      per_search_limit = ellmer::type_integer(
        "Max results per search (1-50). Use <= 5 with include_topics=FALSE for a specific statistic.",
        required = FALSE
      ),
      include_topics = ellmer::type_boolean(
        "Include topic results in addition to variables.",
        required = FALSE
      )
    )
  )

  tools$search_child_indicators <- ellmer::tool(
    function(query, parent_place, sample_child_places, per_search_limit = 5,
             include_topics = FALSE) {
      args <- list(
        query = as_string(query, "query"),
        parent_place = as_string(parent_place, "parent_place"),
        sample_child_places = as_str_array(sample_child_places,
                                          "sample_child_places"),
        per_search_limit = as_int(per_search_limit, "per_search_limit"),
        include_topics = as_lgl(include_topics, "include_topics")
      )
      mcp_tool_result(call, "search_child_indicators", args)
    },
    name = "search_child_indicators",
    description = paste(
      "Search for indicators available at the child-place level within a",
      "parent geography. Returns candidate indicator DCIDs and child-place",
      "data availability. Use when the question spans the child places of a",
      "parent (e.g. countries within a continent or grouping). Provide a",
      "diverse sample of child places to verify sub-national coverage."
    ),
    arguments = list(
      query = ellmer::type_string(
        "Natural-language statistical concept, e.g. 'life expectancy'.",
        required = TRUE
      ),
      parent_place = ellmer::type_string(
        "Plain-English name of the parent geography, e.g. 'Europe' or 'Small Island Developing States'.",
        required = TRUE
      ),
      sample_child_places = ellmer::type_array(
        ellmer::type_string(),
        "An array of 5-6 diverse child place names, e.g. c('Kenya','Poland','Malta').",
        required = TRUE
      ),
      per_search_limit = ellmer::type_integer(
        "Max results per search (1-50).",
        required = FALSE
      ),
      include_topics = ellmer::type_boolean(
        "Include topic results in addition to variables.",
        required = FALSE
      )
    )
  )

  tools$get_variable_metadata <- ellmer::tool(
    function(variable_dcids, entity_dcids) {
      args <- list(
        variable_dcids = as_str_array(variable_dcids, "variable_dcids"),
        entity_dcids = as_str_array(entity_dcids, "entity_dcids")
      )
      mcp_tool_result(call, "get_variable_metadata", args, MAX_TOOL_CHARS * 2)
    },
    name = "get_variable_metadata",
    description = paste(
      "Retrieve structural metadata (definitions, temporal coverage,",
      "provenances, facets, entity coverage) for a list of variables. Use to",
      "verify source, date coverage and facets before fetching observations.",
      "variable_dcids must come from a search_indicators result — never guess."
    ),
    arguments = list(
      variable_dcids = ellmer::type_array(
        ellmer::type_string(),
        "Array of variable DCIDs from search results, e.g. c('undata/who/LIFE_EXPECT.AGE--Y0').",
        required = TRUE
      ),
      entity_dcids = ellmer::type_array(
        ellmer::type_string(),
        "Array of place DCIDs to check coverage for, e.g. c('country/RWA').",
        required = TRUE
      )
    )
  )

  tools$get_observations <- ellmer::tool(
    function(variable_dcid, place_dcid, date = "latest",
             date_range_start = NULL, date_range_end = NULL,
             source_override = NULL) {
      dates <- observation_dates(date, date_range_start, date_range_end,
                                 child = FALSE)
      args <- list(
        variable_dcid = as_string(variable_dcid, "variable_dcid"),
        place_dcid = as_string(place_dcid, "place_dcid"),
        date = dates$date,
        date_range_start = dates$start,
        date_range_end = dates$end,
        source_override = as_optional_string(source_override, "source_override")
      )
      mcp_tool_result(call, "get_observations", args, MAX_TOOL_CHARS * 2)
    },
    name = "get_observations",
    description = paste(
      "Retrieve time-series observations for a variable at a single place.",
      "variable_dcid must come from a search; place_dcid is a place DCID",
      "like 'country/RWA' or 'Earth'. Use date='latest' or a narrow range;",
      "set date='range' explicitly when passing date bounds."
    ),
    arguments = list(
      variable_dcid = ellmer::type_string(
        "Variable DCID from search results.", required = TRUE),
      place_dcid = ellmer::type_string(
        "Place DCID, e.g. 'country/RWA' or 'Earth'.", required = TRUE),
      date = ellmer::type_string(
        "'latest' (default), 'all', a specific date, or 'range'.",
        required = FALSE),
      date_range_start = ellmer::type_string(
        "Range start bound, e.g. '2020'. Only with date='range'.",
        required = FALSE),
      date_range_end = ellmer::type_string(
        "Range end bound, e.g. '2024'. Only with date='range'.",
        required = FALSE),
      source_override = ellmer::type_string(
        "Optional facet id to pin a specific data facet (e.g. annual).",
        required = FALSE)
    )
  )

  tools$get_child_observations <- ellmer::tool(
    function(variable_dcid, parent_place_dcid, child_place_type, date = "latest",
             date_range_start = NULL, date_range_end = NULL,
             source_override = NULL) {
      dates <- observation_dates(date, date_range_start, date_range_end,
                                 child = TRUE)
      args <- list(
        variable_dcid = as_string(variable_dcid, "variable_dcid"),
        parent_place_dcid = as_string(parent_place_dcid, "parent_place_dcid"),
        child_place_type = as_string(child_place_type, "child_place_type"),
        date = dates$date,
        date_range_start = dates$start,
        date_range_end = dates$end,
        source_override = as_optional_string(source_override, "source_override")
      )
      mcp_tool_result(call, "get_child_observations", args,
                      MAX_TOOL_CHARS * 2)
    },
    name = "get_child_observations",
    description = paste(
      "Retrieve observations for a variable across child places within a",
      "parent geographic entity. Use date='latest' or a narrow date range,",
      "never 'all', to prevent payload saturation."
    ),
    arguments = list(
      variable_dcid = ellmer::type_string(
        "Variable DCID from search_child_indicators.", required = TRUE),
      parent_place_dcid = ellmer::type_string(
        "Parent place DCID, e.g. 'country/XXX' or a grouping DCID.",
        required = TRUE),
      child_place_type = ellmer::type_string(
        "Child place type, e.g. 'Country'.", required = TRUE),
      date = ellmer::type_string(
        "'latest' (default) or 'range'; never 'all' for child places.",
        required = FALSE),
      date_range_start = ellmer::type_string(
        "Range start bound, e.g. '2020'. Only with date='range'.",
        required = FALSE),
      date_range_end = ellmer::type_string(
        "Range end bound, e.g. '2024'. Only with date='range'.",
        required = FALSE),
      source_override = ellmer::type_string(
        "Optional facet id.", required = FALSE)
    )
  )

  playbook_cache <- new.env(parent = emptyenv())
  tools$read_playbook <- ellmer::tool(
    function(uri) {
      uri <- as_string(uri, "uri")
      if (!uri %in% PLAYBOOK_URIS) {
        stop("Unsupported playbook URI: ", uri, ". Use one of: ",
             paste(PLAYBOOK_URIS, collapse = ", "), call. = FALSE)
      }
      if (!is.null(playbook_cache[[uri]])) return(playbook_cache[[uri]])
      value <- mcp_map_result(mcp_resources_read(call, uri), function(text) {
        limit_tool_payload(text, MAX_PLAYBOOK_CHARS)
      })
      playbook_cache[[uri]] <- value
      value
    },
    name = "read_playbook",
    description = paste(
      "Read a SKILL.md playbook resource. Each URI is fetched at most once per",
      "conversation. Use",
      "skill://data-commons-researcher/SKILL.md (general single-place research),",
      "skill://data-commons-child-places-researcher/SKILL.md (child places)."
    ),
    arguments = list(
      uri = ellmer::type_string(
        "Playbook URI, one of the skill:// URIs listed in the description.",
        required = TRUE
      )
    )
  )

  tools
}
