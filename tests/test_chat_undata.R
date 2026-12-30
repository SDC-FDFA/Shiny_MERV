source("fun/mcp_undata.R")
source("fun/mcp_tools_undata.R")
source("fun/chat_sources.R")

expect_error <- function(expr) {
  result <- tryCatch({
    eval.parent(substitute(expr))
    NULL
  }, error = identity)
  stopifnot(inherits(result, "error"))
  invisible(result)
}

stopifnot(identical(mcp_empty_object(), structure(list(), names = character())))
stopifnot(identical(
  as.character(jsonlite::toJSON(list(params = mcp_empty_object()), auto_unbox = TRUE)),
  "{\"params\":{}}"
))

stopifnot(identical(as_str_array("Rwanda"), I("Rwanda")))
stopifnot(identical(as_str_array("Georgia, Asia"), I("Georgia, Asia")))
stopifnot(identical(as_str_array(c("Rwanda", "Kenya")), I(c("Rwanda", "Kenya"))))
stopifnot(identical(
  as.character(jsonlite::toJSON(list(places = as_str_array("Rwanda")), auto_unbox = TRUE)),
  "{\"places\":[\"Rwanda\"]}"
))
stopifnot(is.null(as_str_array(NULL, required = FALSE)))
expect_error(as_str_array(character()))
expect_error(as_str_array(c("Rwanda", "")))

stopifnot(identical(as_int("5"), 5L))
stopifnot(identical(as_lgl("false"), FALSE))
stopifnot(identical(as_lgl(1), TRUE))
expect_error(as_int("abc"))
expect_error(as_int(1.5))
expect_error(as_int(0))
expect_error(as_int(51))
expect_error(as_lgl("maybe"))
expect_error(as_string(c("a", "b")))

valid_dates <- observation_dates("range", "2020", "2024")
stopifnot(identical(valid_dates$date, "range"))
stopifnot(identical(valid_dates$start, "2020"))
expect_error(observation_dates("all", NULL, NULL, child = TRUE))
expect_error(observation_dates("latest", "2020", NULL))
expect_error(observation_dates("range", NULL, NULL))

captured <- NULL
fake_call <- function(method, params) {
  captured <<- params
  list(content = list(list(type = "text", text = "{\"status\":\"SUCCESS\"}")))
}
text <- mcp_tools_call(
  fake_call,
  "search_indicators",
  list(query = "life expectancy", places = as_str_array("Rwanda"), optional = NULL)
)
stopifnot(grepl("SUCCESS", text))
stopifnot(!"optional" %in% names(captured$arguments))
stopifnot(identical(captured$arguments$places, I("Rwanda")))
mcp_tools_call(fake_call, "empty", list())
stopifnot(identical(captured$arguments, mcp_empty_object()))

error_call <- function(...) {
  list(
    isError = TRUE,
    content = list(list(type = "text", text = "bad arguments"))
  )
}
expect_error(mcp_tools_call(error_call, "search_indicators", list(query = "x")))

mapped <- mcp_map_result(promises::promise_resolve(2), function(x) x + 1)
stopifnot(promises::is.promise(mapped))
mapped_value <- NULL
promises::then(mapped, function(x) mapped_value <<- x)
for (i in 1:20) {
  later::run_now(0.01)
  if (!is.null(mapped_value)) break
}
stopifnot(identical(mapped_value, 3))

small <- "{\"status\":\"SUCCESS\"}"
stopifnot(identical(limit_tool_payload(small), small))
large <- as.character(jsonlite::toJSON(
  list(data = list(
    columns = c("date", "value"),
    rows = lapply(1:1000, function(i) list(2000 + i, i))
  )),
  auto_unbox = TRUE
))
limited <- limit_tool_payload(large, 2000)
stopifnot(nchar(limited) <= 2000)
limited_json <- jsonlite::fromJSON(limited, simplifyVector = FALSE)
stopifnot(isTRUE(limited_json$`_truncation`$truncated))
plain_limited <- limit_tool_payload(strrep("x", 5000), 1000)
plain_json <- jsonlite::fromJSON(plain_limited, simplifyVector = FALSE)
stopifnot(identical(plain_json$status, "TRUNCATED"))

request_one <- ellmer::ContentToolRequest(
  id = "1", name = "search", arguments = list(query = "x", limit = 5)
)
request_two <- ellmer::ContentToolRequest(
  id = "2", name = "search", arguments = list(query = "y", limit = 5)
)
request_three <- ellmer::ContentToolRequest(
  id = "3", name = "search", arguments = list(query = "z", limit = 5)
)
stopifnot(identical(
  tool_request_key(request_one),
  tool_request_key(ellmer::ContentToolRequest(
    id = "4", name = "search", arguments = list(limit = 5, query = "x")
  ))
))

tool_turn <- ellmer::UserTurn(list(ellmer::ContentToolResult(value = "ok")))
text_turn <- ellmer::UserTurn(list(ellmer::ContentText("new question")))
mixed_turn <- ellmer::UserTurn(list(
  ellmer::ContentToolResult(value = "ok"),
  ellmer::ContentText("new question")
))
stopifnot(is_tool_continuation(tool_turn))
stopifnot(!is_tool_continuation(text_turn))
stopifnot(!is_tool_continuation(mixed_turn))

# A new question (user turn carrying text) resets the per-question guard;
# tool-continuation turns and assistant turns do not.
assistant_turn <- ellmer::AssistantTurn(list(ellmer::ContentText("answer")))
stopifnot(guard_should_reset(text_turn))
stopifnot(guard_should_reset(mixed_turn))
stopifnot(!guard_should_reset(tool_turn))
stopifnot(!guard_should_reset(assistant_turn))

guard <- new_tool_guard(max_calls = 2, deadline_s = 60)
guard$check_request(request_one)
guard$record_result(ellmer::ContentToolResult(request = request_one, error = "bad payload"))
guard$check_request(request_one)
stopifnot(identical(guard$calls, 2L), identical(guard$duplicates, 1L))
max_calls_rejection <- expect_error(guard$check_request(request_two))
stopifnot(inherits(max_calls_rejection, "ellmer_tool_reject"))
guard$reset()
guard$record_result(ellmer::ContentToolResult(
  error = "correctable", extra = list(recoverable = TRUE)
))
guard$record_result(ellmer::ContentToolResult(
  error = "correctable", extra = list(recoverable = TRUE)
))
stopifnot(identical(guard$consecutive_errors, 0L), !isTRUE(guard$blocked))
guard$reset()
guard$record_result(ellmer::ContentToolResult(error = "one"))
guard$record_result(ellmer::ContentToolResult(value = "ok"))
stopifnot(identical(guard$consecutive_errors, 0L))
guard$record_result(ellmer::ContentToolResult(error = "one"))
guard$record_result(ellmer::ContentToolResult(error = "two"))
expect_error(guard$check_deadline())
guard$reset()
stopifnot(!isTRUE(guard$blocked))

success_guard <- new_tool_guard(max_calls = 4, deadline_s = 60)
success_guard$check_request(request_one)
success_guard$record_result(ellmer::ContentToolResult(
  request = request_one, value = "ok"
))
stopifnot(success_guard$is_duplicate_success(request_one))
rejection <- expect_error(success_guard$check_request(request_one))
stopifnot(inherits(rejection, "ellmer_tool_reject"))
# Structural detection: request attached → recognized as duplicate rejection
success_guard$record_result(ellmer::ContentToolResult(
  request = request_one, error = conditionMessage(rejection)
))
stopifnot(identical(success_guard$consecutive_errors, 0L))
# After the rejection is consumed, a later error on the same key is genuine
success_guard$record_result(ellmer::ContentToolResult(
  request = request_one, error = "completely unrelated error"
))
stopifnot(identical(success_guard$consecutive_errors, 1L))
# Message fallback: when the request object is absent, detection still works
fallback_guard <- new_tool_guard(max_calls = 4, deadline_s = 60)
fallback_guard$check_request(request_one)
fallback_guard$record_result(ellmer::ContentToolResult(
  request = request_one, value = "ok"
))
expect_error(fallback_guard$check_request(request_one))
fallback_guard$record_result(ellmer::ContentToolResult(
  request = NULL, error = "Tool call rejected. This exact call already succeeded; use the earlier result. No further call is needed."
))
stopifnot(identical(fallback_guard$consecutive_errors, 0L))
fallback_guard$reset()
success_guard$check_request(request_two)
success_guard$reset()
stopifnot(!success_guard$is_duplicate_success(request_one))

deadline_guard <- new_tool_guard(deadline_s = 0.001)
Sys.sleep(0.01)
expect_error(deadline_guard$check_deadline())

sse_response <- function(body, content_type = "text/event-stream") {
  httr2::response(
    status_code = 200L,
    headers = list(`content-type` = content_type),
    method = "POST", url = "http://mcp.test",
    body = charToRaw(body)
  )
}

# exact id match wins even when other events precede it
sse <- sse_response(paste0(
  "event: message\ndata: {\"jsonrpc\":\"2.0\",\"method\":\"notifications/progress\"}\n\n",
  "event: message\ndata: {\"jsonrpc\":\"2.0\",\"id\":7,\"result\":{\"value\":42}}\n\n"
))
stopifnot(identical(mcp_parse_response(sse, 7)$value, 42L))

# no id match: fall back to the last event carrying a result, skipping notifications
sse <- sse_response(paste0(
  "event: message\ndata: {\"jsonrpc\":\"2.0\",\"method\":\"notifications/progress\"}\n\n",
  "event: message\ndata: {\"jsonrpc\":\"2.0\",\"result\":{\"value\":1}}\n\n",
  "event: message\ndata: {\"jsonrpc\":\"2.0\",\"result\":{\"value\":2}}\n\n"
))
stopifnot(identical(mcp_parse_response(sse, 999)$value, 2L))

# stream with only notifications and no response: hard error, not a silent wrong pick
sse <- sse_response(
  "event: message\ndata: {\"jsonrpc\":\"2.0\",\"method\":\"notifications/progress\"}\n\n"
)
no_response <- expect_error(mcp_parse_response(sse, 999))
stopifnot(grepl("no response", conditionMessage(no_response), fixed = TRUE))

# plain JSON content type still works
sse <- sse_response("{\"jsonrpc\":\"2.0\",\"id\":7,\"result\":{\"value\":42}}",
                    content_type = "application/json")
stopifnot(identical(mcp_parse_response(sse, 7)$value, 42L))

playbook_calls <- 0L
playbook_call <- function(method, params) {
  playbook_calls <<- playbook_calls + 1L
  list(contents = list(list(text = "playbook")))
}
tools <- mcp_chat_tools(playbook_call)
stopifnot(identical(
  unname(vapply(tools, function(tool) tool@name, character(1))),
  names(tools)
))
uri <- PLAYBOOK_URIS[1]
first <- tools$read_playbook(uri)
second <- tools$read_playbook(uri)
stopifnot(identical(first, "playbook"))
stopifnot(identical(second, "playbook"))
stopifnot(identical(playbook_calls, 1L))
expect_error(tools$read_playbook("skill://unsupported/SKILL.md"))

chat_log_event("test_event")

status <- chat_config_status(
  llm = list(base_url = "http://x/v1", model = "m", api_key = "k"),
  mcp = list(url = "http://x/mcp")
)
stopifnot(isTRUE(status$ok), !length(status$problems))

status <- chat_config_status(llm = NULL, mcp = list(url = "http://x/mcp"))
stopifnot(!isTRUE(status$ok), any(grepl("llm", status$problems)))

status <- chat_config_status(
  llm = list(base_url = "", model = "m", api_key = "k"),
  mcp = list(url = "not-a-url")
)
stopifnot(!isTRUE(status$ok),
          any(grepl("base_url", status$problems)),
          any(grepl("mcp.url", status$problems)))

status <- chat_config_status(
  llm = list(base_url = "http://x/v1", model = "m", api_key = "k",
             temperature = -1, max_tokens = "abc"),
  mcp = list(url = "http://x/mcp")
)
stopifnot(!isTRUE(status$ok),
          any(grepl("temperature", status$problems)),
          any(grepl("max_tokens", status$problems)))

status <- chat_config_status(
  llm = list(base_url = "http://x/v1", model = "m", api_key = "k",
             temperature = 0, max_tokens = 2048),
  mcp = list(url = "http://x/mcp")
)
stopifnot(isTRUE(status$ok))

# ---------------------------------------------------------------------------
# Source-link extraction and payload building (fun/chat_sources.R).
# Fixtures mirror the four real tool-response shapes captured from the live MCP
# endpoint; the tests are deliberately self-contained so they do not depend on
# captured files or on the developer's config.yml.
# ---------------------------------------------------------------------------

BASE <- "http://dc.test"

search_indicators_json <- as.character(jsonlite::toJSON(list(
  status = "SUCCESS",
  dcidNameMappings = list(
    `country/TGO` = "Togo",
    `undata/who/LIFE_EXPECT.AGE--Y0` = "Life expectancy"
  ),
  dcidPlaceTypeMappings = list(`country/TGO` = list("Country")),
  variables = list(list(
    dcid = "undata/who/LIFE_EXPECT.AGE--Y0",
    placesWithData = list("country/TGO")
  ))
), auto_unbox = TRUE, null = "null"))

search_child_indicators_json <- as.character(jsonlite::toJSON(list(
  status = "SUCCESS",
  dcidNameMappings = list(
    africa = "Africa",
    `country/TGO` = "Togo",
    `undata/who/LIFE_EXPECT.AGE--Y0` = "Life expectancy"
  ),
  dcidPlaceTypeMappings = list(
    africa = list("Continent"),
    `country/TGO` = list("Country")
  ),
  resolvedParentPlace = list(dcid = "africa", name = "Africa"),
  variables = list(list(
    dcid = "undata/who/LIFE_EXPECT.AGE--Y0",
    placesWithData = list("country/TGO")
  ))
), auto_unbox = TRUE, null = "null"))

get_observations_json <- as.character(jsonlite::toJSON(list(
  data = list(
    columns = list("observationAbout", "date", "value"),
    rows = list(list("country/TGO", "2021", 63.86))
  ),
  entityMetadata = list(
    columns = list("dcid", "name"),
    rows = list(list("country/TGO", "Togo"))
  ),
  sourceMetadata = list(
    observationPeriod = "P1Y",
    provenanceUrl = "https://www.who.int/data",
    unit = "undata/UNIT_MEASURE-TIME_YR"
  ),
  variable = list(
    dcid = "undata/who/LIFE_EXPECT.AGE--Y0",
    name = "Life expectancy"
  )
), auto_unbox = TRUE, null = "null"))

get_variable_metadata_json <- as.character(jsonlite::toJSON(list(
  status = "SUCCESS",
  provenances = list(`undata/p/WHO` = list(
    id = "undata/p/WHO",
    properties = list(url = "https://www.who.int/data")
  )),
  variables = list(list(
    `undata/who/LIFE_EXPECT.AGE--Y0` = list(
      id = "undata/who/LIFE_EXPECT.AGE--Y0",
      name = "Life expectancy",
      facets = list(list(
        id = "7248648420381455101",
        obsCount = 22,
        scope = list(entityCoverage = list("country/TGO"))
      ))
    )
  ))
), auto_unbox = TRUE, null = "null"))

# Variable DCIDs: namespace-prefixed ids only; provenance containers and unit
# identifiers are dropped.
stopifnot(identical(
  extract_dcids_from_text(get_observations_json),
  "undata/who/LIFE_EXPECT.AGE--Y0"
))
stopifnot(identical(
  extract_dcids_from_text(get_variable_metadata_json),
  "undata/who/LIFE_EXPECT.AGE--Y0"
))
stopifnot(identical(extract_dcids_from_text(""), character()))
stopifnot(identical(extract_dcids_from_text("no ids here"), character()))
stopifnot(length(extract_dcids_from_text(
  paste0("undata/who/V", 1:50, collapse = " ")
)) == MAX_SOURCE_DCIDS)

# Place DCIDs: recovered structurally from every payload shape, with no false
# positives from publisher URLs ("https://www.who.int/data") or unit identifiers
# ("undata/UNIT_MEASURE-TIME_YR").
stopifnot(identical(extract_places_from_text(search_indicators_json),
                    "country/TGO"))
stopifnot(identical(extract_places_from_text(search_child_indicators_json),
                    c("africa", "country/TGO")))
stopifnot(identical(extract_places_from_text(get_observations_json),
                    "country/TGO"))
stopifnot(identical(extract_places_from_text(get_variable_metadata_json),
                    "country/TGO"))
stopifnot(identical(extract_places_from_text(""), character()))
stopifnot(identical(extract_places_from_text("not json at all"), character()))
stopifnot(identical(extract_places_from_text(substr(search_indicators_json, 1, 120)),
                    character()))
many_places <- as.character(jsonlite::toJSON(list(
  dcidPlaceTypeMappings = setNames(
    lapply(1:50, function(i) list("Country")),
    paste0("country/", 1:50)
  )
), auto_unbox = TRUE, null = "null"))
stopifnot(length(extract_places_from_text(many_places)) == MAX_SOURCE_PLACES)
stopifnot(identical(extract_places_from_text(many_places),
                     paste0("country/", 1:MAX_SOURCE_PLACES)))

# The "dcid" column of a {columns, rows} table can hold VARIABLE DCIDs
# (e.g. get_variable_metadata tables) — the "undata/" namespace filter must
# drop them so they never leak into the Places line of the footer.
variable_table_json <- as.character(jsonlite::toJSON(list(
  variables = list(
    columns = list("dcid", "name"),
    rows = list(
      list("undata/eclac/POVERTY_RATE.POVERTY_STATUS--POVERTY", "Poverty rate"),
      list("undata/who/LIFE_EXPECT.AGE--Y0", "Life expectancy")
    )
  ),
  entityMetadata = list(
    columns = list("dcid", "name"),
    rows = list(list("country/UGA", "Uganda"))
  )
), auto_unbox = TRUE, null = "null"))
stopifnot(identical(extract_places_from_text(variable_table_json), "country/UGA"))

# merge_names keeps the first value per name and PRESERVES names; base::union()
# would return an unnamed vector here, silently degrading every display name back
# to a raw DCID.
stopifnot(identical(names(merge_names(c(x = "1"), c(y = "3"))), c("x", "y")))
stopifnot(identical(unname(merge_names(c(x = "1"), c(x = "9"))), "1"))
stopifnot(identical(names(merge_names(character(), c(x = "1"))), "x"))
stopifnot(identical(names(merge_names(c(x = "1"), character())), "x"))
stopifnot(length(union(c(x = "1"), c(y = "3"))) == 2L)
stopifnot(is.null(names(union(c(x = "1"), c(y = "3")))))

# Display names fall back to the DCID when no mapping exists.
names_map <- merge_names(
  extract_dcid_names_from_text(search_child_indicators_json),
  extract_dcid_names_from_text(get_observations_json)
)
stopifnot(identical(names_map[["country/TGO"]], "Togo"))
stopifnot(identical(names_map[["africa"]], "Africa"))
stopifnot(identical(unname(dcid_display_names(c("country/TGO", "country/ZZZ"),
                                              names_map)),
                    c("Togo", "country/ZZZ")))

# API link shape: one "entities" param per place (the repeat format the Data
# Commons frontend itself sends). Both params are mandatory server-side, so an
# empty place list must fall back to the explorer link rather than emit a
# guaranteed-400 URL.
stopifnot(identical(
  dc_series_api_url("undata/who/X", "country/TGO", base = BASE),
  paste0(BASE, "/api/observations/series/all?entities=country/TGO",
         "&variables=undata/who/X")
))
stopifnot(identical(
  dc_series_api_url("undata/who/X", c("country/TGO", "country/KEN"), base = BASE),
  paste0(BASE, "/api/observations/series/all?entities=country/TGO",
         "&entities=country/KEN&variables=undata/who/X")
))
stopifnot(identical(
  dc_series_api_url("undata/who/X", character(), base = BASE),
  paste0(BASE, "/tools/statvar#sv=undata/who/X")
))
stopifnot(is.null(dc_series_api_url("", "country/TGO", base = BASE)))
stopifnot(identical(dc_place_url("country/TGO", base = BASE),
                    paste0(BASE, "/place/country/TGO")))

# Payload shape: one entry per variable DCID, each carrying its place links and
# the exact-data API link; empty when no data was used.
payload <- sources_message(
  c("undata/who/LIFE_EXPECT.AGE--Y0"),
  c("country/TGO", "africa"),
  names_map,
  base = BASE
)
stopifnot(length(payload) == 1L)
stopifnot(identical(payload[[1]]$label, "Life expectancy"))
stopifnot(identical(payload[[1]]$url,
                    paste0(BASE, "/tools/statvar#sv=undata/who/LIFE_EXPECT.AGE--Y0")))
stopifnot(identical(vapply(payload[[1]]$places, function(p) p$dcid, character(1)),
                    c("country/TGO", "africa")))
stopifnot(identical(vapply(payload[[1]]$places, function(p) p$label, character(1)),
                    c("Togo", "Africa")))
stopifnot(identical(payload[[1]]$api_url,
                    paste0(BASE, "/api/observations/series/all?",
                           "entities=country/TGO&entities=africa",
                           "&variables=undata/who/LIFE_EXPECT.AGE--Y0")))
stopifnot(identical(sources_message(character(), character(), character(),
                                     base = BASE), list()))

# No places known: the API link must degrade to the explorer link, and the
# payload must still be well-formed for the client.
no_place_payload <- sources_message("undata/who/X", character(), character(),
                                    base = BASE)
stopifnot(length(no_place_payload) == 1L)
stopifnot(identical(no_place_payload[[1]]$places, list()))
stopifnot(identical(no_place_payload[[1]]$api_url,
                    paste0(BASE, "/tools/statvar#sv=undata/who/X")))

# Guard accumulation: places are collected alongside DCIDs and cleared on reset.
# The guard builds URLs from the configured MCP base, so the expected URL is
# compared against the same base rather than the test fixture BASE.
guard_base <- dc_search_base()
guard_sources <- new_tool_guard(max_calls = 4, deadline_s = 60)
guard_sources$reset()
stopifnot(length(guard_sources$dcids) == 0L, length(guard_sources$places) == 0L)
guard_sources$record_sources(search_child_indicators_json)
guard_sources$record_sources(get_observations_json)
guard_sources$record_sources("")
guard_msg <- guard_sources$sources_message()
stopifnot(length(guard_msg) == 1L)
stopifnot(identical(vapply(guard_msg[[1]]$places, function(p) p$dcid, character(1)),
                    c("africa", "country/TGO")))
stopifnot(identical(guard_msg[[1]]$api_url,
                    paste0(guard_base, "/api/observations/series/all?",
                           "entities=africa&entities=country/TGO",
                           "&variables=undata/who/LIFE_EXPECT.AGE--Y0")))
guard_sources$reset()
stopifnot(length(guard_sources$dcids) == 0L, length(guard_sources$places) == 0L)
stopifnot(identical(guard_sources$sources_message(), list()))

# Per-question reset: a new user question clears the accumulated sources (this
# is what server/chat_undata.R's on_request_end does via guard_should_reset);
# a tool-continuation turn must not reset.
reset_guard <- new_tool_guard(max_calls = 4, deadline_s = 60)
reset_guard$record_sources(search_child_indicators_json)
stopifnot(length(reset_guard$sources_message()) == 1L)
if (guard_should_reset(tool_turn)) reset_guard$reset()
stopifnot(length(reset_guard$sources_message()) == 1L)
if (guard_should_reset(text_turn)) reset_guard$reset()
stopifnot(identical(reset_guard$sources_message(), list()))
stopifnot(length(reset_guard$dcids) == 0L, length(reset_guard$places) == 0L)

# register_tool_guard wires the guard into a real chat via the
# on_tool_request / on_tool_result hooks: requests are counted and capped,
# and successful results accumulate source DCIDs/places.
hook_chat <- ellmer::chat_openai_compatible(
  base_url = "http://x/v1", model = "m", credentials = function() "k"
)
hook_tool <- ellmer::tool(
  function(x) paste("got", x), name = "echo", description = "echo",
  arguments = list(x = ellmer::type_string())
)
hook_chat$register_tools(list(hook_tool))
hook_guard <- new_tool_guard(max_calls = 2, deadline_s = 60)
register_tool_guard(hook_chat, hook_guard)
hook_priv <- hook_chat$.__enclos_env__$private
stopifnot(hook_priv$callback_on_tool_request$count() == 1)
stopifnot(hook_priv$callback_on_tool_result$count() == 1)
hook_req <- ellmer::ContentToolRequest(id = "1", name = "echo",
                                        arguments = list(x = "a"))
hook_priv$callback_on_tool_request$invoke(hook_req)
hook_priv$callback_on_tool_request$invoke(hook_req)
stopifnot(identical(hook_guard$calls, 2L))
hook_reject <- expect_error(hook_priv$callback_on_tool_request$invoke(hook_req))
stopifnot(inherits(hook_reject, "ellmer_tool_reject"))
hook_priv$callback_on_tool_result$invoke(ellmer::ContentToolResult(
  request = hook_req, value = search_child_indicators_json
))
stopifnot(identical(hook_guard$dcids, "undata/who/LIFE_EXPECT.AGE--Y0"))
stopifnot(identical(hook_guard$places, c("africa", "country/TGO")))

cat("All chat/MCP regression tests passed\n")
