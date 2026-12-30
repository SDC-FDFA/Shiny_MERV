# Source links for the Data Commons Chat.
#
# When the assistant answers a question using MCP tools, the tool responses
# contain variable DCIDs of the form "undata/<publisher>/<code>" and place DCIDs
# of the form "<entity>/<code>" (e.g. "country/TGO"). These helpers extract them
# from tool-response text and turn them into verifiable links so users can open
# the source and check the figures. See TODO_chat_source_links.md for the full
# plan.
#
# Collection happens in the tool guard (fun/mcp_tools_undata.R, new_tool_guard):
# on_request_end's turn does NOT carry ContentToolResult objects (the hook
# fires before the tool executes), so the guard accumulates DCIDs from each
# successful tool result instead. The guard is reset when a new user question
# arrives (guard_should_reset), so accumulation is scoped to one question. The
# hook in server/chat_undata.R sends the guard's accumulated sources to the
# client (www/chat_sources.js).

# Base URL of the Data Commons web UI (the MCP endpoint minus its "/mcp" path).
dc_search_base <- function() {
  url <- config::get("mcp")$url
  sub("/mcp/?$", "", url)
}

# Cap on variable source links per question.
MAX_SOURCE_DCIDS <- 10L

# Cap on place links per question (supplementary to the variable links).
MAX_SOURCE_PLACES <- 10L

# Extract variable DCIDs ("undata/<publisher>/<code>") from tool-response text.
# Non-variable ID spaces share the "undata/" prefix and are dropped:
# provenance containers ("undata/p/WHO") and unit identifiers
# ("undata/UNIT_MEASURE-..."). Results are deduplicated and capped at
# MAX_SOURCE_DCIDS entries.
extract_dcids_from_text <- function(text) {
  if (!length(text)) return(character())
  hits <- unlist(regmatches(text, gregexpr("undata/[A-Za-z0-9_./-]+", text)))
  hits <- unique(hits[!is.na(hits)])
  hits <- hits[!grepl("^undata/(p|UNIT_MEASURE)", hits)]
  utils::head(hits, MAX_SOURCE_DCIDS)
}

# Object keys whose VALUES are ARRAYS OF PLACE DCIDs. "placesWithData" is the
# search_indicators / search_child_indicators spelling; "entityCoverage" is the
# get_variable_metadata spelling (facets[].scope.entityCoverage).
PLACE_ARRAY_KEYS <- c("placesWithData", "entityCoverage")

# Object keys whose VALUES ARE keyed BY place DCID. "dcidPlaceTypeMappings" is
# authoritative (every key is a place DCID); "dcidNameMappings" mixes place DCIDs
# with variable DCIDs, so its keys are filtered below.
PLACE_KEY_OBJECTS <- c("dcidPlaceTypeMappings", "dcidNameMappings")

# Object keys holding a SCALAR place DCID.
PLACE_SCALAR_OBJECTS <- c("resolvedParentPlace")

# Extract place DCIDs from tool-response text.
#
# Place DCIDs are harvested STRUCTURALLY, never by regex. Two properties of the
# payloads make a regex unusable (verified against live tool output,
# 2026-12-30):
#   * A regex cannot tell a bare place DCID ("africa":"Africa") apart from a JSON
#     field name ("status":"SUCCESS") — both are "word":"word", and the grouping
#     DCIDs are exactly the bare form that only structure can identify.
#   * A regex picks up the publisher URL "https://www.who.int/data" as the place
#     "int/data" and unit IDs ("undata/UNIT_MEASURE-TIME_YR") as places, while
#     dropping real ones ("country/TGO" is 3 chars, shorter than "country").
# Every place-bearing payload is JSON and the DCIDs sit in a small set of known
# keys, so structure is both available and reliable.
#
# The only heuristic is the "undata/" namespace filter on the name mappings: that
# prefix is exactly how the API distinguishes variable DCIDs and provenance
# containers from place DCIDs. Results are deduplicated (first occurrence wins)
# and capped at MAX_SOURCE_PLACES entries.
extract_places_from_text <- function(text) {
  if (length(text) != 1L || is.na(text) || !nzchar(text)) return(character())
  parsed <- tryCatch(jsonlite::fromJSON(text, simplifyVector = FALSE),
                     error = function(e) NULL)
  if (!is.list(parsed)) return(character())
  places <- character()
  for (key in PLACE_KEY_OBJECTS) {
    places <- c(places, object_keys(parsed[[key]], drop_undata = TRUE))
  }
  for (key in PLACE_SCALAR_OBJECTS) {
    places <- c(places, scalar_object_field(parsed[[key]], "dcid"))
  }
  for (key in PLACE_ARRAY_KEYS) {
    places <- c(places, collect_key_strings(parsed, key))
  }
  places <- c(places, collect_table_dcid_column(parsed))
  places <- places[!is.na(places) & nzchar(places)]
  # The "undata/" namespace holds variable DCIDs, provenance containers and
  # unit identifiers — never place DCIDs. Apply the filter to ALL harvested
  # places, including the table "dcid" column, whose cells can be variable
  # DCIDs (e.g. get_variable_metadata tables).
  places <- places[!grepl("^undata/", places)]
  utils::head(unique(places), MAX_SOURCE_PLACES)
}

# Names of a parsed JSON object's keys, optionally dropping the "undata/"
# namespace (variable DCIDs and provenance containers live there, never place
# DCIDs). Returns character() for anything that is not a named object.
object_keys <- function(x, drop_undata = FALSE) {
  if (!is.list(x)) return(character())
  keys <- names(x)
  if (is.null(keys)) return(character())
  if (drop_undata) keys <- keys[!grepl("^undata/", keys)]
  keys
}

# The "dcid" field of a parsed JSON object (e.g. resolvedParentPlace), or
# character() when absent or not a single non-empty string.
scalar_object_field <- function(x, field) {
  if (!is.list(x)) return(character())
  value <- x[[field]]
  if (is.character(value) && length(value) == 1 && nzchar(value)) value else character()
}

# Collect every string held under `key` anywhere in a parsed JSON tree. Written as
# a walk so it handles both shapes the "variables" field takes: an array of
# objects (search_indicators) and an object keyed by DCID (get_variable_metadata).
collect_key_strings <- function(x, key, out = character()) {
  if (!is.list(x)) return(out)
  keys <- names(x)
  if (is.null(keys)) keys <- rep("", length(x))
  keys[is.na(keys)] <- ""
  for (i in seq_along(x)) {
    # A named element whose key IS the target contributes its strings. Unnamed
    # elements must never default to the target key: that would sweep in every
    # string of an unnamed row (e.g. {columns: [...], rows: [[...]]}).
    if (identical(keys[[i]], key)) {
      out <- c(out, as_strings(x[[i]]))
    }
    out <- collect_key_strings(x[[i]], key, out)
  }
  out
}

# Flatten a parsed JSON value to its character leaves. Under simplifyVector =
# FALSE a JSON array is an UNNAMED LIST, not a character vector, so a plain
# is.character() guard silently drops every array-valued field.
as_strings <- function(x) {
  if (is.character(x)) return(x)
  if (!is.list(x)) return(character())
  unlist(x, use.names = FALSE)
}

# Harvest the "dcid" COLUMN of every columnar payload {columns: [...],
# rows: [[...]]}. get_observations carries the place DCID of each row in
# entityMetadata's "dcid" column; other columns (observationAbout, date, value)
# are not place DCIDs and are ignored.
collect_table_dcid_column <- function(x, out = character()) {
  if (!is.list(x)) return(out)
  keys <- names(x)
  if (is.null(keys)) keys <- rep("", length(x))
  keys[is.na(keys)] <- ""
  for (i in seq_along(x)) {
    value <- x[[i]]
    if (is.list(value)) {
      vkeys <- names(value)
      if (!is.null(vkeys) && all(c("columns", "rows") %in% vkeys)) {
        out <- c(out, table_dcid_cells(value))
      }
      out <- collect_table_dcid_column(value, out)
    }
  }
  out
}

# Cells of the "dcid" column of one {columns, rows} payload. Under
# simplifyVector = FALSE both fields are UNNAMED lists, so the column names must
# be coerced explicitly (is.character() on them is FALSE and silently skips the
# column).
table_dcid_cells <- function(table) {
  columns <- table$columns
  rows <- table$rows
  if (!is.list(columns) && !is.character(columns)) return(character())
  if (!is.list(rows)) return(character())
  col_names <- unlist(columns, use.names = FALSE)
  j <- which(col_names == "dcid")
  if (!length(j)) return(character())
  j <- j[[1]]
  out <- character()
  for (row in rows) {
    if (!is.list(row) || length(row) < j) next
    cell <- row[[j]]
    if (is.character(cell) && length(cell) == 1 && nzchar(cell)) out <- c(out, cell)
  }
  out
}

# Extract "dcid": "name" pairs from tool-response text (search_indicators'
# "dcidNameMappings", get_observations' "entityMetadata"), as a named character
# vector. Names are harvested for BOTH variable DCIDs (undata/...) and place
# DCIDs (country/...).
extract_dcid_names_from_text <- function(text) {
  if (!length(text)) return(character())
  pairs <- unlist(regmatches(text, gregexpr('"[^"]+"\\s*:\\s*"[^"]*"', text)))
  out <- character()
  for (pat in pairs) {
    m <- regmatches(pat, regexec('"([^"]+)"\\s*:\\s*"([^"]*)"', pat))[[1]]
    if (length(m) == 3) out <- c(out, stats::setNames(m[3], m[2]))
  }
  out
}

# Build the verifiable link for one variable DCID: the Statistical Variable
# Explorer deep link "<base>/tools/statvar#sv=<dcid>". The explorer page reads
# the "sv" hash param on load and fetches the variable's metadata and
# observations (see stat_var.js). The DCID is URL-encoded for safety; "/" is
# left intact (readable and valid inside a hash param value).
dc_statvar_url <- function(dcid, base = dc_search_base()) {
  paste0(base, "/tools/statvar#sv=", utils::URLencode(dcid))
}

# Build the verifiable link for one place DCID: the Place Explorer page
# "<base>/place/<place_dcid>". The page reads the place DCID from the URL path
# (verified: /place/country/TGO renders with data-place-dcid="country/TGO")
# and fetches its charts, overview table and summary via the place API. The
# place DCID is URL-encoded for safety; "/" is left intact.
dc_place_url <- function(place_dcid, base = dc_search_base()) {
  paste0(base, "/place/", utils::URLencode(place_dcid))
}

# Build the exact-data verification link for one variable DCID:
# "<base>/api/observations/series/all?entities=<place>&variables=<dcid>".
# This is the raw JSON series the Data Commons web UI itself fetches; the
# frontend sends exactly this shape (axios paramsSerializer arrayFormat:
# "repeat", entities:[placeDcid], variables:[statVarId]), verified against
# stat_var.js. Live-verified 2026-12-30:
#   * both params are mandatory — omitting either returns HTTP 400
#     ("must provide a `entities`/`variables` field"), so a link with an empty
#     entities value would be dead on arrival and must never be built;
#   * repeated entities params ARE honoured (verified with 1, 2 and 3 entities);
#   * comma-joining entities is NOT — it is treated as one literal place code
#     and returns an empty series;
#   * bare grouping DCIDs ("africa") and "Earth" both work as entity values.
# Returns NULL when the variable DCID is missing. When `place_dcids` is empty
# the link is still built, but with no entities param it would 400, so in that
# case the caller should use the statvar explorer link instead.
dc_series_api_url <- function(dcid, place_dcids = character(), base = dc_search_base()) {
  if (!length(dcid) || !nzchar(dcid)) return(NULL)
  entities <- place_dcids[!is.na(place_dcids) & nzchar(place_dcids)]
  if (!length(entities)) {
    # No place known: the API would reject the request (400), so fall back to
    # the explorer deep link, which resolves the variable on its own.
    return(dc_statvar_url(dcid, base))
  }
  paste0(base, "/api/observations/series/all?",
         paste(paste0("entities=", utils::URLencode(entities)), collapse = "&"),
         "&variables=", utils::URLencode(dcid))
}

# Merge two named character vectors into one named vector, keeping the FIRST
# value for each name. base::union() cannot be used here: when both arguments
# carry names it returns an UNNAMED vector, which silently turns every display
# name back into a DCID.
merge_names <- function(existing, new) {
  if (!length(new)) return(existing)
  if (!length(existing)) return(new)
  existing_names <- names(existing)
  if (is.null(existing_names)) existing_names <- rep("", length(existing))
  existing_names[is.na(existing_names)] <- ""
  keep <- !(names(new) %in% existing_names)
  c(existing, new[keep])
}

# Accumulated DCIDs -> human-readable display names, using the dcidNameMappings
# pairs harvested from search_indicators results. Falls back to the DCID itself.
dcid_display_names <- function(dcids, names_map) {
  map_names <- names(names_map)
  vapply(dcids, function(id) {
    idx <- match(id, map_names)
    if (is.na(idx) || !nzchar(names_map[[idx]])) id else names_map[[idx]]
  }, character(1))
}

# Build the payload of the "undata_chat_sources" custom message: one entry per
# variable DCID, each carrying its explorer link, its place link(s) and the
# exact-data API link. The client renders this as the "Sources" footer under the
# assistant bubble (www/chat_sources.js).
#
# Shape: list of list(dcid, label, url, places = list(dcid, label, url)).
# "places" is empty when no place DCID was seen in this turn's tool results.
# The API link is only built when at least one place is known, because the
# endpoint requires a non-empty entities param (see dc_series_api_url).
sources_message <- function(dcids, places, names_map = character(),
                           base = dc_search_base()) {
  if (!length(dcids)) return(list())
  dcid_labels <- dcid_display_names(dcids, names_map)
  place_labels <- dcid_display_names(places, names_map)
  place_entries <- lapply(seq_along(places), function(i) {
    list(dcid = places[[i]], label = place_labels[[i]],
         url = dc_place_url(places[[i]], base))
  })
  lapply(seq_along(dcids), function(i) {
    dcid <- dcids[[i]]
    place_dcids <- vapply(place_entries, function(p) p$dcid, character(1))
    list(dcid = dcid, label = dcid_labels[[i]], url = dc_statvar_url(dcid, base),
         places = place_entries,
         api_url = dc_series_api_url(dcid, place_dcids, base))
  })
}

# The tool response text of a ContentToolResult lives in its @value slot
# (see chat_content_to_markdown in fun/mcp_undata.R). Errors carry @error.
tool_result_text <- function(content) {
  if (!is.null(content@error)) return("")
  value <- content@value
  if (is.null(value)) "" else as.character(value)
}