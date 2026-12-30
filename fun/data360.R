# World Bank Data360 API helper.
# The API caps each response at 1000 records and reports the total in `count`,
# so this follows the paging (skip / top) until every record has been read.
# Returns the list of records, or NULL on a non-200 response or when there are none.

data360_get_all <- function(database_id, indicator, countries, page_size = 1000) {
  endpoint <- "https://data360api.worldbank.org/data360/data"
  records <- list()
  skip <- 0

  repeat {
    resp <- request(endpoint) |>
      req_url_query(
        DATABASE_ID = database_id,
        INDICATOR   = indicator,
        REF_AREA    = countries,
        skip        = skip,
        top         = page_size,
        .multi      = "comma"
      ) |>
      req_error(is_error = \(resp) FALSE) |>
      req_perform()

    if (resp_status(resp) != 200) return(NULL)

    body <- resp_body_json(resp)
    page <- body$value
    if (length(page) == 0) break

    records <- c(records, page)
    skip <- skip + length(page)
    if (is.null(body$count) || skip >= body$count) break
  }

  if (length(records) == 0) return(NULL)
  records
}
