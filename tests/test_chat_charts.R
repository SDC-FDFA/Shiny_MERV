library(ggplot2)

source("fun/mcp_undata.R")
source("fun/chat_charts.R")

expect_error <- function(expr) {
  result <- tryCatch({
    eval.parent(substitute(expr))
    NULL
  }, error = identity)
  stopifnot(inherits(result, "error"))
  invisible(result)
}

as_json <- function(x) {
  as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null"))
}

expect_chart_error <- function(result, pattern) {
  stopifnot(inherits(result, "ellmer::ContentToolResult"))
  stopifnot(!is.null(result@error))
  stopifnot(grepl(pattern, result@error, ignore.case = TRUE))
}

stopifnot(identical(chat_normalize_chart_type(NULL), "line"))
stopifnot(identical(chat_normalize_chart_type(character()), "line"))
stopifnot(identical(chat_normalize_chart_type(list()), "line"))
stopifnot(identical(chat_normalize_chart_type("column"), "bar"))
expect_error(chat_normalize_chart_type("pie"))
expect_error(chat_normalize_chart_type(NA_character_))

long_payload <- list(
  x = rep(2000:2001, 2),
  y = c(60, 61, 65, 66),
  series = rep(c("Namibia", "Botswana"), each = 2)
)
long_df <- chat_payload_to_df(as_json(long_payload))
stopifnot(nrow(long_df) == 4)
stopifnot(identical(long_df$x, rep(c(2000, 2001), 2)))
stopifnot(identical(long_df$y, c(60, 61, 65, 66)))
stopifnot(identical(long_df$series, rep(c("Namibia", "Botswana"), each = 2)))

documented_df <- chat_payload_to_df(as_json(list(
  columns = c("year", "value"),
  data = list(2000:2001, c(60, 61))
)))
stopifnot(identical(names(documented_df), c("x", "y")))
stopifnot(identical(documented_df$x, c(2000, 2001)))

column_long_df <- chat_payload_to_df(as_json(list(
  columns = c("x", "y", "series"),
  data = list(
    rep(2000:2001, 2),
    c(60, 61, 65, 66),
    rep(c("Namibia", "Botswana"), each = 2)
  )
)))
stopifnot(identical(column_long_df, long_df))

wide_df <- chat_payload_to_df(as_json(list(
  columns = c("year", "Namibia", "Botswana"),
  data = list(2000:2001, c(60, 61), c(65, 66))
)))
stopifnot(identical(wide_df, long_df))

alias_df <- chat_payload_to_df(as_json(list(
  columns = c("year", "value", "country"),
  data = list(
    rep(2000:2001, 2),
    c(60, 61, 65, 66),
    rep(c("Namibia", "Botswana"), each = 2)
  )
)))
stopifnot(identical(alias_df, long_df))

scalar_years <- 2000:2003
scalar_df <- chat_payload_to_df(as_json(list(
  x = scalar_years,
  y = seq_along(scalar_years),
  series = "Namibia"
)))
stopifnot(nrow(scalar_df) == 4)
stopifnot(all(scalar_df$series == "Namibia"))

row_major_df <- chat_payload_to_df(as_json(list(
  columns = c("Year", "Value", "Series"),
  data = lapply(seq_along(scalar_years), function(index) {
    list(scalar_years[index], index, "Namibia")
  })
)))
stopifnot(identical(row_major_df, scalar_df))

column_scalar_df <- chat_payload_to_df(as_json(list(
  columns = c("year", "value", "series"),
  data = list(scalar_years, seq_along(scalar_years), "Namibia")
)))
stopifnot(identical(column_scalar_df, scalar_df))

block_vector_df <- chat_payload_to_df(as_json(list(
  x = rep(2000:2001, 2),
  y = c(60, 61, 65, 66),
  series = c("Namibia", "Botswana")
)))
stopifnot(identical(block_vector_df, long_df))

cyclic_vector_df <- chat_payload_to_df(as_json(list(
  x = rep(2000:2001, each = 2),
  y = c(60, 65, 61, 66),
  series = c("Namibia", "Botswana")
)))
stopifnot(identical(cyclic_vector_df$series, rep(c("Namibia", "Botswana"), 2)))

column_vector_df <- chat_payload_to_df(as_json(list(
  columns = c("year", "value", "series"),
  data = list(rep(2000:2001, 2), c(60, 61, 65, 66), c("Namibia", "Botswana"))
)))
stopifnot(identical(column_vector_df, long_df))
expect_error(chat_payload_to_df(as_json(list(
  x = 2000:2003,
  y = 1:4,
  series = c("A", "B", "C")
))))

error <- expect_error(chat_payload_to_df("not json"))
stopifnot(grepl("Invalid chart JSON", conditionMessage(error)))
error <- expect_error(chat_payload_to_df(as_json(list(x = 2000:2001))))
stopifnot(grepl("x/year and y/value", conditionMessage(error)))
expect_error(chat_payload_to_df(as_json(list(x = 2000:2001, y = 60))))
expect_error(chat_payload_to_df(as_json(list(
  columns = c("x", "y", "series"),
  data = list(list(2000, 60), list(2001, 61, "Namibia"))
))))
expect_error(chat_payload_to_df(as_json(list(
  columns = c("year", "Namibia", "Botswana"),
  data = list(2000:2001, 60, c(65, 66))
))))
expect_error(chat_payload_to_df(as_json(list(x = 2000:2001, y = c("60", "unknown")))))
expect_error(chat_payload_to_df(as_json(list(x = list(), y = list()))))

bad_result <- render_chart("not json")
expect_chart_error(bad_result, "Invalid chart data")
stopifnot(isTRUE(bad_result@extra$recoverable))
stopifnot(!grepl("argument is of length zero", bad_result@error, fixed = TRUE))
expect_chart_error(render_chart(as_json(long_payload), chart_type = "pie"), "chart_type")

null_result <- render_chart(
  as_json(long_payload),
  chart_type = NULL,
  title = NULL,
  x_label = NULL,
  y_label = NULL,
  caption = NULL
)
stopifnot(inherits(null_result, "ellmer::ContentToolResult"))
stopifnot(is.null(null_result@error))
stopifnot(grepl("Rendered line chart with 4 data points", null_result@value))
stopifnot(grepl("no further tool call is needed", null_result@value, fixed = TRUE))
stopifnot(grepl("data:image/png;base64,", null_result@extra$display$html, fixed = TRUE))

wide_result <- render_chart(as_json(list(
  columns = c("year", "Namibia", "Botswana"),
  data = list(2000:2001, c(60, 61), c(65, 66))
)))
stopifnot(is.null(wide_result@error))

palette <- chat_palette(paste0("Country", 1:10))
stopifnot(length(palette) == 10)
stopifnot(identical(names(palette), paste0("Country", 1:10)))
stopifnot(identical(palette[[1]], palette[[9]]))
stopifnot(identical(palette[[2]], palette[[10]]))

labels <- chat_end_labels(wide_df)
stopifnot(nrow(labels) == 2)
stopifnot(all(labels$x == 2001))
stopifnot(identical(labels$label, c("Namibia: 61", "Botswana: 66")))

app_theme <- chat_chart_theme()
stopifnot(identical(app_theme$text$family, "arial"))
stopifnot(identical(app_theme$legend.position, "none"))
stopifnot(inherits(app_theme$axis.title.x, "element_blank"))
stopifnot(identical(as.numeric(app_theme$plot.margin), c(8, 30, 4, 10)))

for (chart_type in c("line", "bar", "scatter")) {
  p <- chat_build_ggplot(
    wide_df,
    chart_type = chart_type,
    title = "Life expectancy at birth",
    caption = "World Health Organization"
  )
  stopifnot(inherits(p, "ggplot"))
  stopifnot(identical(p$coordinates$clip, "off"))
  stopifnot(identical(p$labels$caption, "Source: World Health Organization"))
  invisible(ggplot_build(p))
}

p <- chat_build_ggplot(wide_df, title = "Life expectancy at birth")
png <- chat_render_png(p)
stopifnot(is.raw(png))
stopifnot(identical(as.integer(png[1:4]), c(137L, 80L, 78L, 71L)))

single_df <- chat_payload_to_df(as_json(list(x = 2000:2001, y = c(60, 61))))
single_plot <- chat_build_ggplot(single_df)
stopifnot(identical(single_plot$layers[[1]]$aes_params$colour, "#14afb8"))

stopifnot(grepl("unparseable JSON", chat_payload_summary("not json")))
cat("All chat chart regression tests passed\n")
