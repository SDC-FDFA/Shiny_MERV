CHAT_CHART_PALETTE <- c("#fa9da1", "#3b82f6", "#10b981", "#14afb8",
                        "#f59e0b", "#6366f1", "#ec4899", "#f97316")

chat_optional_string <- function(x, default = NULL, name = "argument") {
  if (is.null(x)) return(default)
  if (is.list(x)) x <- unlist(x, recursive = FALSE, use.names = FALSE)
  if (!length(x)) return(default)
  if (length(x) != 1 || is.na(x)) {
    stop("`", name, "` must be one string or null.", call. = FALSE)
  }
  value <- trimws(as.character(x))
  if (!nzchar(value)) return(default)
  value
}

chat_normalize_chart_type <- function(x) {
  value <- tolower(chat_optional_string(x, "line", "chart_type"))
  if (identical(value, "column")) value <- "bar"
  if (!value %in% c("line", "bar", "scatter")) {
    stop("`chart_type` must be 'line', 'bar'/'column', or 'scatter'.",
         call. = FALSE)
  }
  value
}

chat_column_values <- function(x, name) {
  if (is.null(x)) stop("`", name, "` is required.", call. = FALSE)
  if (is.list(x)) x <- unlist(x, recursive = FALSE, use.names = FALSE)
  if (!length(x)) stop("`", name, "` must not be empty.", call. = FALSE)
  as.character(x)
}

chat_first_payload <- function(payload, candidates) {
  for (name in candidates) {
    if (!is.null(payload[[name]])) return(payload[[name]])
  }
  NULL
}

chat_expand_series <- function(series, x) {
  n <- length(x)
  series_length <- length(series)
  if (series_length == 1) return(rep(series, n))
  if (series_length == n) return(series)
  if (!series_length || n %% series_length != 0) {
    stop("`series` must have one value per row, one shared name, or one name per balanced country block.",
         call. = FALSE)
  }

  x_numeric <- suppressWarnings(as.numeric(x))
  periods <- unique(x_numeric)
  block_size <- n / series_length
  if (anyNA(x_numeric) || length(periods) != block_size) {
    stop("`series` country vectors require a balanced year/country layout.",
         call. = FALSE)
  }
  if (identical(x_numeric, rep(periods, times = series_length))) {
    return(rep(series, each = block_size))
  }
  if (identical(x_numeric, rep(periods, each = series_length))) {
    return(rep(series, times = block_size))
  }
  stop("`series` country vectors are ambiguous; supply one series name per row.",
       call. = FALSE)
}

chat_validate_long_df <- function(df) {
  if (!is.data.frame(df) || !all(c("x", "y") %in% names(df))) {
    stop("Chart data must contain x/year and y/value columns.", call. = FALSE)
  }
  if (nrow(df) == 0) stop("Chart data contains no rows.", call. = FALSE)
  x <- suppressWarnings(as.numeric(as.character(df$x)))
  y <- suppressWarnings(as.numeric(as.character(df$y)))
  if (anyNA(x) || anyNA(y) || any(!is.finite(x)) || any(!is.finite(y))) {
    stop("Chart x/year and y/value columns must contain only finite numeric values.",
         call. = FALSE)
  }
  df$x <- x
  df$y <- y
  if (!is.null(df$series)) {
    series <- trimws(as.character(df$series))
    if (length(series) != nrow(df) || anyNA(series) || any(!nzchar(series))) {
      stop("`series` must contain one non-empty country/series name per row.",
           call. = FALSE)
    }
    df$series <- series
  }
  rownames(df) <- NULL
  df
}

chat_long_data <- function(x, y, series = NULL) {
  x <- chat_column_values(x, "x/year")
  y <- chat_column_values(y, "y/value")
  if (length(x) != length(y)) {
    stop("`x` and `y` must have the same length.", call. = FALSE)
  }
  df <- data.frame(x = x, y = y, stringsAsFactors = FALSE)
  if (!is.null(series)) {
    series <- chat_column_values(series, "series")
    df$series <- chat_expand_series(series, x)
  }
  chat_validate_long_df(df)
}

chat_normalize_columns <- function(df) {
  normalized <- tolower(trimws(names(df)))
  x_index <- which(normalized %in% c("x", "year", "date", "x_axis"))[1]
  y_index <- which(normalized %in% c("y", "value", "y_axis"))[1]
  series_index <- which(normalized %in% c(
    "series", "country", "country_name", "place", "place_name",
    "entity", "entity_name"
  ))[1]
  if (is.na(x_index)) {
    stop("Column-major data needs an 'x' or 'year' column.", call. = FALSE)
  }

  if (!is.na(y_index)) {
    if (ncol(df) == 2 && is.na(series_index)) {
      out <- data.frame(
        x = df[[x_index]],
        y = df[[y_index]],
        stringsAsFactors = FALSE
      )
    } else if (!is.na(series_index)) {
      out <- data.frame(
        x = df[[x_index]],
        y = df[[y_index]],
        series = as.character(df[[series_index]]),
        stringsAsFactors = FALSE
      )
    } else {
      stop("Ambiguous columns: use x/year, y/value, and optional series, or wide country columns.",
           call. = FALSE)
    }
    return(chat_validate_long_df(out))
  }

  if (!is.na(series_index)) {
    stop("Wide data cannot include a separate series column without y/value.",
         call. = FALSE)
  }
  value_indices <- setdiff(seq_along(df), x_index)
  if (!length(value_indices)) {
    stop("Wide data needs at least one country/value column.", call. = FALSE)
  }
  out <- do.call(rbind, lapply(value_indices, function(index) {
    data.frame(
      x = df[[x_index]],
      y = df[[index]],
      series = names(df)[index],
      stringsAsFactors = FALSE
    )
  }))
  chat_validate_long_df(out)
}

chat_columns_to_df <- function(columns, data) {
  cols <- chat_column_values(columns, "columns")
  if (anyDuplicated(cols)) stop("`columns` must have unique names.", call. = FALSE)
  if (!is.list(data)) data <- as.list(data)
  row_lengths <- vapply(data, length, integer(1))
  if (length(data) != length(cols)) {
    if (length(data) && all(row_lengths == length(cols))) {
      data <- lapply(seq_along(cols), function(index) {
        lapply(data, function(row) row[[index]])
      })
    } else {
      stop(sprintf(
        "`columns` has %d entries but `data` has %d. Use one array per column or per row.",
        length(cols), length(data)
      ), call. = FALSE)
    }
  }
  values <- lapply(seq_along(data), function(index) {
    chat_column_values(data[[index]], paste0("data column ", cols[index]))
  })
  lengths <- vapply(values, length, integer(1))
  target_rows <- max(lengths)
  series_columns <- which(tolower(trimws(cols)) %in% c(
    "series", "country", "country_name", "place", "place_name",
    "entity", "entity_name"
  ))
  x_column <- which(tolower(trimws(cols)) %in% c(
    "x", "year", "date", "x_axis"
  ))[1]
  for (index in series_columns) {
    if (lengths[index] != target_rows) {
      if (is.na(x_column)) {
        stop("Series vectors require an x/year column.", call. = FALSE)
      }
      values[[index]] <- chat_expand_series(
        values[[index]], values[[x_column]]
      )
    }
  }
  lengths <- vapply(values, length, integer(1))
  if (length(unique(lengths)) != 1) {
    stop("All chart data columns must have the same number of rows.", call. = FALSE)
  }
  df <- as.data.frame(values, stringsAsFactors = FALSE, check.names = FALSE)
  names(df) <- cols
  chat_normalize_columns(df)
}

chat_payload_to_df <- function(payload) {
  if (is.character(payload)) {
    if (length(payload) != 1 || is.na(payload) || !nzchar(payload)) {
      stop("`data` must be one JSON object string.", call. = FALSE)
    }
    payload <- tryCatch(
      jsonlite::fromJSON(payload, simplifyVector = FALSE),
      error = function(e) {
        stop("Invalid chart JSON: ", conditionMessage(e), call. = FALSE)
      }
    )
  }
  if (!is.list(payload)) {
    stop("`data` must be a JSON object or object string.", call. = FALSE)
  }

  if (!is.null(payload$columns) || !is.null(payload$data)) {
    if (is.null(payload$columns) || is.null(payload$data)) {
      stop("`columns` and `data` must be supplied together.", call. = FALSE)
    }
    return(chat_columns_to_df(payload$columns, payload$data))
  }

  x <- chat_first_payload(payload, c("x", "year", "x_axis"))
  y <- chat_first_payload(payload, c("y", "value", "y_axis"))
  series <- chat_first_payload(
    payload,
    c("series", "country", "country_name", "place", "place_name")
  )
  if (is.null(x) || is.null(y)) {
    stop("`data` must contain x/year and y/value arrays, or columns plus data.",
         call. = FALSE)
  }
  chat_long_data(x, y, series)
}

chat_palette <- function(series) {
  series <- unique(as.character(series))
  if (!length(series)) return(setNames(character(), character()))
  setNames(rep(CHAT_CHART_PALETTE, length.out = length(series)), series)
}

chat_chart_theme <- function(show_axis_titles = FALSE, show_legend = FALSE) {
  theme(
    panel.background = element_rect(fill = "white"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.major.y = element_line(color = "#f0f0f0", linewidth = 0.3),
    panel.grid.minor.y = element_blank(),
    axis.ticks = element_blank(),
    strip.background = element_rect(colour = "white", fill = "white"),
    axis.text.x = element_text(size = 9, family = "arial"),
    axis.text.y = element_text(size = 9, family = "arial"),
    axis.line.x = element_blank(),
    axis.line.y = element_blank(),
    axis.title.x = if (show_axis_titles) {
      element_text(size = 9, family = "arial", color = "#46596b")
    } else {
      element_blank()
    },
    axis.title.y = if (show_axis_titles) {
      element_text(size = 9, family = "arial", color = "#46596b")
    } else {
      element_blank()
    },
    text = element_text(size = 9, family = "arial"),
    strip.text = element_text(size = 10, face = "bold"),
    title = element_text(size = 9, family = "arial", face = "bold"),
    plot.caption = element_text(
      size = 8, family = "arial", face = "plain", color = "#888888",
      margin = margin(t = 4, r = 0, b = 0, l = 0)
    ),
    legend.position = if (show_legend) "bottom" else "none",
    legend.title = element_blank(),
    legend.box = element_blank(),
    plot.title = element_text(size = 11, family = "arial", face = "bold"),
    plot.subtitle = element_text(size = 8.5, family = "arial", color = "#666666"),
    plot.margin = margin(8, 30, 4, 10)
  )
}

chat_end_labels <- function(df) {
  if (is.null(df$series)) return(NULL)
  labels <- do.call(rbind, lapply(unique(df$series), function(series) {
    data <- df[df$series == series, , drop = FALSE]
    data[which.max(data$x), , drop = FALSE]
  }))
  labels$label <- paste0(labels$series, ": ", round(labels$y, 2))
  rownames(labels) <- NULL
  labels
}

chat_build_ggplot <- function(df, chart_type = "line", title = NULL,
                              x_label = NULL, y_label = NULL, caption = NULL) {
  chart_type <- chat_normalize_chart_type(chart_type)
  title <- chat_optional_string(title, NULL, "title")
  x_label <- chat_optional_string(x_label, NULL, "x_label")
  y_label <- chat_optional_string(y_label, NULL, "y_label")
  caption <- chat_optional_string(caption, NULL, "caption")
  df <- chat_validate_long_df(df)
  has_series <- !is.null(df$series)
  p <- ggplot(df, aes(x = .data$x, y = .data$y))

  if (chart_type == "bar") {
    if (has_series) {
      p <- p +
        aes(fill = .data$series, group = .data$series) +
        scale_fill_manual(values = chat_palette(df$series))
      p <- p + geom_col(width = 0.7, alpha = 0.7)
    } else {
      p <- p + geom_col(width = 0.7, alpha = 0.7, fill = "#14afb8")
    }
  } else {
    if (has_series) {
      p <- p +
        aes(color = .data$series, group = .data$series) +
        scale_color_manual(values = chat_palette(df$series))
    }
    if (chart_type == "line") {
      if (has_series) {
        p <- p +
          geom_line(linewidth = 0.8, alpha = 0.7) +
          geom_point(size = 2, alpha = 0.6)
      } else {
        p <- p +
          geom_line(linewidth = 0.8, alpha = 0.7, color = "#14afb8") +
          geom_point(size = 2, alpha = 0.6, color = "#14afb8")
      }
      labels <- chat_end_labels(df)
      if (!is.null(labels)) {
        p <- p + ggrepel::geom_text_repel(
          data = labels,
          aes(x = .data$x, y = .data$y, label = .data$label,
              color = .data$series),
          fontface = "bold",
          size = 9 / ggplot2::.pt,
          hjust = 0,
          nudge_x = 0.5,
          direction = "y",
          segment.color = "#cccccc",
          show.legend = FALSE
        )
      }
    } else {
      if (has_series) {
        p <- p + geom_point(size = 2, alpha = 0.6)
      } else {
        p <- p + geom_point(size = 2, alpha = 0.6, color = "#14afb8")
      }
    }
  }

  if (!is.null(title)) title <- stringr::str_wrap(title, width = 60)
  if (!is.null(caption) && !grepl("^Source:", caption, ignore.case = TRUE)) {
    caption <- paste0("Source: ", caption)
  }
  x_breaks <- min(8, max(2, length(unique(df$x))))

  p +
    labs(title = title, x = x_label, y = y_label, caption = caption) +
    scale_x_continuous(
      breaks = scales::breaks_pretty(n = x_breaks),
      limits = c(NA, max(df$x) + 2)
    ) +
    scale_y_continuous(
      expand = expansion(c(0.1, 0.1)),
      breaks = scales::breaks_pretty(n = 4),
      labels = scales::label_number(scale_cut = scales::cut_short_scale())
    ) +
    coord_cartesian(clip = "off") +
    chat_chart_theme(
      show_axis_titles = !is.null(x_label) || !is.null(y_label),
      show_legend = chart_type == "bar" && has_series
    )
}

chat_render_png <- function(p, width = 864, height = 288) {
  tmp <- tempfile(fileext = ".png")
  on.exit(unlink(tmp), add = TRUE)
  ggplot2::ggsave(
    tmp,
    plot = p,
    device = ragg::agg_png,
    width = width / 96,
    height = height / 96,
    dpi = 96,
    bg = "white"
  )
  readBin(tmp, what = "raw", n = file.info(tmp)$size)
}

chat_png_to_data_uri <- function(raw) {
  paste0("data:image/png;base64,", base64enc::base64encode(raw))
}

chat_argument_summary <- function(x) {
  if (is.null(x) || !length(x)) return(paste0(typeof(x), " length=0"))
  value <- paste(as.character(x), collapse = ",")
  paste0(typeof(x), " length=", length(x), " value=", substr(value, 1, 80))
}

chat_payload_summary <- function(payload) {
  tryCatch({
    if (is.character(payload) && length(payload) == 1 && !is.na(payload)) {
      parsed <- tryCatch(jsonlite::fromJSON(payload, simplifyVector = FALSE),
                         error = function(e) NULL)
      if (is.null(parsed)) return(paste0("unparseable JSON characters=", nchar(payload)))
      payload <- parsed
    }
    if (!is.list(payload)) return(paste0(typeof(payload), " length=", length(payload)))
    if (!is.null(payload$columns)) {
      columns <- paste(as.character(unlist(payload$columns)), collapse = ",")
      lengths <- if (is.list(payload$data)) {
        paste(vapply(payload$data, length, integer(1)), collapse = ",")
      } else {
        "unknown"
      }
      return(paste0("columns=", columns, "; column_lengths=", lengths))
    }
    lengths <- vapply(payload, length, integer(1))
    paste0("fields=", paste(names(payload), collapse = ","),
           "; lengths=", paste(lengths, collapse = ","))
  }, error = function(e) "unavailable")
}

chat_render_chart <- function(data, chart_type = "line", title = NULL,
                              x_label = NULL, y_label = NULL, caption = NULL) {
  chart_type <- chat_normalize_chart_type(chart_type)
  df <- tryCatch(
    chat_payload_to_df(data),
    error = function(e) {
      stop("Invalid chart data: ", conditionMessage(e), call. = FALSE)
    }
  )
  p <- tryCatch(
    chat_build_ggplot(df, chart_type, title, x_label, y_label, caption),
    error = function(e) {
      stop("Invalid chart specification: ", conditionMessage(e), call. = FALSE)
    }
  )
  png <- tryCatch(
    chat_render_png(p),
    error = function(e) {
      stop("Could not render chart PNG: ", conditionMessage(e), call. = FALSE)
    }
  )
  data_uri <- chat_png_to_data_uri(png)
  title <- chat_optional_string(title, "Chart", "title")
  img_tag <- htmltools::tags$img(
    src = data_uri,
    style = "max-width:100%; height:auto; border-radius:6px;",
    alt = title
  )
  ellmer::ContentToolResult(
    value = sprintf(
      "Rendered %s chart with %d data points. The image is already displayed; no further tool call is needed for this data. Do not create image links or URLs.",
      chart_type, nrow(df)
    ),
    extra = list(
      display = shinychat::tool_result_display(
        title = title,
        html = as.character(img_tag),
        open = TRUE,
        full_screen = TRUE
      )
    )
  )
}

render_chart <- ellmer::tool(
  function(data, chart_type = "line", title = NULL,
           x_label = NULL, y_label = NULL, caption = NULL) {
    started <- Sys.time()
    result <- tryCatch(
      chat_render_chart(data, chart_type, title, x_label, y_label, caption),
      error = identity
    )
    if (inherits(result, "error")) {
      chat_log_event(
        "chart_error",
        error = result,
        chart_type = chat_argument_summary(chart_type),
        data = chat_payload_summary(data)
      )
      return(ellmer::ContentToolResult(
        value = paste("Chart error:", conditionMessage(result)),
        error = conditionMessage(result),
        extra = list(recoverable = TRUE)
      ))
    }
    chat_log_event(
      "chart_rendered",
      result = result@value,
      duration_s = round(as.numeric(difftime(Sys.time(), started, units = "secs")), 2)
    )
    result
  },
  name = "render_chart",
  description = paste(
    "REQUIRED whenever the user asks for a chart, graph, plot, or visualization.",
    "Renders a static PNG shown to the user. Call this INSTEAD of drawing an ASCII chart.",
    "Do not call render_chart again for the same data; never invent image links or URLs.",
    "Use long format {x:[...], y:[...], series:[...]} with one series name per row,",
    "one shared name, or one name per balanced country block. Column-major and detectable row-major data are accepted:",
    "{columns:['year','value','series'], data:[[...],[...],[...]]}.",
    "Wide multi-country data is also accepted, for example",
    "{columns:['year','Namibia','Botswana'], data:[[2000,2001],[60,61],[65,66]]}.",
    "Never invent data points; only chart values present in earlier tool results.",
    "For app-consistent formatting, omit x_label and y_label and provide a source caption.",
    sep = "\n"
  ),
  arguments = list(
    data = ellmer::type_string(
      "JSON object string in long, column-major, or wide multi-country format.",
      required = TRUE
    ),
    chart_type = ellmer::type_string(
      "'line', 'bar'/'column', or 'scatter'. Null/empty defaults to 'line'.",
      required = FALSE
    ),
    title = ellmer::type_string("Chart title.", required = FALSE),
    x_label = ellmer::type_string("Optional x-axis title; omit for app-default formatting.", required = FALSE),
    y_label = ellmer::type_string("Optional y-axis title; omit for app-default formatting.", required = FALSE),
    caption = ellmer::type_string("Source/caption line.", required = FALSE)
  )
)
