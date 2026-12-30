# ==============================================================================
# panel_about.R — Indicators tab. Thin wrapper around the registry-driven
# overview built by indicators_overview_ui() (below), refreshed server-side.
# ==============================================================================

ind_note_style <- "font-size: 0.75rem; color: #666;"

# Status lines for one or more indicator ids, from the SQLite metadata table.
ind_status_lines <- function(ids, meta) {
  if (is.null(meta) || nrow(meta) == 0) return(NULL)
  rows <- meta[match(ids, meta$indicator_id), , drop = FALSE]
  rows <- rows[!is.na(rows$indicator_id), , drop = FALSE]
  if (nrow(rows) == 0) return(NULL)

  lapply(seq_len(nrow(rows)), function(i) {
    yrs <- if (!is.na(rows$year_min[i]) && !is.na(rows$year_max[i])) {
      sprintf("years available %d-%d", rows$year_min[i], rows$year_max[i])
    } else {
      "no data"
    }
    src <- if (is.na(rows$source[i])) "source unknown" else rows$source[i]
    upd <- if (is.na(rows$last_updated_at[i])) "never updated" else rows$last_updated_at[i]
    err <- identical(rows$last_status[i], "error")
    txt <- sprintf("%s — %s · %s · last updated on %s · %s", rows$label[i], src, yrs, upd,
                   if (err) "ERROR" else "ok")
    tags$li(txt, style = if (err) "color: #823a53;" else ind_note_style)
  })
}

# Expandable matrix: countries as rows, registry indicators as columns, each
# cell showing the available year interval shaded red (few) -> green (many).
# Totals per column (far right) and per row (bottom).
ind_country_table <- function(cov, meta = NULL) {
  if (is.null(cov) || nrow(cov) == 0) return(NULL)

  ids <- indicator_registry_ids()
  id2label <- if (!is.null(meta) && nrow(meta) > 0) {
    setNames(meta$label, meta$indicator_id)
  } else {
    setNames(ids, ids)
  }
  labels <- unname(id2label[ids])
  labels[is.na(labels)] <- ids[is.na(labels)]

  code2name <- setNames(names(country_list), country_list)
  country_names <- sort(unique(unname(code2name[cov$code])))
  code_order <- unname(country_list[country_names])

  # Cell lookup: "code<sep>indicator_id" -> row of cov
  cell_key <- paste(cov$code, cov$indicator_id, sep = "\r")
  cell_at <- function(code, ind) {
    i <- match(paste(code, ind, sep = "\r"), cell_key)
    if (is.na(i)) NULL else list(ymin = cov$year_min[i], ymax = cov$year_max[i],
                                 n = cov$n_years[i])
  }

  max_n <- max(cov$n_years)
  cell_style <- function(n) {
    # hue 0 (red) for few distinct years, 120 (green) for many; light pastel
    hue <- 120 * (n / max_n)
    sprintf("background-color: hsl(%.0f, 65%%, 88%%); text-align: center; white-space: nowrap; padding: 2px 6px;", hue)
  }

  head_cells <- tagList(
    tags$th("Country", style = "font-size: 0.65rem; font-weight: 700; padding: 4px 6px;"),
    lapply(labels, function(lbl) tags$th(lbl, style = "font-size: 0.65rem; font-weight: 600; padding: 4px 6px;")),
    tags$th("Total", style = "font-size: 0.65rem; font-weight: 700; text-align: center; padding: 4px 6px;")
  )

  body_rows <- lapply(seq_along(code_order), function(k) {
    code <- code_order[k]
    name <- country_names[k]
    cells <- lapply(ids, function(ind) {
      c <- cell_at(code, ind)
      if (is.null(c)) return(tags$td("", style = "padding: 2px 6px;"))
      txt <- if (c$ymin == c$ymax) as.character(c$ymin)
             else paste0(c$ymin, " \u2013 ", c$ymax)
      tags$td(txt, style = cell_style(c$n))
    })
    n_present <- sum(vapply(ids, function(ind) !is.null(cell_at(code, ind)), logical(1)))
    tags$tr(
      tags$td(name, style = "font-size: 0.65rem; font-weight: 600; padding: 2px 6px; white-space: nowrap;"),
      cells,
      tags$td(n_present, style = "font-size: 0.65rem; font-weight: 700; text-align: center; padding: 2px 6px;")
    )
  })

  col_totals <- lapply(ids, function(ind) {
    tags$td(length(unique(cov$code[cov$indicator_id == ind])),
            style = "font-size: 0.65rem; font-weight: 700; text-align: center; padding: 2px 6px;")
  })
  foot_row <- tags$tr(
    tags$td("Total", style = "font-size: 0.65rem; font-weight: 700; padding: 2px 6px;"),
    col_totals,
    tags$td(nrow(cov), style = "font-size: 0.65rem; font-weight: 700; text-align: center; padding: 2px 6px;")
  )

  tags$details(
    tags$summary("Country coverage matrix \u2014 years available per indicator",
                 style = "font-size: 0.8rem; cursor: pointer; margin: var(--spacing-lg) 0 0.5rem 0;"),
    tags$div(
      style = "overflow-x: auto;",
      tags$table(
        class = "table table-sm",
        style = "font-size: 0.65rem; border-collapse: collapse;",
        tags$thead(tags$tr(head_cells)),
        tags$tbody(body_rows),
        tags$tfoot(foot_row)
      )
    )
  )
}

# Full Indicators-tab content: summary line + section headers + description
# cards, each with per-indicator availability status lines.
indicators_overview_ui <- function(meta = NULL, cov = NULL) {
  if (is.null(meta)) meta <- tryCatch(read_metadata(), error = function(e) NULL)
  if (is.null(cov)) cov <- tryCatch(read_country_coverage(indicator_registry_ids()),
                                     error = function(e) NULL)

  if (is.null(meta) || nrow(meta) == 0) {
    return(tags$p("Database not populated yet. Run the update job.", style = ind_note_style))
  }

  last_ok <- meta$last_updated_at[!is.na(meta$last_updated_at)]
  overall <- if (length(last_ok)) max(last_ok) else "never"
  n_err <- sum(meta$last_status == "error", na.rm = TRUE)

  summary_line <- tags$p(
    sprintf("Data last updated: %s · %d indicator(s) · %d failed in the last update",
            overall, nrow(meta), n_err),
    style = ind_note_style
  )

  sections <- lapply(indicator_registry, function(section) {
    cards <- lapply(section$cards, function(card) {
      status <- ind_status_lines(card$ids, meta)
      tagList(
        div(
          class = "plot-card",
          div(class = "plot-card-header", card$title),
          div(class = "plot-card-body",
              lapply(card$paragraphs, function(para) {
                tags$p(lapply(para, function(seg) {
                  if (is.character(seg)) seg
                  else tags$a(seg$label, href = seg$href, target = "_blank")
                }))
              }),
              if (!is.null(status) && length(status) > 0)
                tags$ul(status)
          )
        ),
        hr()
      )
    })
    tagList(
      div(class = "section-header", section$section),
      hr(),
      cards
    )
  })

  tagList(summary_line, sections, ind_country_table(cov, meta))
}

panel_about <- nav_panel(
  title = "Indicators",
  icon = icon("circle-info"),

  uiOutput("indicators_overview")
)