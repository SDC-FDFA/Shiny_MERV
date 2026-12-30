# ==============================================================================
# db.R — SQLite layer shared by the Shiny app and the update job (update_db.R)
#
# Paths are relative to the project root (the working directory of app.R and
# of update_db.R, which setwd() to the root before sourcing this file).
#
# Tables
#   indicators : one row per (indicator_id, code, year) with the value.
#                Written only by upsert: rows that disappear upstream are kept.
#   metadata   : one row per indicator with label, source, last update times,
#                row counts, year range, last status and last error.
# ==============================================================================

merv_db_path   <- "app/data/merv.db"
merv_log_path  <- "app/data/update_log.txt"
merv_first_year <- 2000L

# ---- connections -------------------------------------------------------------
db_connect <- function(path = merv_db_path, read_only = FALSE) {
  flags <- if (read_only) RSQLite::SQLITE_RO else RSQLite::SQLITE_RWC
  con <- DBI::dbConnect(RSQLite::SQLite(), path, flags = flags)
  # wait up to 5 s if another process holds a write lock
  DBI::dbGetQuery(con, "PRAGMA busy_timeout = 5000")
  con
}

# Creates the schema if needed. Enables WAL so the app can read while the
# update job writes. Replaces the empty draft schema from the earlier session.
db_init <- function(con) {
  DBI::dbGetQuery(con, "PRAGMA journal_mode = WAL")

  for (tbl in c("indicators", "metadata")) {
    if (DBI::dbExistsTable(con, tbl) &&
        !("indicator_id" %in% DBI::dbListFields(con, tbl))) {
      n <- DBI::dbGetQuery(con, sprintf("SELECT COUNT(*) AS n FROM %s", tbl))$n
      if (n > 0) stop(sprintf("Table '%s' has an old schema and is not empty; migrate it manually.", tbl))
      DBI::dbExecute(con, sprintf("DROP TABLE %s", tbl))
    }
  }

  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS indicators (
      indicator_id TEXT    NOT NULL,
      code         TEXT    NOT NULL,
      year         INTEGER NOT NULL,
      value        REAL    NOT NULL,
      updated_at   TEXT    NOT NULL,
      PRIMARY KEY (indicator_id, code, year)
    )")

  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS metadata (
      indicator_id     TEXT PRIMARY KEY,
      label            TEXT,
      source           TEXT,
      n_rows           INTEGER,
      year_min         INTEGER,
      year_max         INTEGER,
      last_updated_at  TEXT,   -- last successful fetch (even if nothing changed)
      last_changed_at  TEXT,   -- last time a value was inserted or changed
      last_attempt_at  TEXT,
      last_status      TEXT,   -- 'ok' or 'error'
      last_error       TEXT
    )")

  invisible(con)
}

# ---- app side: reads ---------------------------------------------------------
# Returns a data.frame with columns value, code, year (same shape as the
# fun/ API functions), filtered in SQL. Zero rows if nothing is stored.
read_indicator <- function(indicator_id, codes, years, path = merv_db_path) {
  empty <- data.frame(value = numeric(0), code = character(0), year = numeric(0))
  if (!file.exists(path) || length(codes) == 0 || length(years) == 0) return(empty)

  con <- db_connect(path, read_only = TRUE)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  sql <- sprintf(
    "SELECT value, code, year FROM indicators
      WHERE indicator_id = ? AND code IN (%s) AND year IN (%s)
      ORDER BY year, code",
    paste(rep("?", length(codes)), collapse = ","),
    paste(rep("?", length(years)), collapse = ",")
  )
  df <- DBI::dbGetQuery(con, sql, params = as.list(c(indicator_id, codes, as.integer(years))))
  if (nrow(df) == 0) return(empty)
  df$year <- as.numeric(df$year)
  df
}

# One row per (indicator_id, code) with the year range stored for that country.
read_country_coverage <- function(indicator_ids, path = merv_db_path) {
  empty <- data.frame(indicator_id = character(0), code = character(0),
                      year_min = integer(0), year_max = integer(0), n_years = integer(0))
  if (!file.exists(path) || length(indicator_ids) == 0) return(empty)

  con <- db_connect(path, read_only = TRUE)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  if (!DBI::dbExistsTable(con, "indicators")) return(empty)

  sql <- sprintf(
    "SELECT indicator_id, code, MIN(year) AS year_min, MAX(year) AS year_max,
            COUNT(DISTINCT year) AS n_years
       FROM indicators
       WHERE indicator_id IN (%s)
       GROUP BY indicator_id, code
       ORDER BY code",
    paste(rep("?", length(indicator_ids)), collapse = ",")
  )
  DBI::dbGetQuery(con, sql, params = as.list(indicator_ids))
}

read_metadata <- function(path = merv_db_path) {
  if (!file.exists(path)) return(NULL)
  con <- db_connect(path, read_only = TRUE)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  if (!DBI::dbExistsTable(con, "metadata")) return(NULL)
  DBI::dbGetQuery(con, "SELECT * FROM metadata ORDER BY indicator_id")
}

# ---- update side: writes -----------------------------------------------------
# Inserts new rows and overwrites changed ones. Never deletes.
# `rows` must have columns code (chr), year (int), value (num), already unique.
db_upsert_values <- function(con, indicator_id, rows, updated_at) {
  n <- nrow(rows)
  if (n == 0) return(0L)
  DBI::dbExecute(
    con,
    "INSERT INTO indicators (indicator_id, code, year, value, updated_at)
     VALUES (?, ?, ?, ?, ?)
     ON CONFLICT(indicator_id, code, year)
     DO UPDATE SET value = excluded.value, updated_at = excluded.updated_at",
    params = list(
      rep(indicator_id, n),
      as.character(rows$code),
      as.integer(rows$year),
      as.numeric(rows$value),
      rep(updated_at, n)
    )
  )
}

# Ensures a metadata row exists and refreshes its descriptive fields.
db_register_indicator <- function(con, indicator_id, label, source) {
  DBI::dbExecute(
    con,
    "INSERT INTO metadata (indicator_id, label, source) VALUES (?, ?, ?)
     ON CONFLICT(indicator_id) DO UPDATE SET label = excluded.label, source = excluded.source",
    params = list(indicator_id, label, source)
  )
}

# Updates selected metadata fields: db_update_meta(con, id, list(last_status = "ok"))
db_update_meta <- function(con, indicator_id, fields) {
  set_clause <- paste0(names(fields), " = ?", collapse = ", ")
  DBI::dbExecute(
    con,
    sprintf("UPDATE metadata SET %s WHERE indicator_id = ?", set_clause),
    params = c(unname(lapply(fields, function(v) if (length(v) == 0) NA else v)), list(indicator_id))
  )
}
