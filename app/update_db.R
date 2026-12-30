#!/usr/bin/env Rscript
# ==============================================================================
# update_db.R — refresh of the MERV database (run by cron, independent of the app)
#
# Fetches the 16 active indicators from their upstream sources for every country
# in country_list and for years 2000 .. current year. Stores them in
# app/data/merv.db (see app/db.R for the schema).
#   - Insert new rows, overwrite changed values, never delete.
#   - A failed or empty indicator keeps its stored rows; the error is written to
#     metadata and to the log, and the other indicators still run.
#
# Run manually:  Rscript app/update_db.R
# Cron (Linux, Sundays 03:00):
#   0 3 * * 0 cd /path/to/Shiny_MERV && Rscript app/update_db.R >> app/data/cron.out 2>&1
#
# Outputs:  app/data/merv.db            (tables: indicators, metadata)
#           app/data/update_log.txt     (one line per indicator per run)
#           app/data/update.lock/       (present only while a run is active)
# Exit status: 0 all indicators ok, 1 at least one failed, 2 another run active.
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(httr2)
  library(DBI)
  library(RSQLite)
  library(jsonlite)
})

# ---- locate project root and load shared code --------------------------------
script_root <- function() {
  file_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  start <- if (length(file_arg)) {
    dirname(normalizePath(sub("^--file=", "", file_arg[1]), mustWork = TRUE))
  } else {
    getwd()
  }
  if (basename(start) == "app") dirname(start) else start
}

setwd(script_root())
source("app/db.R")      # merv_db_path, merv_log_path, DB helpers
source("functions.R")   # country_list and the fun/ API functions

lock_dir <- "app/data/update.lock"

# ---- indicator registry (16 active indicators) --------------------------------
# id:     key used in the database and in the app
# fetch:  function(codes, years) returning a data.frame with code, year, value
indicator_specs <- list(
  list(id = "fsi", label = "Fragile States Index", source = "Fund for Peace (GitHub copy of rawdata/FSI.csv)",
       fetch = function(codes, years) get_a_1_fs_index(codes, years)),
  list(id = "political_stability", label = "Political Stability Index", source = "World Bank WGI (Data360 WB_WGI / GOV_WGI_PV)",
       fetch = function(codes, years) get_wb_stability_data(codes, years)),
  list(id = "electoral_democracy", label = "Electoral Democracy Index", source = "V-Dem via OWID (electoral-democracy-index)",
       fetch = function(codes, years) get_owid_electoral_data(codes, years)),
  list(id = "civil_liberties", label = "Political civil liberties index", source = "V-Dem via OWID (political-civil-liberties-index)",
       fetch = function(codes, years) get_owid_a_3_civil_lib_data(codes, years)),
  list(id = "rule_of_law", label = "Rule of Law Index", source = "V-Dem via OWID (rule-of-law-index)",
       fetch = function(codes, years) get_owid_a_4_rol_data(codes, years)),
  list(id = "gdp_growth", label = "GDP growth", source = "World Bank WDI (Data360 WB_WDI / WB_WDI_NY_GDP_MKTP_KD_ZG)",
       fetch = function(codes, years) get_wb_b_1_gdp_growth(codes, years)),
  list(id = "income_class", label = "Income classification (GNI per capita)", source = "World Bank WDI (Data360 WB_WDI / WBI_NY_GNP_PCAP_CD)",
       fetch = function(codes, years) get_wb_b_1_gni_pc(codes, years)),
  list(id = "hdi", label = "Human Development Index", source = "UNDP HDR via OWID (human-development-index)",
       fetch = function(codes, years) get_owid_b_2_hdi_data(codes, years)),
  list(id = "gender_ineq", label = "Gender Inequality Index", source = "UNDP HDR via OWID (gender-inequality-index)",
       fetch = function(codes, years) get_owid_b_2_gender_ineq_data(codes, years)),
  list(id = "climate_change", label = "INFORM Climate Change", source = "World Bank Data360 IMF_CDIR / IMF_CDIR_ECFRMR",
       fetch = function(codes, years) get_wb_b_3_climate_change(codes, years)),
  list(id = "risk_index", label = "INFORM Risk Index", source = "Data360 DRMKC_INFORM / INFORM_OVRL",
       fetch = function(codes, years) get_wb_c_1_risk_index(codes, years)),
  list(id = "cpi", label = "Corruption Perceptions Index", source = "Transparency International via OWID (ti-corruption-perception-index)",
       fetch = function(codes, years) get_c_2_cpi(codes, years)),
  list(id = "fog_freedom_house", label = "Functioning of Government (Freedom House)", source = "Freedom House via QoG (GitHub copy of rawdata/qog_std_ts_jan26.csv)",
       fetch = function(codes, years) get_fhfgi_c_2_data(codes, years)),
  list(id = "oda_gni", label = "ODA / GNI", source = "World Bank WDI (Data360 WB_WDI / WB_WDI_DT_ODA_ODAT_GN_ZS)",
       fetch = function(codes, years) get_wb_c_3_oda_gni(codes, years)),
  list(id = "ccsi", label = "Core Civil Society Index", source = "V-Dem Data360 VDEM_CORE / VDEM_CORE_V2XCS_CCSI",
       fetch = function(codes, years) get_wb_c_4_ccsi(codes, years)),
  list(id = "bready_dispute_resolution", label = "B-READY Dispute Resolution", source = "World Bank B-READY (Data360 WB_WDI / WB_WDI_IC_BRE_DR_OS)",
       fetch = function(codes, years) get_wb_c_4_bready_resolution(codes, years))
)

# ---- logging and locking ------------------------------------------------------
run_timestamp <- function() format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")

log_line <- function(...) {
  msg <- paste0("[", run_timestamp(), "] ", ...)
  cat(msg, "\n", file = merv_log_path, append = TRUE, sep = "")
  cat(msg, "\n", sep = "")
}

# Atomic lock via dir.create. A lock older than max_age_hours is treated as stale.
acquire_lock <- function(path, max_age_hours = 24) {
  if (dir.exists(path)) {
    age_h <- as.numeric(difftime(Sys.time(), file.info(path)$mtime, units = "hours"))
    if (age_h < max_age_hours) return(FALSE)
    unlink(path, recursive = TRUE)
  }
  dir.create(path)
}

# ---- data preparation and change detection -----------------------------------
# Validates a fetch result and reduces it to unique (code, year, value) rows.
prepare_rows <- function(df, codes, years) {
  if (!is.data.frame(df) || nrow(df) == 0) stop("no data returned")
  missing_cols <- setdiff(c("code", "year", "value"), names(df))
  if (length(missing_cols) > 0) stop("missing columns: ", paste(missing_cols, collapse = ", "))

  rows <- data.frame(
    code  = as.character(df$code),
    year  = as.integer(round(as.numeric(df$year))),
    value = suppressWarnings(as.numeric(df$value)),
    stringsAsFactors = FALSE
  )
  n_in <- nrow(rows)

  keep <- !is.na(rows$value) & !is.na(rows$year) &
    rows$year >= merv_first_year & rows$year %in% years & rows$code %in% codes
  rows <- rows[keep, , drop = FALSE]
  n_filtered <- n_in - nrow(rows)

  dup <- duplicated(rows[c("code", "year")])
  n_dup <- sum(dup)
  rows <- rows[!dup, , drop = FALSE]

  if (nrow(rows) == 0) stop(sprintf("no usable rows after filtering (%d returned)", n_in))
  list(rows = rows, filtered = n_filtered, duplicates = n_dup)
}

# Compares incoming rows with stored rows. Only new and changed rows are written.
diff_rows <- function(stored, incoming) {
  stored$year <- as.integer(stored$year)
  m <- merge(incoming, stored, by = c("code", "year"), all.x = TRUE, suffixes = c("", "_stored"))
  is_new     <- is.na(m$value_stored)
  is_changed <- !is_new & abs(m$value - m$value_stored) > 1e-9
  list(
    write     = m[is_new | is_changed, c("code", "year", "value"), drop = FALSE],
    new       = sum(is_new),
    changed   = sum(is_changed),
    unchanged = sum(!is_new & !is_changed)
  )
}

# ---- per-indicator update -----------------------------------------------------
# Returns list(ok = TRUE/FALSE). Never deletes stored rows.
update_indicator <- function(con, spec, codes, years) {
  now <- run_timestamp()
  db_register_indicator(con, spec$id, spec$label, spec$source)
  db_update_meta(con, spec$id, list(last_attempt_at = now))

  fail <- function(msg) {
    db_update_meta(con, spec$id, list(last_status = "error", last_error = msg))
    kept <- DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM indicators WHERE indicator_id = ?",
                            params = list(spec$id))$n
    log_line(spec$id, " ERROR: ", msg, " (kept ", kept, " stored rows)")
    list(ok = FALSE)
  }

  fetched <- tryCatch(spec$fetch(codes, years), error = function(e) e)
  if (inherits(fetched, "error")) return(fail(conditionMessage(fetched)))

  prep <- tryCatch(prepare_rows(fetched, codes, years), error = function(e) e)
  if (inherits(prep, "error")) return(fail(conditionMessage(prep)))

  stored <- DBI::dbGetQuery(con, "SELECT code, year, value FROM indicators WHERE indicator_id = ?",
                            params = list(spec$id))
  d <- diff_rows(stored, prep$rows)

  DBI::dbBegin(con)
  result <- tryCatch({
    db_upsert_values(con, spec$id, d$write, now)
    st <- DBI::dbGetQuery(con,
      "SELECT COUNT(*) AS n, MIN(year) AS y0, MAX(year) AS y1 FROM indicators WHERE indicator_id = ?",
      params = list(spec$id))
    fields <- list(last_updated_at = now, last_status = "ok", last_error = NA,
                   n_rows = st$n, year_min = st$y0, year_max = st$y1)
    if (d$new + d$changed > 0) fields$last_changed_at <- now
    db_update_meta(con, spec$id, fields)
    DBI::dbCommit(con)
    NULL
  }, error = function(e) {
    DBI::dbRollback(con)
    e
  })
  if (inherits(result, "error")) return(fail(conditionMessage(result)))

  n_stored <- DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM indicators WHERE indicator_id = ?",
                              params = list(spec$id))$n
  log_line(sprintf(
    "%s OK new=%d changed=%d unchanged=%d | filtered=%d duplicates=%d | stored=%d",
    spec$id, d$new, d$changed, d$unchanged, prep$filtered, prep$duplicates, n_stored
  ))
  list(ok = TRUE)
}

# ---- main ---------------------------------------------------------------------
main <- function() {
  dir.create(dirname(merv_log_path), recursive = TRUE, showWarnings = FALSE)

  if (!acquire_lock(lock_dir)) {
    log_line("Another update is running (", lock_dir, "). Exiting.")
    return(2L)
  }
  on.exit(unlink(lock_dir, recursive = TRUE), add = TRUE)

  codes <- unname(country_list)
  years <- seq.int(merv_first_year, as.integer(format(Sys.Date(), "%Y")))

  con <- db_connect(merv_db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  db_init(con)

  log_line(sprintf("=== RUN start: %d indicators, %d countries, years %d-%d",
                   length(indicator_specs), length(codes), min(years), max(years)))

  results <- lapply(indicator_specs, update_indicator, con = con, codes = codes, years = years)
  n_failed <- sum(!vapply(results, function(r) r$ok, logical(1)))

  log_line(sprintf("=== RUN end: %d ok, %d failed",
                   length(results) - n_failed, n_failed))
  if (n_failed > 0L) 1L else 0L
}

if (!interactive()) {
  quit(status = main(), save = "no")
} else {
  main()
}
