# epi_config.R ------------------------------------------------------------
# Paths, Kobo source, colours. Environment variables (project .Renviron, see
# .Renviron.example) override the defaults.

epi_root <- function() normalizePath(Sys.getenv("EPI_PROJECT_ROOT", getwd()), winslash = "/", mustWork = FALSE)

epi_paths <- function(root = epi_root()) {
  list(
    root      = root,
    cache     = file.path(root, "app_data", "kobo_cache.rds"),   # prepared tables + refresh info
    downloads = file.path(root, "archive", "kobo_downloads"),    # last raw Kobo exports (kept 5)
    seed_xlsx = file.path(root, "data", "EPI_Kobo_Data.xlsx"),   # snapshot used until the first refresh
    historic  = file.path(root, "data", "Historic"),             # old files added to every load (R/epi_historic.R)
    historic_cache = file.path(root, "app_data", "historic_raw.rds"),
    geography = file.path(root, "reference", "geography", "afg_geography.rds"),
    template  = file.path(root, "reference", "epi_template.pptx"),
    decks     = file.path(root, "outputs", "presentations"),
    changelog = file.path(root, "CHANGELOG.md"),
    version   = file.path(root, "VERSION")
  )
}

epi_version <- function(root = epi_root()) {
  f <- file.path(root, "VERSION")
  if (file.exists(f)) trimws(readLines(f, warn = FALSE)[1]) else "0.0.0"
}

# Kobo export setting "EPI_BACKUP" of the Routine EPI checklist form. The form
# data is shared publicly, so no credentials are needed. KOBO_TOKEN (API token)
# is optional, for the case the sharing is switched off later.
epi_kobo_url <- function() {
  Sys.getenv("KOBO_EXPORT_URL",
             "https://eu.kobotoolbox.org/api/v2/assets/a5aJnksV6mK3Fgese2DPMy/export-settings/esKvGvapbsM4y4zohJ2AuRL/data.csv")
}

# Power BI "StartDate" parameter: visits before this date are not shown. Was
# 2025-01-01; 2020-01-01 since v0.3.0, 2019-01-01 since v0.4.0 so the historic
# files (data/Historic, from 2019) show.
epi_start_date <- function() as.Date(Sys.getenv("EPI_START_DATE", "2019-01-01"))

epi_keep_downloads <- 5L

# ---- Colours ----------------------------------------------------------------
# Yes / No = first two slots of a colour-blind-checked categorical palette.
# Coverage markers use the same palette in fixed order (colour follows marker).
epi_colors <- list(
  yes = "#2a78d6",
  no  = "#eb6834",
  series = c("#2a78d6", "#eb6834", "#1baf7a", "#eda100", "#e87ba4", "#008300", "#6250d6", "#e34948"),
  bar_single   = "#0072BC",
  covered      = "#86b6ef",
  not_covered  = "#FAFAFA",
  district_ln  = "#C8C8C8",
  province_ln  = "#9A9A9A",
  region_ln    = "#4D4D4D",
  region_label = "#0d366b",
  ink   = "#17324d",
  muted = "#64748b"
)

epi_font <- "Segoe UI"


# ---- Admin settings (v0.14.0, extended v0.15.0) -------------------------------
# Saved from the Admin page in app_data/admin_settings.rds. Each setting falls back
# to an environment variable (.Renviron / Connect Cloud variables), then a default.
# On Connect Cloud the saved file is lost on restart / redeploy: set the variables
# there to keep a choice.
epi_access_modes <- c(admin = "Administrators only (hidden from the public)", public = "Everyone (public)")
epi_data_access_modes <- epi_access_modes   # v0.14.0 name
# Tabs whose visibility the administrator controls: label, env variable, default
epi_managed_tabs <- list(
  data = list(label = "Data (raw records)", env = "EPI_DATA_ACCESS", default = "admin"),
  ppt  = list(label = "PowerPoint",         env = "EPI_PPT_ACCESS",  default = "public"),
  help = list(label = "Help",               env = "EPI_HELP_ACCESS", default = "public"))
epi_admin_settings_file <- function(root = epi_root()) Sys.getenv("EPI_ADMIN_SETTINGS", file.path(root, "app_data", "admin_settings.rds"))
epi_admin_settings <- function(root = epi_root()) {
  f <- epi_admin_settings_file(root)
  s <- if (file.exists(f)) tryCatch(readRDS(f), error = function(e) list()) else list()
  if (!is.list(s)) s <- list()
  s
}
# Value of a settings variable. R's .Renviron keeps everything after "=", so a
# trailing "# comment" or quotes would become part of the value: strip them
# (v0.16.0 fix: "EPI_HELP_ACCESS=admin   # Help page" was read as invalid -> default).
# Only for these settings, never for ADMIN_PASSWORD.
.epi_env <- function(name, default = "") {
  v <- sub("\\s+#.*$", "", Sys.getenv(name, ""))
  v <- gsub("^\\s+|\\s+$", "", v)
  v <- gsub("^[\"']|[\"']$", "", v)
  if (nzchar(v)) v else default
}
epi_tab_access <- function(tab, root = epi_root(), s = epi_admin_settings(root)) {
  def <- epi_managed_tabs[[tab]]
  v <- s[[paste0("access_", tab)]] %||% if (tab == "data") s$data_access else NULL   # v0.14.0 key
  if (length(v) == 1 && v %in% names(epi_access_modes)) return(v)
  e <- tolower(.epi_env(def$env))
  if (e %in% names(epi_access_modes)) e else def$default
}
epi_data_access <- function(root = epi_root()) epi_tab_access("data", root)
.epi_num_setting <- function(v, env, default, lo, hi) {
  x <- suppressWarnings(as.numeric(v %||% .epi_env(env)))
  if (length(x) != 1 || is.na(x) || x < lo || x > hi) default else x
}
# Data older than this many days is flagged on the Admin page
epi_stale_days <- function(root = epi_root(), s = epi_admin_settings(root)) .epi_num_setting(s$stale_days, "EPI_STALE_DAYS", 7, 1, 365)
# Automatic update from Kobo (v0.17.0): when someone opens the app and the last Kobo download is
# older than this many hours, the app downloads the export again in the background. 0 = off.
epi_auto_refresh_hours <- function(root = epi_root(), s = epi_admin_settings(root)) .epi_num_setting(s$auto_refresh_hours, "EPI_AUTO_REFRESH_HOURS", 48, 0, 720)
# Administrator signed out after this many idle minutes
epi_idle_minutes <- function(root = epi_root(), s = epi_admin_settings(root)) .epi_num_setting(s$idle_minutes, "EPI_ADMIN_IDLE_MIN", 30, 5, 480)
# "Did you know?" knowledge tips (v0.16.0, replaces the v0.15.0 announcement banner):
# on / off and how many tips to show (1-6). Setting > EPI_TIPS (on / off) and EPI_TIPS_N > on, 4.
epi_tips_settings <- function(root = epi_root(), s = epi_admin_settings(root)) {
  on <- s$tips_on
  if (!is.logical(on) || length(on) != 1 || is.na(on)) on <- !tolower(.epi_env("EPI_TIPS", "on")) %in% c("off", "false", "0", "no")
  list(on = on, n = .epi_num_setting(s$tips_n, "EPI_TIPS_N", 4, 1, 6))
}
# The tips: app_data/epi_tips.csv (v0.16.1; was data/) (id, category, tip, source, active). Only active rows with text are used.
epi_tips_file <- function(root = epi_root()) Sys.getenv("EPI_TIPS_FILE", file.path(root, "app_data", "epi_tips.csv"))
epi_read_tips <- function(root = epi_root()) {
  empty <- data.frame(id = character(), category = character(), tip = character(), source = character(), stringsAsFactors = FALSE)
  f <- epi_tips_file(root)
  if (!file.exists(f)) return(empty)
  x <- tryCatch(utils::read.csv(f, stringsAsFactors = FALSE, colClasses = "character", encoding = "UTF-8"), error = function(e) NULL)
  if (is.null(x) || !all(c("category", "tip") %in% names(x))) return(empty)
  if (!"id" %in% names(x)) x$id <- as.character(seq_len(nrow(x)))
  if (!"source" %in% names(x)) x$source <- ""
  act <- if ("active" %in% names(x)) !toupper(trimws(x$active)) %in% c("FALSE", "F", "0", "NO", "N") else TRUE
  x <- x[act & nzchar(trimws(x$tip)), c("id", "category", "tip", "source"), drop = FALSE]
  rownames(x) <- NULL
  x
}
epi_set_admin_setting <- function(name, value, root = epi_root()) {
  s <- epi_admin_settings(root); s[[name]] <- value; s$changed <- Sys.time()
  f <- epi_admin_settings_file(root); dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(f, ".tmp"); saveRDS(s, tmp)
  if (!file.rename(tmp, f)) { file.copy(tmp, f, overwrite = TRUE); unlink(tmp) }   # rename fails on Windows if f exists
  invisible(s)
}

# ---- Activity log (v0.15.0) ----------------------------------------------------
# app_data/activity_log.csv: time, event, detail, session (first 8 characters of
# the Shiny session token - no IP address or name). Kept to the last 5000 rows.
# Lost on Connect Cloud restart / redeploy like the other app_data files.
epi_activity_file <- function(root = epi_root()) Sys.getenv("EPI_ACTIVITY_LOG", file.path(root, "app_data", "activity_log.csv"))   # override: tests
epi_log_activity <- function(event, detail = "", session_id = "", root = epi_root()) {
  f <- epi_activity_file(root); dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  row <- data.frame(time = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), event = event,
                    detail = gsub("[\r\n]+", " ", as.character(detail)), session = substr(session_id, 1, 8))
  tryCatch({
    utils::write.table(row, f, sep = ",", row.names = FALSE, col.names = !file.exists(f), append = file.exists(f), qmethod = "double")
    if (file.size(f) > 600000) { x <- utils::read.csv(f, stringsAsFactors = FALSE); utils::write.csv(utils::tail(x, 5000), f, row.names = FALSE) }
  }, error = function(e) message("activity log not written: ", conditionMessage(e)))
  invisible(row)
}
epi_read_activity <- function(root = epi_root(), n = 200) {
  f <- epi_activity_file(root)
  if (!file.exists(f)) return(data.frame(time = character(), event = character(), detail = character(), session = character()))
  x <- tryCatch(utils::read.csv(f, stringsAsFactors = FALSE, colClasses = "character"), error = function(e) NULL)
  if (is.null(x)) return(data.frame(time = character(), event = character(), detail = character(), session = character()))
  x <- x[rev(seq_len(nrow(x))), , drop = FALSE]
  utils::head(x, n)
}
