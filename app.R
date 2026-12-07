# Routine EPI Supportive Supervision dashboard -------------------------------
# Live replacement of the Power BI report "Routine_EPI_Dashboard": data comes
# straight from KoboToolbox (export EPI_BACKUP) when "Refresh from Kobo" is
# pressed. Three pages (Health center, Session, Community) + PowerPoint export.
# Look and feel copied from PAKAFG_Surveillance / AFP_ZeroDose (www/app.css,
# WHO logo, page banners, content cards). Launch with source("RUN_WEB_APP.R").

library(shiny)
library(bslib)
library(DT)

epi_app_root <- normalizePath(Sys.getenv("EPI_PROJECT_ROOT", getwd()), winslash = "/")
if (file.exists(file.path(epi_app_root, ".Renviron"))) readRenviron(file.path(epi_app_root, ".Renviron"))
source(file.path(epi_app_root, "R", "epi_load.R"))
epi_source_all(epi_app_root)
app_version <- epi_version(epi_app_root)

# ---- UI helpers (same pattern as PAKAFG_Surveillance / AFP_ZeroDose) ---------------
page_banner <- function(title, subtitle, ...) {
  tags$div(class = "page-banner", tags$div(tags$h2(title), tags$p(subtitle)),
           tags$div(class = "epi-banner-actions", ...))
}

content_card <- function(title, subtitle = NULL, ...) {
  tags$div(class = "content-card", tags$h3(title),
           if (!is.null(subtitle)) tags$p(class = "card-subtitle", subtitle), ...)
}

metric_static <- function(label, value, note = NULL, color = NULL) {
  tags$div(class = "metric-card",
           tags$div(class = "metric-label", label),
           tags$div(class = "metric-value", style = if (!is.null(color)) paste0("color:", color), value),
           if (!is.null(note)) tags$div(class = "metric-note", note))
}

metric_grid <- function(...) tags$div(class = "epi-metric-grid", ...)

app_theme <- bs_theme(
  version = 5, bootswatch = "flatly",
  primary = "#0072BC", secondary = "#64748B", success = "#2E8540", danger = "#D71920", warning = "#F3A712",
  base_font = font_collection("Aptos", "Segoe UI", "Arial", "sans-serif")
)

asset_cache_bust <- function(relative_path) {
  f <- file.path(epi_app_root, "www", relative_path)
  paste0(relative_path, "?v=", if (file.exists(f)) as.integer(file.info(f)$mtime) else as.integer(Sys.time()))
}

# One card per Yes/No indicator: bars by region/province + overall donut
indicator_card <- function(prefix, def) {
  id <- paste0(prefix, "_", def$key)
  column(6, content_card(def$title, NULL,
    fluidRow(
      column(8, plotly::plotlyOutput(paste0(id, "_bar"), height = "270px")),
      column(4, plotly::plotlyOutput(paste0(id, "_donut"), height = "230px"))
    )))
}

indicator_grid <- function(prefix, defs) {
  cards <- lapply(seq_len(nrow(defs)), function(i) indicator_card(prefix, defs[i, ]))
  tagList(lapply(split(cards, ceiling(seq_along(cards) / 2)), function(r) do.call(fluidRow, r)))
}

ppt_button <- function(id, label = "Export this page to PowerPoint") {
  downloadButton(id, label, class = "btn-light btn-sm epi-ppt-btn", icon = icon("file-powerpoint"))
}

filter_bar <- tags$div(
  class = "epi-filter-bar",
  tags$div(class = "epi-filters",
    selectizeInput("f_region", "Region", choices = NULL, multiple = TRUE, width = "210px",
                   options = list(placeholder = "All regions", plugins = list("remove_button"))),
    selectizeInput("f_province", "Province", choices = NULL, multiple = TRUE, width = "210px",
                   options = list(placeholder = "All provinces", plugins = list("remove_button"))),
    selectizeInput("f_year", "Year", choices = NULL, multiple = TRUE, width = "150px",
                   options = list(placeholder = "All years", plugins = list("remove_button"))),
    selectizeInput("f_month", "Month", choices = month.name, multiple = TRUE, width = "210px",
                   options = list(placeholder = "All months", plugins = list("remove_button"))),
    tags$div(title = "Auto = by region, or by province when one region or any province is selected",
             selectInput("f_geo", "Bars by", width = "130px",
                         choices = c("Auto" = "Auto", "Region" = "Region", "Province" = "Province"))),
    actionButton("f_reset", "Reset", icon = icon("rotate-left"), class = "btn-outline-secondary btn-sm epi-reset")
  ),
  tags$div(class = "epi-data-status", uiOutput("data_status")),
  uiOutput("hist_note", class = "epi-hist-note")
)

dashboard_page <- function(prefix, title, subtitle, map_title, map_subtitle, defs) {
  tags$div(class = "app-shell",
    page_banner(title, subtitle, ppt_button(paste0("ppt_", prefix))),
    uiOutput(paste0(prefix, "_metrics")),
    fluidRow(
      column(7, content_card(map_title, map_subtitle,
                             plotOutput(paste0(prefix, "_map"), height = "470px"),
                             uiOutput(paste0(prefix, "_map_note")))),
      column(5, content_card("Total visits", "By region, or by province when one region is selected.",
                             DTOutput(paste0(prefix, "_visits"))))
    ),
    indicator_grid(prefix, defs)
  )
}

# Data tab (raw records + Excel download + Kobo refresh). Not part of the static page: the server
# inserts it after "Community" only when the user may see raw data (v0.14.0, Admin > Data access).
data_tab_ui <- tabPanel("Data", value = "data", icon = icon("table"),
  tags$div(class = "app-shell",
    page_banner("Data", "The records behind the dashboards, with the filters above applied.",
                downloadButton("data_xlsx", "Download filtered data (Excel)", class = "btn-light btn-sm")),
    content_card("Kobo data source", NULL,
      uiOutput("data_admin_controls"),
      tags$p(class = "epi-note", "Downloads the latest EPI_BACKUP export (about a minute). All pages update",
             " when it finishes. Only an administrator can refresh the data. The app also updates itself when",
             " a visitor opens it and the last download is older than the limit set on the Admin page (default 48 hours).")),
    content_card("Records", NULL,
      radioButtons("data_page", NULL, choices = setNames(names(epi_pages), epi_pages), inline = TRUE),
      DTOutput("data_tbl"))))

# PowerPoint and Help tabs: inserted by the server for users allowed to see them (v0.15.0, Admin > Page visibility).
ppt_tab_ui <- tabPanel("PowerPoint", value = "ppt", icon = icon("file-powerpoint"),
      tags$div(class = "app-shell",
        page_banner("Export to PowerPoint", "Dashboard deck (A) and the EPI supervision deck (B). Copies are saved in outputs/presentations/."),
        uiOutput("ppt_scope"),
        fluidRow(
          column(6, content_card("A. Meer Ali deck", "The three dashboard pages, slide by slide (PEI template).",
            checkboxGroupInput("ppt_pages", "Dashboards to include", choices = setNames(names(epi_pages), epi_pages),
                               selected = names(epi_pages)),
            downloadButton("ppt_all", "Build dashboard deck", class = "btn-primary", icon = icon("file-powerpoint")),
            tags$hr(),
            tags$ul(
            tags$li("Title slide with the filters and the data date."),
            tags$li("Per dashboard: a divider, the coverage map (300 dpi picture) with visits by region / province."),
            tags$li("Health center and Session: two indicators per slide - native PowerPoint 100% stacked charts by",
                    " region / province (right-click > Edit Data) plus the overall share - and a summary table."),
            tags$li("Community: overall coverage by year, coverage by region / province, coverage table, reasons",
                    " children were not vaccinated."),
            tags$li("No speaker notes.")))),
          column(6, content_card("B. Naveed Saeed EPI deck",
                                 "One deck: findings, provincial map grids, trends, actions; short technical annex last.",
            selectInput("ppt_ref_month", "Report month", choices = NULL, width = "220px"),
            tags$p(class = "epi-note", "Uses the Region / Province filters only. Period = the report month and January",
                   " to the report month of that year; the Year and Month filters do not apply."),
            downloadButton("ppt_review", "Build EPI deck", class = "btn-primary", icon = icon("file-powerpoint")),
            tags$hr(),
            tags$p(class = "epi-note", "One deck built from the slide list below; slide numbers and 'see slide /",
                   " annex' references follow it. Takes about a minute (many maps)."),
            DTOutput("ppt_manifest")))
        )))

help_tab_ui <- tabPanel("Help", value = "help", icon = icon("circle-question"),
      tags$div(class = "app-shell",
        page_banner("How to use", "Where the data comes from and what each page shows."),
        content_card("Data", NULL, tags$ul(
          tags$li(tags$b("Refresh from Kobo"), " downloads the EPI_BACKUP export of the Routine EPI checklist form",
                  " straight from KoboToolbox (about a minute). This control requires the administrator password;",
                  " public visitors have read-only access."),
          tags$li(tags$b("Automatic update:"), " when someone opens the app and the last Kobo download is more than 48",
                  " hours old (Admin setting), the app shows \"Updating data from Kobo\", downloads the export in the",
                  " background and updates every open page when it is done. Visitors after that use the same data",
                  " until it is 48 hours old again."),
          tags$li(tags$b("Data tab"), " (record table and Excel download of the raw records): shown to administrators",
                  " only, unless an administrator makes it public (Admin > Page visibility). The PowerPoint and Help",
                  " pages can be hidden from the public the same way."),
          tags$li("The last download is kept in app_data/kobo_cache.rds, so the app opens instantly next time;",
                  " the last 5 raw exports are kept in archive/kobo_downloads/."),
          tags$li(tags$b("Historic data:"), " the files in data/Historic are added to the Kobo data; rows already",
                  " in Kobo (same _id) are skipped. Their Source column says 'Historic (file)', and a note under the",
                  " filters shows when a selection includes them. Coverage: East region Jan 2020 - Dec 2023 (Excel",
                  " dashboard 2022-2023); all regions Oct 2023 (sessions) and Jan 2024 (health centers, community)",
                  " from the 2023 Power BI file; Kobo from Jul 2024. The old checklists did not have every question:",
                  " for 2020-2023 the Session page has only tally sheet, immunization cards and the two messages;",
                  " Oct 2023 sessions have all but the two messages. A new file dropped in data/Historic is picked",
                  " up when the app restarts."),
          tags$li("Visits before ", format(epi_start_date(), "%d %b %Y"), " are not shown (same as the Power BI",
                  " StartDate parameter; change EPI_START_DATE in .Renviron)."))),
        content_card("Definitions", NULL, tags$ul(
          tags$li("Yes/No indicators: % = Yes / (Yes + No) among checklists of that type; blank answers are not counted."),
          tags$li("Map: a district is supervised / assessed when it has at least one visit in the selection",
                  " (joined on District Code)."),
          tags$li("Community coverage: sum of vaccinated children / sum of children 12-23 months checked."),
          tags$li("Bars and tables are by region, or by province when one region or any province is selected (change with 'Bars by')."))),
        page_banner("Versions & Changelog", paste0("Current version ", app_version, ".")),
        content_card("Changelog", NULL, uiOutput("help_changelog"))))

# ---- UI ---------------------------------------------------------------------------
ui <- tagList(
  tags$head(
    tags$link(rel = "icon", type = "image/svg+xml", href = asset_cache_bust("who-logo.svg")),
    tags$link(rel = "stylesheet", type = "text/css", href = asset_cache_bust("app.css")),
    tags$style(HTML("
      .epi-metric-grid {display:grid; grid-template-columns:repeat(auto-fit, minmax(170px, 1fr)); gap:14px; margin-bottom:18px}
      .epi-filter-bar {display:flex; flex-wrap:wrap; justify-content:space-between; align-items:flex-end; gap:12px;
                       background:#fff; border-bottom:1px solid var(--line); padding:10px 24px 2px 24px;
                       box-shadow:0 1px 6px rgba(13,53,82,.06); position:sticky; top:0; z-index:1000}
      .epi-filters {display:flex; flex-wrap:wrap; gap:10px; align-items:flex-end}
      .epi-filters .form-group {margin-bottom:8px}
      .epi-filters .selectize-input {min-height:34px; padding:5px 8px}
      .epi-filters .form-group label {font-size:12px; font-weight:600; color:var(--muted); margin-bottom:2px}
      .epi-reset {margin-bottom:10px}
      .epi-data-status {display:flex; align-items:center; gap:10px; margin-bottom:10px; font-size:13px; color:var(--muted)}
      .epi-data-status .status-live {color:var(--who-green); font-weight:600}
      .epi-data-status .status-snapshot {color:#B9770E; font-weight:600}
      .epi-hist-note {flex-basis:100%; font-size:12px; color:#8a5a00}
      .epi-hist-note:not(:empty) {background:#fff7e6; border:1px solid #f3d9a4; border-radius:6px; padding:4px 10px;
                                  margin:0 0 8px 0}
      .epi-banner-actions {display:flex; gap:8px; align-items:center}
      .epi-tips {background:#f3f8fd; border-bottom:1px solid #d6e6f5; padding:8px 24px 10px 24px}
      .epi-tips-head {display:flex; align-items:center; gap:10px; margin-bottom:6px; font-size:13px; font-weight:700; color:#0d3552}
      .epi-tips-head .btn {padding:1px 8px; font-size:12px}
      .epi-tips-head .epi-tips-actions {margin-left:auto; display:flex; gap:6px}
      .epi-tips-grid {display:grid; grid-template-columns:repeat(auto-fit, minmax(230px, 1fr)); gap:10px}
      .epi-tip {background:#fff; border:1px solid #d6e6f5; border-left:4px solid var(--who-blue, #0093D5); border-radius:6px;
                padding:6px 10px; font-size:12.5px; line-height:1.35; color:#17324d}
      .epi-tip-cat {display:block; font-size:10.5px; font-weight:700; text-transform:uppercase; letter-spacing:.04em; color:#0072BC; margin-bottom:2px}
      .epi-tip-src {display:block; font-size:10.5px; color:#64748b; margin-top:3px}
      .epi-stale {color:#B45309; font-weight:600}
      .page-banner {display:flex; justify-content:space-between; align-items:center; gap:16px; flex-wrap:wrap}
      .content-card .plotly {margin-bottom:0}
      .epi-note {font-size:12px; color:var(--muted); margin-top:4px}
      .epi-subhead {font-size:16px; font-weight:700; color:var(--ink); margin:14px 0 2px 0}
      .epi-section {font-size:20px; font-weight:700; color:var(--who-blue-dark); margin:22px 0 10px 2px}
      @media (max-width: 768px) {.epi-filter-bar {position:static; padding:8px 16px} .epi-filters .form-group {min-width:140px}}
    ")),
    tags$script(HTML("
      $(document).on('click', '#refresh', function() {
        var b = $(this); if (b.prop('disabled')) return;
        b.data('label', b.html()); b.prop('disabled', true).html('Downloading from Kobo...');
      });
      $(document).on('shiny:connected', function() {
        Shiny.addCustomMessageHandler('epi-refresh-done', function(x) {
          var b = $('#refresh'); b.prop('disabled', false); if (b.data('label')) b.html(b.data('label'));
        });
        // v0.15.0: PowerPoint page hidden by the administrator = hide the per-page export buttons too
        Shiny.addCustomMessageHandler('epi-ppt-buttons', function(show) {
          $('#epi-ppt-css').remove();
          if (!show) $('head').append('<style id=\"epi-ppt-css\">.epi-ppt-btn{display:none !important}</style>');
        });
      });
      // v0.15.0: user activity for the administrator idle sign-out (at most one message every 30 s)
      var epiLastPing = 0;
      $(document).on('mousemove keydown click scroll touchstart', function() {
        var now = Date.now();
        if (window.Shiny && Shiny.setInputValue && now - epiLastPing > 30000) { epiLastPing = now; Shiny.setInputValue('epi_activity', now); }
      });
    ")),
    tags$title("Routine EPI Dashboard")
  ),

  navbarPage(
    title = tags$span(class = "navbar-brand-content",
                      tags$img(src = asset_cache_bust("who-logo-white.png"), alt = "WHO logo", class = "navbar-who-logo"),
                      tags$span(class = "navbar-brand-sep", "|"), "ROUTINE EPI",
                      tags$span(class = "navbar-menu-version", paste0("v", app_version))),
    id = "main_nav", theme = app_theme, collapsible = TRUE, windowTitle = "Routine EPI Dashboard",
    selected = if (Sys.getenv("EPI_START_TAB", "home") %in% names(epi_managed_tabs)) "home" else Sys.getenv("EPI_START_TAB", "home"),
    header = tagList(uiOutput("tips_panel"), filter_bar),

    tabPanel("Home", value = "home", icon = icon("house"),
      tags$div(class = "app-shell",
        page_banner("Routine EPI Supervision - Summary",
                    "All three checklists together: how many were submitted, where and when."),
        content_card(textOutput("home_last_title", inline = TRUE),
                     "Last complete month, for the region / province filters (year and month filters do not apply here).",
                     uiOutput("home_last_metrics"),
                     tags$h4(class = "epi-subhead", "Reporting compliance by region"),
                     tags$p(class = "card-subtitle", "Provinces with at least one checklist of that type in the month, out of",
                            " the provinces in the region (denominator, from the boundary file; 34 for all Afghanistan)."),
                     DTOutput("home_last_compliance")),
        tags$h3(class = "epi-section", textOutput("home_period_title", inline = TRUE)),
        uiOutput("home_metrics"),
        content_card("Checklists submitted per month", "Stacked by checklist type (month of the visit date).",
                     plotly::plotlyOutput("home_month", height = "330px")),
        fluidRow(
          column(5, content_card("Reporting compliance by month",
                                 "Provinces with at least one checklist of that type / provinces in the selected regions (34 for all Afghanistan).",
                                 plotly::plotlyOutput("home_comp_trend", height = "360px"))),
          column(7, content_card("Compliance: checklists by province and month",
                                 "Red = no checklist that month; amber = fewer than 5.",
                                 radioButtons("comp_pages", NULL, inline = TRUE,
                                              choices = c("All checklists" = "all", setNames(names(epi_pages), epi_pages))),
                                 DTOutput("home_comp_grid")))),
        # v0.16.0: region rows, or province rows when one region / some provinces are selected
        content_card(textOutput("home_rm_title", inline = TRUE),
                     textOutput("home_rm_sub", inline = TRUE),
                     radioButtons("home_pages", NULL, inline = TRUE,
                                  choices = c("All checklists" = "all", setNames(names(epi_pages), epi_pages))),
                     DTOutput("home_region_month")),
        fluidRow(
          column(6, content_card(textOutput("home_rt_title", inline = TRUE), NULL, DTOutput("home_region_type"))),
          column(6, content_card(textOutput("home_rl_title", inline = TRUE), textOutput("home_rl_sub", inline = TRUE),
                                 plotly::plotlyOutput("home_region_lines", height = "360px"))))
      )),

    tabPanel("Health center", value = "health", icon = icon("hospital"),
      dashboard_page("h", "Supportive Supervision (Health center)",
                     "Health-center checklist: micro-plan, outreach, cold chain, training and supervision.",
                     "Districts supervised", "Light blue = at least one health-center visit in the selection.",
                     epi_health_indicators)),

    tabPanel("Session", value = "session", icon = icon("syringe"),
      dashboard_page("s", "Supportive Supervision (Session)",
                     "Session checklist: referrals, vaccine handling, safe injection, recording and messages.",
                     "Districts assessed", "Light blue = at least one session visit in the selection.",
                     epi_session_indicators)),

    tabPanel("Community", value = "community", icon = icon("people-roof"),
      tags$div(class = "app-shell",
        page_banner("Coverage Assessments (Community)",
                    "Children 12-23 months checked in the community: share vaccinated by marker.",
                    ppt_button("ppt_c")),
        uiOutput("c_metrics"),
        fluidRow(
          column(5, content_card("Districts assessed", "Light blue = at least one community assessment in the selection.",
                                 plotOutput("c_map", height = "430px"), uiOutput("c_map_note"))),
          column(7, content_card("Overall coverage by marker",
                                 "Years side by side when more than one year is selected. The markers chosen here apply to every chart on this page and to the PowerPoint.",
                                 selectizeInput("c_markers", NULL, choices = epi_markers$label, selected = epi_default_markers,
                                                multiple = TRUE, width = "100%",
                                                options = list(maxItems = 8, plugins = list("remove_button"))),
                                 plotly::plotlyOutput("c_overall", height = "360px")))
        ),
        content_card(textOutput("c_geo_title", inline = TRUE), "Coverage = vaccinated / children 12-23 months checked.",
                     plotly::plotlyOutput("c_geo", height = "400px")),
        fluidRow(
          column(6, content_card("Why children have not been vaccinated",
                                 "Share of community visits that recorded each reason (several can be ticked).",
                                 plotly::plotlyOutput("c_reasons", height = "360px"))),
          column(6, content_card("Coverage table", NULL, DTOutput("c_table"))))
      )),

    # v0.14.0: the Data tab is not in the page by default; the server inserts it only for users
    # allowed to see the raw records (Admin page setting) - see data_tab_ui below.

    tabPanel("Admin", value = "admin", icon = icon("user-shield"),
      tags$div(class = "app-shell",
        page_banner("Administration", "Manage administrative access and protected data operations."),
        uiOutput("admin_page")))
  )
)

# ---- Server -----------------------------------------------------------------------
server <- function(input, output, session) {
  paths <- epi_paths(epi_app_root)
  rv <- reactiveValues(data = epi_load_data(paths))
  tables <- reactive(rv$data[c("health", "session", "community")])
  is_admin <- reactiveVal(FALSE)

  # ---- Admin settings (v0.14.0, extended v0.15.0) ----
  # Re-read every few seconds, so a change on the Admin page reaches every open session.
  settings_file <- epi_admin_settings_file(epi_app_root)
  settings <- reactivePoll(3000, session,
                           checkFunc = function() if (file.exists(settings_file)) file.mtime(settings_file) else "none",
                           valueFunc = function() epi_admin_settings(epi_app_root))
  sid <- session$token %||% ""
  log_event <- function(event, detail = "") epi_log_activity(event, detail, sid, epi_app_root)
  tab_access <- function(tab) epi_tab_access(tab, epi_app_root, settings())
  tab_allowed <- function(tab) identical(tab_access(tab), "public") || isTRUE(is_admin())
  data_access <- reactive(tab_access("data"))
  data_allowed <- reactive(tab_allowed("data"))
  ppt_allowed <- reactive(tab_allowed("ppt"))

  # Managed tabs (Data, PowerPoint, Help) are not in the static page: the server inserts each one
  # for users allowed to see it and removes it again when access is withdrawn.
  tab_ui <- list(data = data_tab_ui, ppt = ppt_tab_ui, help = help_tab_ui)
  tab_place <- list(data = c("community", "after"), ppt = c("admin", "before"), help = c("admin", "after"))
  tab_in <- reactiveValues(data = FALSE, ppt = FALSE, help = FALSE)
  start_tab <- Sys.getenv("EPI_START_TAB")
  lapply(names(epi_managed_tabs), function(tab) observe({
    want <- tab_allowed(tab)
    has <- isolate(tab_in[[tab]])
    if (want && !has) {
      ok <- tryCatch({ insertTab("main_nav", tab_ui[[tab]], target = tab_place[[tab]][1], position = tab_place[[tab]][2]); TRUE },
                     error = function(e) { message(tab, " tab not inserted: ", conditionMessage(e)); FALSE })   # test sessions cannot insert tabs
      tab_in[[tab]] <- TRUE
      if (ok && identical(start_tab, tab)) { start_tab <<- ""; updateNavbarPage(session, "main_nav", selected = tab) }
    } else if (!want && has) {
      if (identical(isolate(input$main_nav), tab)) updateNavbarPage(session, "main_nav", selected = "home")
      tryCatch(removeTab("main_nav", tab), error = function(e) NULL)
      tab_in[[tab]] <- FALSE
    }
  }))
  # PowerPoint hidden = the per-page "Export this page to PowerPoint" buttons are hidden as well
  observe(session$sendCustomMessage("epi-ppt-buttons", isTRUE(ppt_allowed())))

  # ---- "Did you know?" knowledge tips (v0.16.0, replaces the announcement banner) ----
  # A random set of tips from app_data/epi_tips.csv for each visit (page load); "More tips" draws others.
  tips_all <- epi_read_tips(epi_app_root)
  tips_cfg <- reactive(epi_tips_settings(epi_app_root, settings()))
  tips_pick <- function(n, avoid = character()) {
    if (!nrow(tips_all)) return(tips_all[0, ])
    pool <- which(!tips_all$id %in% avoid); if (length(pool) < n) pool <- seq_len(nrow(tips_all))
    tips_all[pool[sample.int(length(pool), min(n, length(pool)))], , drop = FALSE]
  }
  tips_now <- reactiveVal(tips_pick(4))
  tips_hidden <- reactiveVal(FALSE)
  observeEvent(tips_cfg()$n, if (nrow(tips_now()) != tips_cfg()$n) tips_now(tips_pick(tips_cfg()$n)))
  observeEvent(input$tips_more, tips_now(tips_pick(tips_cfg()$n, avoid = tips_now()$id)))
  observeEvent(input$tips_hide, tips_hidden(TRUE))
  output$tips_panel <- renderUI({
    cfg <- tips_cfg(); x <- tips_now()
    if (!cfg$on || tips_hidden() || !nrow(x)) return(NULL)
    tags$div(class = "epi-tips",
      tags$div(class = "epi-tips-head", icon("lightbulb"), "Did you know?",
        tags$div(class = "epi-tips-actions",
          actionButton("tips_more", "More tips", icon = icon("shuffle"), class = "btn-outline-primary btn-sm"),
          actionButton("tips_hide", NULL, icon = icon("xmark"), class = "btn-outline-secondary btn-sm", title = "Hide tips for this visit"))),
      tags$div(class = "epi-tips-grid", lapply(seq_len(nrow(x)), function(i) tags$div(class = "epi-tip",
        tags$span(class = "epi-tip-cat", x$category[i]), x$tip[i],
        if (nzchar(x$source[i])) tags$span(class = "epi-tip-src", "Source: ", x$source[i])))))
  })

  # ---- Sign-in, sign-out, attempt limit (v0.14.0), idle sign-out (v0.15.0) ----
  login_fail <- reactiveVal(0L)
  login_locked_until <- reactiveVal(as.POSIXct(NA))
  last_activity <- reactiveVal(Sys.time())
  observeEvent(input$epi_activity, last_activity(Sys.time()))
  admin_sign_out <- function(reason) {
    if (isTRUE(isolate(is_admin()))) log_event("Sign-out", reason)
    is_admin(FALSE)
  }
  observe({
    req(isTRUE(is_admin()))
    invalidateLater(30000)
    lim <- epi_idle_minutes(epi_app_root, settings())
    idle <- as.numeric(difftime(Sys.time(), last_activity(), units = "mins"))
    if (idle >= lim) {
      admin_sign_out(sprintf("automatic, %s minutes without activity", lim))
      showNotification(sprintf("Administrator signed out after %s minutes without activity.", lim), type = "warning", duration = NULL)
    }
  })
  session$onSessionEnded(function() if (isTRUE(isolate(is_admin()))) epi_log_activity("Sign-out", "browser closed", sid, epi_app_root))

  output$data_admin_controls <- renderUI({
    if (is_admin()) {
      tags$div(class = "d-flex flex-wrap align-items-center gap-3",
        actionButton("refresh", "Refresh from Kobo", icon = icon("cloud-arrow-down"), class = "btn-primary"),
        uiOutput("refresh_info"),
        tags$span(class = "text-success", icon("shield-halved"), "Administrator"),
        actionButton("admin_logout", "Sign out", class = "btn-outline-secondary btn-sm"))
    } else {
      tags$div(class = "d-flex flex-wrap align-items-center gap-3",
        tags$span(class = "epi-note", "Public access is read-only."),
        actionButton("admin_login", "Administrator sign in", icon = icon("lock"),
                     class = "btn-outline-secondary btn-sm"))
    }
  })

  hosted <- nzchar(Sys.getenv("CONNECT_CONTENT_GUID", unset = "")) || nzchar(Sys.getenv("RSCONNECT_CONTENT_GUID", unset = ""))
  cloud_note <- function(vars) if (hosted) tags$p(class = "epi-note",
    "Connect Cloud: settings saved here are lost when the app restarts or is redeployed. To keep them, set ",
    tags$code(vars), " under Application Settings > Variables.")

  output$admin_page <- renderUI({
    configured <- nzchar(Sys.getenv("ADMIN_PASSWORD", unset = ""))
    admin <- isTRUE(is_admin())
    s <- settings()
    role <- if (admin) "Administrator" else "Public user"
    acc <- vapply(names(epi_managed_tabs), function(t) epi_tab_access(t, epi_app_root, s), character(1))
    hidden <- names(acc)[acc == "admin"]
    tagList(
      metric_grid(
        metric_static("Current role", role, if (admin) "Protected controls enabled" else "Read-only access",
                      if (admin) "#2E8540" else "#64748B"),
        metric_static("Admin password", if (configured) "Configured" else "Not configured",
                      "Connect Cloud secret: ADMIN_PASSWORD", if (configured) "#2E8540" else "#D71920"),
        metric_static("Data tab (raw records)", if (acc[["data"]] == "public") "Public" else "Hidden from public",
                      if (acc[["data"]] == "public") "Everyone can view and download records" else "Administrators only",
                      if (acc[["data"]] == "public") "#B45309" else "#2E8540"),
        metric_static("Pages hidden from public", if (length(hidden)) length(hidden) else "None",
                      if (length(hidden)) paste(vapply(epi_managed_tabs[hidden], `[[`, "", "label"), collapse = ", ") else "All pages public")),
      content_card("Access management", "Lightweight access model for this public application.",
        tags$div(class = "d-flex flex-wrap align-items-center gap-2",
          if (admin) {
            tagList(actionButton("admin_open_data", "Open data management", icon = icon("database"), class = "btn-primary"),
                    actionButton("admin_logout_page", "Sign out", icon = icon("right-from-bracket"), class = "btn-outline-secondary"))
          } else {
            actionButton("admin_login_page", "Administrator sign in", icon = icon("lock"), class = "btn-primary")
          }),
        tags$hr(),
        tags$ul(
          tags$li(tags$b("Public user:"), " the dashboards, plus the pages the administrator leaves public (Data, PowerPoint, Help)."),
          tags$li(tags$b("Administrator:"), " every page, the settings below and refresh from Kobo. Sign-in locks for 10 minutes",
                  " after 5 wrong passwords; automatic sign-out after ", epi_idle_minutes(epi_app_root, s), " minutes without activity."),
          tags$li("Named accounts, invitations, and per-user regional access require authenticated private hosting and are not enabled."))),
      if (admin) content_card("Data status", "What the app is showing now (this session).", uiOutput("admin_data_status")),
      if (admin) content_card("Page visibility", "Who can open each page. Hidden pages are removed from the menu for the public.",
        tags$div(class = "d-flex flex-wrap gap-4",
          lapply(names(epi_managed_tabs), function(t) tags$div(
            radioButtons(paste0("admin_access_", t), epi_managed_tabs[[t]]$label,
                         choices = setNames(names(epi_access_modes), epi_access_modes), selected = acc[[t]])))),
        actionButton("admin_save_access", "Save page visibility", icon = icon("floppy-disk"), class = "btn-primary"),
        tags$p(class = "epi-note", style = "margin-top:10px",
               "Data hidden = the server also refuses the record table and the Excel download, even if requested directly.",
               " PowerPoint hidden = the PowerPoint page and the 'Export this page to PowerPoint' buttons are hidden and the",
               " deck downloads are refused. Applies to every open session within a few seconds."),
        cloud_note("EPI_DATA_ACCESS, EPI_PPT_ACCESS, EPI_HELP_ACCESS (admin / public)")),
      if (admin) {
        tc <- epi_tips_settings(epi_app_root, s)
        cats <- sort(table(tips_all$category), decreasing = TRUE)
        content_card("Knowledge tips (\"Did you know?\")",
                     "Short facts on EPI, vaccines and vaccination shown under the menu on every page; a new random set at every visit.",
          tags$div(class = "d-flex flex-wrap gap-4 align-items-end",
            checkboxInput("admin_tips_on", "Show the tips", value = tc$on),
            numericInput("admin_tips_n", "Tips shown at a time", value = tc$n, min = 1, max = 6, step = 1, width = "200px")),
          tags$div(class = "d-flex gap-2", style = "margin-bottom:8px",
            actionButton("admin_save_tips", "Save", icon = icon("floppy-disk"), class = "btn-primary"),
            downloadButton("admin_tips_csv", "Download the tips (CSV)", class = "btn-outline-secondary")),
          tags$p(class = "epi-note", sprintf("%s active tips in %s categories: %s.", nrow(tips_all), length(cats),
                                             paste(sprintf("%s %s", names(cats), as.integer(cats)), collapse = ", "))),
          tags$p(class = "epi-note", "To add, edit or switch off a tip, edit app_data/epi_tips.csv (columns id, category, tip, source,",
                 " active = TRUE / FALSE) and redeploy; the app reads it when a visitor opens it. Tips are shown as plain text."),
          cloud_note("EPI_TIPS (on / off), EPI_TIPS_N (1-6)"))
      },
      if (admin) content_card("Session and data settings", NULL,
        tags$div(class = "d-flex flex-wrap gap-4 align-items-end",
          numericInput("admin_idle_min", "Sign administrators out after (minutes without activity)",
                       value = epi_idle_minutes(epi_app_root, s), min = 5, max = 480, step = 5, width = "320px"),
          numericInput("admin_stale_days", "Flag the data as old after (days since the last Kobo download)",
                       value = epi_stale_days(epi_app_root, s), min = 1, max = 365, step = 1, width = "320px"),
          numericInput("admin_auto_hours", "Update from Kobo automatically when a visitor opens the app and the last download is older than (hours, 0 = off)",
                       value = epi_auto_refresh_hours(epi_app_root, s), min = 0, max = 720, step = 1, width = "420px")),
        actionButton("admin_save_other", "Save settings", icon = icon("floppy-disk"), class = "btn-primary"),
        cloud_note("EPI_ADMIN_IDLE_MIN (5-480), EPI_STALE_DAYS (1-365), EPI_AUTO_REFRESH_HOURS (0-720)")),
      if (admin) content_card("Activity log", "Latest 200 events: sign-in / sign-out, refreshes, downloads and setting changes.",
        tags$div(class = "d-flex gap-2", style = "margin-bottom:8px",
          actionButton("admin_log_reload", "Reload", icon = icon("rotate"), class = "btn-outline-secondary btn-sm"),
          downloadButton("admin_log_csv", "Download full log (CSV)", class = "btn-outline-secondary btn-sm")),
        DTOutput("admin_log"),
        tags$p(class = "epi-note", "Session = first 8 characters of the browser session id (no names or IP addresses are stored).",
               if (hosted) " On Connect Cloud the log starts again after a restart or redeploy.")),
      if (admin) content_card("Change administrator password", NULL,
        if (hosted) {
          tags$p(class = "epi-note", "For Connect Cloud, change ADMIN_PASSWORD under Application Settings > Variables,",
                 " then restart the application. Runtime password-file changes are not persistent in the cloud.")
        } else {
          tagList(
            passwordInput("admin_current_password", "Current password", width = "360px"),
            passwordInput("admin_new_password", "New password", width = "360px"),
            passwordInput("admin_confirm_password", "Confirm new password", width = "360px"),
            tags$p(class = "epi-note", "Use at least 12 characters. Allowed: letters, numbers, and ! @ % _ + . , : = -"),
            actionButton("admin_change_password", "Change password", icon = icon("key"), class = "btn-primary"))
        })
    )
  })

  # ---- Data status (v0.15.0, administrators) ----
  output$admin_data_status <- renderUI({
    req(isTRUE(is_admin()))
    invalidateLater(60000)
    d <- rv$data; m <- d$meta; lim <- epi_stale_days(epi_app_root, settings())
    when <- m$fetched_at
    age <- if (!is.null(when) && length(when) && !is.na(when)) as.numeric(difftime(Sys.time(), when, units = "days")) else NA_real_
    stale <- is.na(age) || age > lim
    age_txt <- if (is.na(age)) "never downloaded" else if (age < 1) sprintf("%s hours ago", max(0, round(age * 24)))
               else sprintf("%s days ago", floor(age))
    n <- vapply(names(epi_pages), function(p) nrow(d[[p]]), integer(1))
    dates <- do.call(c, lapply(names(epi_pages), function(p) d[[p]]$VisitDate))
    latest <- if (length(dates) && any(!is.na(dates))) format(max(dates, na.rm = TRUE), "%d %b %Y") else "-"
    raw <- list.files(paths$downloads, pattern = "^EPI_BACKUP_.*[.](csv|xlsx)$", full.names = TRUE)
    h <- d$historic
    tagList(
      metric_grid(
        metric_static("Last Kobo download", if (is.na(age)) "Never" else format(when, "%d %b %Y %H:%M"),
                      if (stale) paste0(age_txt, " - older than ", lim, " days: refresh from Kobo") else age_txt,
                      if (stale) "#B45309" else "#2E8540"),
        metric_static("Records loaded", format(sum(n), big.mark = ","),
                      sprintf("Health center %s, Session %s, Community %s", format(n[["health"]], big.mark = ","),
                              format(n[["session"]], big.mark = ","), format(n[["community"]], big.mark = ","))),
        metric_static("Latest visit date", latest, "in the loaded data"),
        metric_static("Raw Kobo exports kept", length(raw), if (length(raw)) basename(raw[which.max(file.mtime(raw))]) else "none")),
      tags$p(class = "epi-note", sprintf("Source: %s. Kobo rows in the last export: %s.", m$source %||% "-", format(m$rows %||% 0, big.mark = ","))),
      local({   # v0.17.0: automatic update
        hrs <- epi_auto_refresh_hours(epi_app_root, settings()); st <- epi_auto_refresh_status(); l <- st$last
        tags$p(class = "epi-note", icon("rotate"), " Automatic update: ",
          if (hrs <= 0) "off." else sprintf("when a visitor opens the app and the last download is older than %s hours%s.", hrs,
            if (is.finite(epi_data_age_hours(m))) paste0(" (next after ", fmt_when(m$fetched_at + hrs * 3600), ")") else ""),
          if (st$running || auto_wait()) " Downloading now.",
          if (!is.null(l)) sprintf(" Last automatic attempt in this app process: %s, %s.", fmt_when(l$time),
                                   if (l$ok) "succeeded" else paste("failed -", l$msg)))
      }),
      if (!is.null(h) && nrow(h)) tags$p(class = "epi-note", "Historic files loaded: ",
        paste(sprintf("%s (%s of %s rows added)", sub("^Historic [(](.*)[)]$", "\\1", h$Source),
                      format(h$Added, big.mark = ",", trim = TRUE), format(h$Read, big.mark = ",", trim = TRUE)), collapse = "; "), "."),
      if (stale) tags$p(class = "epi-stale", icon("triangle-exclamation"),
                        sprintf(" The data is %s. Use Refresh from Kobo on the Data page.", age_txt)))
  })

  # ---- Activity log (v0.15.0, administrators) ----
  log_tick <- reactiveVal(0)
  observeEvent(input$admin_log_reload, log_tick(log_tick() + 1))
  output$admin_log <- renderDT({
    req(isTRUE(is_admin())); log_tick(); invalidateLater(30000)
    x <- epi_read_activity(epi_app_root, 200)
    names(x) <- c("Time", "Event", "Detail", "Session")
    datatable(x, rownames = FALSE, class = "compact stripe",
              options = list(pageLength = 10, dom = "ftip", ordering = FALSE, scrollX = TRUE))
  })
  output$admin_log_csv <- downloadHandler(
    filename = function() sprintf("EPI_app_activity_log_%s.csv", format(Sys.time(), "%Y%m%d_%H%M")),
    content = function(file) {
      if (!isTRUE(isolate(is_admin()))) stop("The activity log is available to administrators only.")
      f <- epi_activity_file(epi_app_root)
      if (file.exists(f)) file.copy(f, file) else utils::write.csv(epi_read_activity(epi_app_root), file, row.names = FALSE)
    })

  show_admin_login <- function() {
    auto_modal(FALSE)   # replaces the "Updating data from Kobo" dialog, if open
    showModal(modalDialog(
      title = "Administrator sign in",
      passwordInput("admin_password", "Password", width = "100%"),
      tags$p(class = "epi-note", "The password is configured as the ADMIN_PASSWORD secret in Connect Cloud."),
      footer = tagList(modalButton("Cancel"), actionButton("admin_submit", "Sign in", class = "btn-primary")),
      easyClose = TRUE
    ))
  }

  observeEvent(input$admin_login, show_admin_login())
  observeEvent(input$admin_login_page, show_admin_login())

  observeEvent(input$admin_submit, {
    lock <- login_locked_until()
    if (!is.na(lock) && Sys.time() < lock) {
      showNotification(sprintf("Too many wrong passwords. Try again after %s.", format(lock, "%H:%M")), type = "error")
      return()
    }
    configured <- Sys.getenv("ADMIN_PASSWORD", unset = "")
    if (nzchar(configured) && identical(input$admin_password, configured)) {
      is_admin(TRUE); login_fail(0L); last_activity(Sys.time())
      log_event("Sign-in", "administrator")
      removeModal()
      showNotification("Administrator access enabled for this session.", type = "message")
    } else {
      n <- login_fail() + 1L; login_fail(n)
      log_event("Sign-in failed", sprintf("wrong password (%s of 5)", n))
      if (n >= 5L) {
        login_locked_until(Sys.time() + 10 * 60); login_fail(0L)
        log_event("Sign-in locked", "5 wrong passwords: locked for 10 minutes")
        showNotification("Too many wrong passwords: sign-in is locked for 10 minutes.", type = "error", duration = NULL)
      } else {
        showNotification(sprintf("Incorrect password, or ADMIN_PASSWORD has not been configured (%s of 5 attempts).", n),
                         type = "error")
      }
    }
  })

  save_setting <- function(name, value, what) {
    res <- tryCatch({ epi_set_admin_setting(name, value, epi_app_root); TRUE }, error = function(e) e)
    if (inherits(res, "error")) {
      showNotification(paste("Could not save the setting:", conditionMessage(res)), type = "error", duration = NULL)
      return(FALSE)
    }
    log_event("Setting changed", what)
    TRUE
  }
  observeEvent(input$admin_save_access, {
    req(isTRUE(is_admin()))
    s <- settings(); changed <- character()
    for (t in names(epi_managed_tabs)) {
      v <- input[[paste0("admin_access_", t)]]
      if (length(v) == 1 && v %in% names(epi_access_modes) && !identical(v, epi_tab_access(t, epi_app_root, s))) {
        if (!save_setting(paste0("access_", t), v, sprintf("%s page: %s", epi_managed_tabs[[t]]$label, epi_access_modes[[v]]))) return()
        changed <- c(changed, sprintf("%s: %s", epi_managed_tabs[[t]]$label, epi_access_modes[[v]]))
      }
    }
    showNotification(if (length(changed)) paste0(paste(changed, collapse = "; "), ". Applies to every open session within a few seconds.")
                     else "No change.", type = "message", duration = 8)
  })
  observeEvent(input$admin_save_tips, {
    req(isTRUE(is_admin()))
    n <- suppressWarnings(as.numeric(input$admin_tips_n))
    if (length(n) != 1 || is.na(n) || n < 1 || n > 6) { showNotification("Tips shown at a time: 1 to 6.", type = "error"); return() }
    on <- isTRUE(input$admin_tips_on)
    ok <- save_setting("tips_on", on, sprintf("Knowledge tips %s", if (on) "shown" else "hidden")) &&
          save_setting("tips_n", round(n), sprintf("Knowledge tips: %s at a time", round(n)))
    if (ok) showNotification(if (on) sprintf("Tips shown, %s at a time.", round(n)) else "Tips hidden.", type = "message")
  })
  output$admin_tips_csv <- downloadHandler(
    filename = function() "epi_tips.csv",
    content = function(file) {
      if (!isTRUE(isolate(is_admin()))) stop("Available to administrators only.")
      file.copy(epi_tips_file(epi_app_root), file)
    })
  observeEvent(input$admin_save_other, {
    req(isTRUE(is_admin()))
    idle <- suppressWarnings(as.numeric(input$admin_idle_min)); stale <- suppressWarnings(as.numeric(input$admin_stale_days))
    if (length(idle) != 1 || is.na(idle) || idle < 5 || idle > 480) { showNotification("Idle sign-out: 5 to 480 minutes.", type = "error"); return() }
    if (length(stale) != 1 || is.na(stale) || stale < 1 || stale > 365) { showNotification("Old-data flag: 1 to 365 days.", type = "error"); return() }
    auto <- input$admin_auto_hours   # v0.17.0; not on the page = keep the current value
    auto <- if (is.null(auto)) epi_auto_refresh_hours(epi_app_root, settings()) else suppressWarnings(as.numeric(auto))
    if (length(auto) != 1 || is.na(auto) || auto < 0 || auto > 720) { showNotification("Automatic update: 0 to 720 hours (0 = off).", type = "error"); return() }
    ok <- save_setting("idle_minutes", round(idle), sprintf("Idle sign-out after %s minutes", round(idle))) &&
          save_setting("stale_days", round(stale), sprintf("Data flagged as old after %s days", round(stale))) &&
          save_setting("auto_refresh_hours", round(auto),
                       if (round(auto) > 0) sprintf("Automatic update from Kobo when the data is older than %s hours", round(auto))
                       else "Automatic update from Kobo switched off")
    if (ok) showNotification("Settings saved.", type = "message")
  })

  observeEvent(input$admin_logout, {
    admin_sign_out("manual")
    showNotification("Administrator access ended.", type = "message")
  })

  observeEvent(input$admin_logout_page, {
    admin_sign_out("manual")
    showNotification("Administrator access ended.", type = "message")
  })

  observeEvent(input$admin_open_data, { req(data_allowed()); updateNavbarPage(session, "main_nav", selected = "data") })

  observeEvent(input$admin_change_password, {
    current <- Sys.getenv("ADMIN_PASSWORD", unset = "")
    new_password <- input$admin_new_password %||% ""
    if (!identical(input$admin_current_password, current)) {
      showNotification("The current password is incorrect.", type = "error")
      return()
    }
    if (nchar(new_password) < 12L) {
      showNotification("The new password must contain at least 12 characters.", type = "error")
      return()
    }
    if (!grepl("^[A-Za-z0-9!@%_+.,:=-]+$", new_password)) {
      showNotification("The new password contains unsupported characters.", type = "error")
      return()
    }
    if (!identical(new_password, input$admin_confirm_password)) {
      showNotification("The new password and confirmation do not match.", type = "error")
      return()
    }

    env_file <- file.path(epi_app_root, ".Renviron")
    lines <- if (file.exists(env_file)) readLines(env_file, warn = FALSE) else character()
    setting <- paste0("ADMIN_PASSWORD=", new_password)
    hit <- grepl("^ADMIN_PASSWORD=", lines)
    if (any(hit)) lines[which(hit)[1]] <- setting else lines <- c(lines, setting)
    tmp <- paste0(env_file, ".tmp")
    result <- tryCatch({
      writeLines(lines, tmp, useBytes = TRUE)
      if (!file.copy(tmp, env_file, overwrite = TRUE)) stop("could not replace .Renviron")
      unlink(tmp)
      Sys.setenv(ADMIN_PASSWORD = new_password)
      TRUE
    }, error = function(e) e)
    if (inherits(result, "error")) {
      showNotification(paste("Password change failed:", conditionMessage(result)), type = "error", duration = NULL)
    } else {
      updateTextInput(session, "admin_current_password", value = "")
      updateTextInput(session, "admin_new_password", value = "")
      updateTextInput(session, "admin_confirm_password", value = "")
      showNotification("Administrator password changed successfully.", type = "message")
    }
  })

  # ---- filter choices ----
  # Year filter: the current year is selected when the app opens (and on Reset)
  current_year <- format(Sys.Date(), "%Y")
  year_init <- reactiveVal(FALSE)
  observe({
    t <- tables()
    regions <- sort(unique(unlist(lapply(t, function(x) x$Region))))
    years <- sort(unique(unlist(lapply(t, function(x) x$Year[!is.na(x$VisitDate) & x$VisitDate >= epi_start_date()]))),
                  decreasing = TRUE)
    updateSelectizeInput(session, "f_region", choices = regions, selected = isolate(input$f_region))
    sel <- if (!isolate(year_init())) intersect(current_year, years) else isolate(input$f_year)
    updateSelectizeInput(session, "f_year", choices = years, selected = sel)
    year_init(TRUE)
  })
  observe({
    t <- tables()
    reg <- input$f_region
    pr <- unique(do.call(rbind, lapply(t, function(x) x[, c("Region", "Province")])))
    if (length(reg)) pr <- pr[pr$Region %in% reg, ]
    ch <- sort(unique(pr$Province[!is.na(pr$Province)]))
    updateSelectizeInput(session, "f_province", choices = ch, selected = intersect(isolate(input$f_province), ch))
  })
  observeEvent(input$f_reset, {
    for (id in c("f_region", "f_province", "f_month")) updateSelectizeInput(session, id, selected = character())
    updateSelectizeInput(session, "f_year", selected = current_year)
    updateSelectInput(session, "f_geo", selected = "Auto")
  })

  filters <- debounce(reactive(list(regions = input$f_region, provinces = input$f_province,
                                    years = input$f_year, months = input$f_month)), 400)
  fdata <- reactive(lapply(tables(), epi_filter, f = filters()))
  geo_level <- reactive(epi_geo_level(input$f_geo, filters()$regions, filters()$provinces))
  markers <- reactive({ m <- input$c_markers; if (length(m)) m else epi_default_markers })

  # ---- Automatic update from Kobo (v0.17.0) ----
  # A visitor opens the app and the last Kobo download is older than epi_auto_refresh_hours()
  # (default 48; Admin setting / EPI_AUTO_REFRESH_HOURS; 0 = off): the export is downloaded in a
  # background R process (R/epi_kobo.R) and the visitor sees "Updating data from Kobo". Every open
  # session watches app_data/kobo_cache.rds and reloads it when it changes, so the new data reaches
  # them all (also after the Refresh button); later visitors get it straight from the cache.
  fmt_when <- function(t) if (!is.null(t) && length(t) == 1 && !is.na(t)) format(t, "%d %b %Y %H:%M") else "never"
  cache_mtime <- function() if (file.exists(paths$cache)) file.mtime(paths$cache) else as.POSIXct(NA)
  loaded_mtime <- cache_mtime()
  lock_active <- function() {   # a download is running in some R process (lock younger than 20 minutes)
    f <- file.path(dirname(paths$cache), "kobo_refresh.lock")
    file.exists(f) && as.numeric(difftime(Sys.time(), file.mtime(f), units = "mins")) < 20
  }
  auto_wait <- reactiveVal(FALSE)    # this session waits for a download
  auto_modal <- reactiveVal(FALSE)   # the "Updating data" dialog is open
  auto_poll <- function() {
    st <- epi_auto_refresh_status()
    if (st$just_finished) {
      l <- st$last
      log_event("Automatic update from Kobo",
                if (l$ok) sprintf("done: %s Kobo rows in %ss", format(l$result$rows, big.mark = ","), l$result$seconds)
                else paste("failed:", l$msg))
    }
    st
  }
  close_auto_modal <- function() if (isolate(auto_modal())) { removeModal(); auto_modal(FALSE) }
  data_when <- function() {   # "the Kobo download of <date>", or the snapshot when there is no Kobo download yet
    m <- isolate(rv$data$meta)
    if (is.finite(epi_data_age_hours(m))) paste("the Kobo download of", fmt_when(m$fetched_at)) else "the saved snapshot (no Kobo download yet)"
  }
  show_auto_modal <- function(hrs) {
    showModal(modalDialog(
      title = tagList(icon("cloud-arrow-down"), " Updating data from Kobo"),
      tags$p("The dashboard is showing ", tags$b(data_when()), sprintf(", older than %s hours.", hrs)),
      tags$p("The latest checklists are being downloaded now. This usually takes one to two minutes; the dashboard",
             " updates by itself when it is done."),
      tags$div(class = "progress", style = "height:8px",
               tags$div(class = "progress-bar progress-bar-striped progress-bar-animated", style = "width:100%")),
      footer = actionButton("auto_continue", "Use the current data meanwhile", class = "btn-outline-secondary"),
      easyClose = FALSE))
    auto_modal(TRUE)
  }
  observeEvent(input$auto_continue, close_auto_modal())
  local({   # once, when the session starts
    hrs <- epi_auto_refresh_hours(epi_app_root, isolate(settings()))
    st <- auto_poll()
    if (st$running) { auto_wait(TRUE); if (hrs > 0) show_auto_modal(hrs); return() }
    if (hrs <= 0 || epi_data_age_hours(isolate(rv$data$meta)) < hrs) return()
    if (!is.null(st$last) && st$last$ok && as.numeric(difftime(Sys.time(), st$last$time, units = "hours")) < hrs) return()
    r <- tryCatch(epi_auto_refresh_start(paths), error = function(e) { message("automatic update not started: ", conditionMessage(e)); "error" })
    if (r == "started") log_event("Automatic update from Kobo",
                                  sprintf("started: showing %s, older than %s hours", data_when(), hrs))
    if (r %in% c("started", "running", "elsewhere")) { auto_wait(TRUE); show_auto_modal(hrs) }
  })
  observe({
    invalidateLater(if (auto_wait()) 2000 else 15000)
    st <- auto_poll()
    m <- cache_mtime()
    if (!is.na(m) && !identical(m, loaded_mtime)) {
      d <- tryCatch(epi_load_data(paths), error = function(e) NULL)
      loaded_mtime <<- m
      if (is.null(d)) return()
      rv$data <- d
      if (isolate(auto_wait())) {
        auto_wait(FALSE); close_auto_modal()
        showNotification(sprintf("Data updated from Kobo: %s records, downloaded %s.", format(d$meta$rows %||% 0, big.mark = ","),
                                 fmt_when(d$meta$fetched_at)), type = "message", duration = 8)
      }
    } else if (isolate(auto_wait()) && !st$running && !lock_active()) {
      auto_wait(FALSE); close_auto_modal()
      l <- st$last
      if (!is.null(l) && !l$ok)
        showNotification(sprintf("Could not update from Kobo (%s). Showing %s.", l$msg, data_when()),
                         type = "warning", duration = 15)
    }
  })

  # ---- refresh ----
  output$data_status <- renderUI({
    m <- rv$data$meta
    live <- grepl("^Kobo", m$source %||% "")
    when <- fmt_when(m$fetched_at)
    tags$span(
      tags$span(class = if (live) "status-live" else "status-snapshot",
                icon(if (live) "circle-check" else "triangle-exclamation"),
                if (live) "Kobo data" else "Snapshot"),
      sprintf(" · %s · %s records", when, format(m$rows %||% 0, big.mark = ",")),
      if (auto_wait()) tags$span(class = "epi-stale", " · ", icon("rotate", class = "fa-spin"), " updating from Kobo..."),
      title = m$source)
  })

  output$refresh_info <- renderUI({
    m <- rv$data$meta
    h <- rv$data$historic
    tagList(
      tags$span(class = "epi-note", sprintf("Current data: %s. Last download: %s (%s records).", m$source %||% "-",
                                            if (!is.null(m$fetched_at) && !is.na(m$fetched_at)) format(m$fetched_at, "%d %b %Y %H:%M") else "never",
                                            format(m$rows %||% 0, big.mark = ","))),
      if (!is.null(h) && nrow(h)) {
        n <- function(v) format(v %||% rep(0L, nrow(h)), big.mark = ",", trim = TRUE)
        tags$div(class = "epi-note",
          "Historic files (data/Historic) added to the Kobo data. A row is skipped when the same visit (same _id, or",
          "same checklist, date, district, facility and answers) is already in Kobo or in a file listed before it: ",
          paste(sprintf("%s: %s of %s rows added (%s already in Kobo, %s in an earlier file)",
                        sub("^Historic [(](.*)[)]$", "\\1", h$Source), n(h$Added), n(h$Read), n(h$InKobo),
                        n(h$InEarlier)), collapse = "; "), ".")
      })
  })

  # Flag under the filter bar when the selection includes historic (pre-Kobo) records
  output$hist_note <- renderUI({
    d <- fdata()
    n <- epi_historic_count(d)
    if (!n) return(NULL)
    tot <- sum(vapply(d, nrow, integer(1)))
    yrs <- sort(unique(unlist(lapply(d, function(x) x$Year[x$Source != "Kobo"]))))
    yrs <- yrs[!is.na(yrs)]
    tagList(icon("clock-rotate-left"), tags$b(" Historic data: "),
            sprintf(paste("%s of %s records in this selection (%s) come from files kept before Kobo (old checklist).",
                          "Questions not asked then are blank and left out of the %%. The files run from 2019 to",
                          "Sep 2024 (Kobo from Sep 2024); some months and regions have few or no checklists."),
                    fmt_n(n), fmt_n(tot), paste(unique(range(yrs)), collapse = "-")))
  })

  observeEvent(input$refresh, {
    req(is_admin())
    # the button disables itself on click (JS in the page head); re-enable when done
    on.exit(session$sendCustomMessage("epi-refresh-done", TRUE), add = TRUE)
    if (auto_poll()$running || lock_active()) {   # v0.17.0: an automatic update is already downloading
      auto_wait(TRUE)
      showNotification("An automatic update from Kobo is already running; the pages update when it finishes.",
                       type = "message", duration = 8)
      return()
    }
    note <- showNotification("Downloading the latest EPI_BACKUP export from Kobo (about a minute)...",
                             duration = NULL, type = "message")
    on.exit(removeNotification(note), add = TRUE)   # add = TRUE: keep the epi-refresh-done handler above
    res <- withProgress(message = "Refreshing from Kobo", detail = "Kobo is preparing the export", value = 0.3, {
      tryCatch(epi_refresh_from_kobo(paths), error = function(e) e)
    })
    if (inherits(res, "error")) {
      log_event("Refresh from Kobo", paste("failed:", conditionMessage(res)))
      showNotification(paste("Refresh failed:", conditionMessage(res)), type = "error", duration = NULL)
    } else {
      rv$data <- res
      loaded_mtime <<- cache_mtime()   # this session has it already; other sessions reload the cache
      log_event("Refresh from Kobo", sprintf("%s Kobo rows in %ss", format(res$meta$rows, big.mark = ","), res$meta$seconds))
      showNotification(sprintf("Updated from Kobo: %s records (Health center %s, Session %s, Community %s) in %ss.",
                               format(res$meta$rows, big.mark = ","), format(nrow(res$health), big.mark = ","),
                               format(nrow(res$session), big.mark = ","), format(nrow(res$community), big.mark = ","),
                               res$meta$seconds), type = "message", duration = 8)
    }
  })

  # ---- shared renderers ----
  fmt_n <- function(x) format(x, big.mark = ",")
  visits_dt <- function(d) {
    tab <- epi_visits_by(d, geo_level())
    names(tab) <- c(geo_level(), "Visits")
    if (nrow(tab)) { tot <- tab[1, ]; tot[[1]] <- "Total"; tot$Visits <- sum(tab$Visits); tab <- rbind(tab, tot) }
    datatable(tab, rownames = FALSE, options = list(dom = "t", paging = FALSE, ordering = FALSE, scrollY = "430px",
                                                    scrollCollapse = TRUE)) |>
      formatRound("Visits", digits = 0, mark = ",") |>
      formatStyle(geo_level(), target = "row", fontWeight = styleEqual("Total", "bold"))
  }
  map_note <- function(d) {
    u <- epi_unmatched_codes(d$DCode)
    if (!length(u)) return(NULL)
    tags$p(class = "epi-note", sprintf("%s visit(s) have a district code not in the boundary file: %s",
                                       sum(d$DCode %in% u), paste(u, collapse = ", ")))
  }
  yn_metrics <- function(d, what) {
    metric_grid(
      metric_static("Visits", fmt_n(nrow(d)), epi_filter_label(filters())),
      metric_static(paste("Districts", what), length(unique(d$DCode[!is.na(d$DCode)])),
                    sprintf("of %s districts", nrow(epi_geo()$districts))),
      metric_static("Provinces", length(unique(d$Province[!is.na(d$Province)]))),
      metric_static("Health facilities", fmt_n(length(unique(d$Facility[!is.na(d$Facility)])))),
      metric_static("Latest visit", if (nrow(d)) format(max(d$VisitDate), "%d %b %Y") else "-")
    )
  }
  render_yn_page <- function(prefix, page, defs, map_labels, what) {
    d <- reactive(fdata()[[page]])
    output[[paste0(prefix, "_metrics")]] <- renderUI(yn_metrics(d(), what))
    output[[paste0(prefix, "_map")]] <- renderPlot(
      epi_map(epi_visits_by_district(d()), map_labels, filters()$regions, base_size = 12), bg = "transparent", res = 96)
    output[[paste0(prefix, "_map_note")]] <- renderUI(map_note(d()))
    output[[paste0(prefix, "_visits")]] <- renderDT(visits_dt(d()))
    for (i in seq_len(nrow(defs))) local({
      key <- defs$key[i]
      output[[paste0(prefix, "_", key, "_bar")]] <- plotly::renderPlotly(
        epi_plotly_yesno(epi_yn_by(d(), key, geo_level()), geo_level()))
      output[[paste0(prefix, "_", key, "_donut")]] <- plotly::renderPlotly(epi_plotly_donut(epi_yn_overall(d(), key)))
    })
  }
  render_yn_page("h", "health", epi_health_indicators, c("Supervised", "Not supervised"), "supervised")
  render_yn_page("s", "session", epi_session_indicators, c("Assessed", "Not assessed"), "assessed")

  # ---- last month + compliance ----
  # Region / province filters only (the period comes from the report month)
  base_data <- reactive(lapply(tables(), epi_filter, f = list(regions = filters()$regions,
                                                               provinces = filters()$provinces)))
  ref_month <- reactive(epi_ref_month(base_data()))
  comp_months <- reactive({
    now <- format(Sys.Date(), "%Y-%m")
    yrs <- filters()$years
    m <- if (length(yrs)) unlist(lapply(sort(yrs), function(y) sprintf("%s-%02d", y, 1:12)))
         else sort(unique(epi_responses(fdata())$month))
    m <- m[m <= now]
    if (length(filters()$months)) m <- m[month.name[as.integer(substr(m, 6, 7))] %in% filters()$months]
    m
  })

  output$home_last_title <- renderText(paste("Last month:", format(as.Date(paste0(ref_month(), "-01")), "%B %Y")))
  output$home_last_metrics <- renderUI({
    ref <- ref_month(); prev <- .epi_add_months(ref, -1)
    cur <- epi_subset_months(base_data(), ref); bef <- epi_subset_months(base_data(), prev)
    n <- vapply(cur, nrow, integer(1)); np <- vapply(bef, nrow, integer(1))
    delta <- function(a, b) if (b > 0) sprintf("%s%s vs %s (%s)", if (a >= b) "+" else "", .epi_pct((a - b) / b),
                                               epi_month_label(prev), fmt_n(b)) else paste("none in", epi_month_label(prev))
    scope <- epi_province_scope(filters()$regions, filters()$provinces)
    k <- length(intersect(scope$Province, epi_responses(cur)$Province))
    metric_grid(
      metric_static("Checklists", fmt_n(sum(n)), delta(sum(n), sum(np))),
      metric_static("Health center", fmt_n(n[["health"]]), delta(n[["health"]], np[["health"]]), epi_colors$series[1]),
      metric_static("Session", fmt_n(n[["session"]]), delta(n[["session"]], np[["session"]]), epi_colors$series[2]),
      metric_static("Community", fmt_n(n[["community"]]), delta(n[["community"]], np[["community"]]), epi_colors$series[3]),
      metric_static("Provinces reporting", sprintf("%s / %s", k, nrow(scope)), "at least one checklist",
                    if (k < nrow(scope)) "#D71920" else "#2E8540"))
  })
  output$home_last_compliance <- renderDT({
    t <- epi_compliance_by_region(base_data(), ref_month(), filters()$regions, filters()$provinces)
    if (is.null(t) || !nrow(t)) return(datatable(data.frame(Message = "No provinces in scope"), rownames = FALSE,
                                                 options = list(dom = "t")))
    types <- unname(epi_pages)
    show <- data.frame(Region = t$Region, `Provinces (denominator)` = t$Provinces, check.names = FALSE)
    for (p in types) show[[p]] <- epi_compliance_label(t[[paste(p, "n")]], t$Provinces)
    show$Checklists <- t$Checklists
    show$`No checklist at all` <- t$`No checklist at all`
    for (p in types) show[[paste0(".", p)]] <- t[[p]]          # hidden shares that drive the colours
    hidden <- which(startsWith(names(show), ".")) - 1
    dt <- datatable(show, rownames = FALSE,
                    options = list(dom = "t", paging = FALSE, ordering = FALSE, scrollX = TRUE,
                                   columnDefs = list(list(visible = FALSE, targets = hidden)))) |>
      formatRound("Checklists", digits = 0, mark = ",") |>
      formatStyle("Region", target = "row", fontWeight = styleEqual("Total", "bold"))
    for (p in types) dt <- formatStyle(dt, p, valueColumns = paste0(".", p),
                                       backgroundColor = styleInterval(c(0.75 - 1e-9, 0.9 - 1e-9),
                                                                       c("#F8C9C4", "#FCE8B2", "#CDEBD3")))
    dt
  })
  output$home_period_title <- renderText({
    m <- comp_months()
    if (!length(m)) return("Selected period")
    sprintf("Selected period: %s", if (length(m) == 1) epi_month_label(m) else paste(epi_month_label(min(m)), "-", epi_month_label(max(m))))
  })
  output$home_comp_trend <- plotly::renderPlotly({
    m <- comp_months()
    if (!length(m)) return(epi_plotly_empty("No months in the selection"))
    cm <- epi_compliance_by_month(fdata(), m, filters()$regions, filters()$provinces)
    p <- plotly::plot_ly()
    for (i in seq_along(epi_pages)) {
      s <- cm[cm$checklist == epi_pages[[i]], ]
      p <- plotly::add_trace(p, type = "scatter", mode = "lines+markers", x = epi_month_label(s$month), y = s$pct,
                             name = epi_pages[[i]], line = list(width = 2.5, color = epi_colors$series[i]),
                             marker = list(size = 7, color = epi_colors$series[i]), customdata = paste(s$reporting, "of", s$expected),
                             hovertemplate = paste0("<b>", epi_pages[[i]], "</b> %{x}<br>%{y:.0%} of provinces (%{customdata})<extra></extra>"))
    }
    p |> plotly::layout(xaxis = list(title = "", type = "category", categoryorder = "array", categoryarray = epi_month_label(m)),
                        yaxis = list(title = "", tickformat = ".0%", range = c(0, 1.05), gridcolor = "#eef2f6", zeroline = FALSE),
                        legend = list(orientation = "h", y = -0.15), hovermode = "x unified",
                        margin = list(l = 45, r = 10, t = 10, b = 10)) |> .epi_plotly_base()
  })
  output$home_comp_grid <- renderDT({
    m <- comp_months()
    pages <- if (identical(input$comp_pages, "all") || is.null(input$comp_pages)) names(epi_pages) else input$comp_pages
    if (!length(m)) return(datatable(data.frame(Message = "No months in the selection"), rownames = FALSE, options = list(dom = "t")))
    g <- epi_compliance_grid(fdata(), m, pages, filters()$regions, filters()$provinces)
    mc <- epi_month_label(m)
    datatable(g, rownames = FALSE, extensions = "FixedColumns",
              options = list(dom = "t", paging = FALSE, ordering = TRUE, scrollX = TRUE, scrollY = "360px",
                             scrollCollapse = TRUE, fixedColumns = list(leftColumns = 2))) |>
      formatStyle(mc, backgroundColor = styleInterval(c(0, 4), c("#F8C9C4", "#FCE8B2", "#FFFFFF"))) |>
      formatStyle("Months reported", fontWeight = "bold",
                  backgroundColor = styleInterval(c(length(mc) - 2, length(mc) - 1), c("#F8C9C4", "#FCE8B2", "#CDEBD3"))) |>
      formatRound("Total", digits = 0, mark = ",")
  })

  # ---- home (combined summary) ----
  output$home_metrics <- renderUI({
    r <- epi_responses(fdata())
    n <- vapply(fdata(), nrow, integer(1))
    last <- suppressWarnings(max(unlist(lapply(fdata(), function(d) as.numeric(d$VisitDate))), na.rm = TRUE))
    metric_grid(
      metric_static("Checklists", fmt_n(nrow(r)), epi_filter_label(filters())),
      metric_static("Health center", fmt_n(n[["health"]]), "visits", epi_colors$series[1]),
      metric_static("Session", fmt_n(n[["session"]]), "visits", epi_colors$series[2]),
      metric_static("Community", fmt_n(n[["community"]]), "assessments", epi_colors$series[3]),
      metric_static("Regions reporting", length(unique(r$Region[!is.na(r$Region)]))),
      metric_static("Latest visit", if (is.finite(last)) format(as.Date(last, origin = "1970-01-01"), "%d %b %Y") else "-"))
  })
  output$home_month <- plotly::renderPlotly({
    m <- epi_responses_by_month(fdata())
    if (!nrow(m) || !sum(m$n)) return(epi_plotly_empty("No checklists for this selection"))
    m$label <- epi_month_label(m$month)
    lv <- epi_month_label(sort(unique(m$month)))
    p <- plotly::plot_ly()
    for (i in seq_along(epi_pages)) {
      s <- m[m$checklist == epi_pages[[i]], ]
      p <- plotly::add_bars(p, x = factor(s$label, levels = lv), y = s$n, name = epi_pages[[i]],
                            marker = list(color = epi_colors$series[i], line = list(color = "#ffffff", width = 1)),
                            hovertemplate = paste0("<b>%{x}</b><br>", epi_pages[[i]], ": %{y:,}<extra></extra>"))
    }
    p |> plotly::layout(barmode = "stack", bargap = 0.3, xaxis = list(title = "", type = "category"),
                        yaxis = list(title = "", gridcolor = "#eef2f6", zeroline = FALSE),
                        legend = list(orientation = "h", x = 0.5, xanchor = "center", y = 1.12),
                        margin = list(l = 45, r = 10, t = 10, b = 10)) |> .epi_plotly_base()
  })
  # v0.16.0: Home tables follow the filter (region rows, or province rows for one region / some provinces)
  gl_lab <- function(plural = FALSE) { g <- tolower(geo_level()); if (plural) paste0(g, "s") else g }
  output$home_rm_title <- renderText(sprintf("Responses by month for each %s", gl_lab()))
  output$home_rm_sub <- renderText(sprintf("Number of checklists per %s and month. Darker = more.", gl_lab()))
  output$home_rt_title <- renderText(sprintf("Checklists by %s and type", gl_lab()))
  output$home_rl_title <- renderText(sprintf("%s by month", tools::toTitleCase(gl_lab(TRUE))))
  output$home_rl_sub <- renderText(sprintf("Each %s's monthly count (all checklists).", gl_lab()))
  output$home_region_month <- renderDT({
    pages <- if (identical(input$home_pages, "all") || is.null(input$home_pages)) names(epi_pages) else input$home_pages
    gl <- geo_level()
    t <- epi_region_month_table(fdata(), pages, by = gl)
    if (!nrow(t)) return(datatable(data.frame(Message = "No checklists for this selection"), rownames = FALSE,
                                   options = list(dom = "t")))
    mcols <- setdiff(names(t), c(gl, "Total"))
    vals <- unlist(t[t[[gl]] != "Total", mcols]); mx <- max(vals, 1)
    cuts <- unique(round(mx * c(0.1, 0.25, 0.4, 0.55, 0.7, 0.85)))
    ramp <- c("#ffffff", "#e3eefb", "#cde2fb", "#b7d3f6", "#9ec5f4", "#6da7ec", "#3987e5")[seq_len(length(cuts) + 1)]
    ink <- ifelse(seq_along(ramp) >= length(ramp) - 1 & length(ramp) > 4, "#ffffff", "#17324d")
    datatable(t, rownames = FALSE, extensions = "FixedColumns",
              options = list(dom = "t", paging = FALSE, ordering = FALSE, scrollX = TRUE,
                             fixedColumns = list(leftColumns = 1))) |>
      formatRound(setdiff(names(t), gl), digits = 0, mark = ",") |>
      formatStyle(mcols, backgroundColor = styleInterval(cuts, ramp), color = styleInterval(cuts, ink)) |>
      formatStyle(gl, target = "row", fontWeight = styleEqual("Total", "bold")) |>
      formatStyle("Total", fontWeight = "bold")
  })
  output$home_region_type <- renderDT({
    gl <- geo_level()
    r <- epi_responses(fdata())
    r <- r[!is.na(r[[gl]]), ]
    if (!nrow(r)) return(datatable(data.frame(Message = "No checklists for this selection"), rownames = FALSE,
                                   options = list(dom = "t")))
    t <- as.data.frame.matrix(table(r[[gl]], factor(r$checklist, levels = unname(epi_pages))))
    t$Total <- rowSums(t)
    t <- cbind(Area = rownames(t), t); rownames(t) <- NULL
    tot <- t[1, ]; tot$Area <- "Total"; for (j in names(t)[-1]) tot[[j]] <- sum(t[[j]])
    t <- rbind(t, tot); names(t)[1] <- gl
    datatable(t, rownames = FALSE, options = list(dom = "t", paging = FALSE, ordering = FALSE)) |>
      formatRound(setdiff(names(t), gl), digits = 0, mark = ",") |>
      formatStyle(gl, target = "row", fontWeight = styleEqual("Total", "bold"))
  })
  output$home_region_lines <- plotly::renderPlotly({
    gl <- geo_level()
    r <- epi_responses(fdata())
    r <- r[!is.na(r[[gl]]) & !is.na(r$month), ]
    if (!nrow(r)) return(epi_plotly_empty("No checklists for this selection"))
    months <- sort(unique(r$month)); regs <- sort(unique(r[[gl]]))
    t <- table(factor(r[[gl]], levels = regs), factor(r$month, levels = months))
    p <- plotly::plot_ly()
    for (i in seq_along(regs)) {
      p <- plotly::add_trace(p, type = "scatter", mode = "lines+markers", x = epi_month_label(months), y = as.numeric(t[i, ]),
                             name = regs[i], line = list(width = 2, color = epi_colors$series[(i - 1) %% 8 + 1]),
                             marker = list(size = 6, color = epi_colors$series[(i - 1) %% 8 + 1]),
                             hovertemplate = paste0("<b>", regs[i], "</b><br>%{x}: %{y:,}<extra></extra>"))
    }
    p |> plotly::layout(xaxis = list(title = "", type = "category", categoryorder = "array",
                                     categoryarray = epi_month_label(months)),
                        yaxis = list(title = "", gridcolor = "#eef2f6", zeroline = FALSE, rangemode = "tozero"),
                        legend = list(orientation = "h", y = -0.15), hovermode = "x unified",
                        margin = list(l = 45, r = 10, t = 10, b = 10)) |> .epi_plotly_base()
  })

  # ---- community ----
  cdat <- reactive(fdata()$community)
  output$c_metrics <- renderUI({
    d <- cdat()
    cov <- epi_coverage(d, c("Vaccination card", "Penta-3", "Measles-1"))
    pc <- function(m) { v <- cov$pct[cov$marker == m]; if (length(v)) .epi_pct(v) else "-" }
    metric_grid(
      metric_static("Community visits", fmt_n(nrow(d)), epi_filter_label(filters())),
      metric_static("Children 12-23 m checked", fmt_n(sum(d$children, na.rm = TRUE))),
      metric_static("Vaccination card", pc("Vaccination card"), "card available", "#2a78d6"),
      metric_static("Penta-3", pc("Penta-3"), "coverage", "#2a78d6"),
      metric_static("Measles-1", pc("Measles-1"), "coverage", "#2a78d6"))
  })
  output$c_map <- renderPlot(epi_map(epi_visits_by_district(cdat()), c("Assessed", "Not assessed"), filters()$regions,
                                     base_size = 12), bg = "transparent", res = 96)
  output$c_map_note <- renderUI(map_note(cdat()))
  output$c_overall <- plotly::renderPlotly(
    epi_plotly_coverage_markers(epi_coverage(cdat(), markers(), by = "Year"), markers()))
  output$c_geo_title <- renderText(paste("Coverage by", tolower(geo_level()), "and marker"))
  output$c_geo <- plotly::renderPlotly(
    epi_plotly_coverage(epi_coverage(cdat(), markers(), by = geo_level()), epi_marker_colors(markers())))
  output$c_reasons <- plotly::renderPlotly(epi_plotly_reasons(epi_reason_summary(cdat())))
  output$c_table <- renderDT({
    cov <- epi_coverage(cdat(), markers(), by = geo_level())
    if (!nrow(cov)) return(datatable(data.frame(Message = "No community assessments for this selection"), rownames = FALSE,
                                     options = list(dom = "t")))
    wide <- as.data.frame(tidyr::pivot_wider(cov[, c("group", "children", "marker", "pct")],
                                             names_from = "marker", values_from = "pct"), check.names = FALSE)
    names(wide)[1:2] <- c(geo_level(), "Children")
    datatable(wide, rownames = FALSE, options = list(dom = "t", paging = FALSE, scrollX = TRUE, scrollY = "320px")) |>
      formatPercentage(as.character(markers()), digits = 0) |>
      formatRound("Children", digits = 0, mark = ",")
  })

  # ---- data page ----
  output$data_tbl <- renderDT({
    validate(need(data_allowed(), "The record table is available to administrators only."))
    page <- input$data_page
    datatable(epi_export_table(fdata()[[page]], page, short = TRUE), rownames = FALSE, filter = "top",
              class = "compact stripe nowrap",
              options = list(pageLength = 15, scrollX = TRUE, autoWidth = FALSE, lengthMenu = c(10, 15, 25, 50, 100)))
  })
  output$data_xlsx <- downloadHandler(
    filename = function() sprintf("Routine_EPI_data_%s.xlsx", format(Sys.time(), "%Y%m%d_%H%M")),
    content = function(file) {
      if (!isolate(data_allowed())) {
        log_event("Download refused", "raw data (Excel): no access")
        stop("The data download is available to administrators only.")
      }
      log_event("Data download", sprintf("Excel, %s%s", epi_filter_label(filters()), if (isTRUE(is_admin())) " (administrator)" else ""))
      sheets <- lapply(names(epi_pages), function(p) epi_export_table(fdata()[[p]], p))
      names(sheets) <- unname(epi_pages)
      sheets$`Read me` <- data.frame(Item = c("Source", "Downloaded", "Filters", "Start date", "Historic records"),
                                     Value = c(rv$data$meta$source, format(rv$data$meta$fetched_at),
                                               epi_filter_label(filters()), format(epi_start_date()),
                                               paste(fmt_n(epi_historic_count(fdata())), "(column Source; files in",
                                                     "data/Historic kept before Kobo, not every question was asked)")))
      writexl::write_xlsx(sheets, file)
    })

  # ---- PowerPoint ----
  output$ppt_scope <- renderUI({
    n <- vapply(fdata(), nrow, integer(1))
    tags$p(class = "card-subtitle", sprintf("Filters: %s. Visits: Health center %s, Session %s, Community %s.",
                                            epi_filter_label(filters()), fmt_n(n[["health"]]), fmt_n(n[["session"]]),
                                            fmt_n(n[["community"]])))
  })
  ppt_handler <- function(pages_fun) downloadHandler(
    filename = function() sprintf("Routine_EPI_Dashboard_%s.pptx", format(Sys.time(), "%Y%m%d_%H%M")),
    content = function(file) {
      if (!isolate(ppt_allowed())) {
        log_event("Download refused", "dashboard deck: PowerPoint hidden")
        stop("PowerPoint exports are available to administrators only.")
      }
      pages <- pages_fun()
      if (!length(pages)) pages <- names(epi_pages)
      log_event("Deck download", sprintf("Dashboard deck (%s), %s", paste(epi_pages[pages], collapse = ", "), epi_filter_label(filters())))
      withProgress(message = "Building PowerPoint", value = 0.05, {
        epi_build_deck(fdata(), file, pages = pages, filters = filters(), geo_choice = input$f_geo,
                       markers = markers(), as_of = rv$data$meta$fetched_at, paths = paths,
                       progress = function(m) incProgress(0.22, detail = m))
      })
      dir.create(paths$decks, recursive = TRUE, showWarnings = FALSE)
      file.copy(file, file.path(paths$decks, sprintf("Routine_EPI_Dashboard_%s.pptx", format(Sys.time(), "%Y%m%d_%H%M%S"))))
    })
  observe({
    have <- sort(unique(epi_responses(base_data())$month), decreasing = TRUE)
    have <- have[!is.na(have)]
    sel <- isolate(input$ppt_ref_month)
    if (!length(sel) || !sel %in% have) sel <- ref_month()
    updateSelectInput(session, "ppt_ref_month", choices = setNames(have, format(as.Date(paste0(have, "-01")), "%B %Y")),
                      selected = sel)
  })
  output$ppt_h <- ppt_handler(function() "health")
  output$ppt_s <- ppt_handler(function() "session")
  output$ppt_c <- ppt_handler(function() "community")
  output$ppt_all <- ppt_handler(function() input$ppt_pages)
  output$ppt_review <- downloadHandler(
    filename = function() sprintf("EPI_Supervision_Deck_%s.pptx", format(Sys.time(), "%Y%m%d_%H%M")),
    content = function(file) {
      if (!isolate(ppt_allowed())) {
        log_event("Download refused", "EPI deck: PowerPoint hidden")
        stop("PowerPoint exports are available to administrators only.")
      }
      log_event("Deck download", sprintf("EPI deck, report month %s, %s", input$ppt_ref_month %||% "-",
                                         epi_filter_label(filters()[c("regions", "provinces")])))
      withProgress(message = "Building the EPI deck", value = 0.05, {
        epi_build_review_deck(base_data(), file, filters = filters()[c("regions", "provinces")], geo_choice = input$f_geo,
                              as_of = rv$data$meta$fetched_at, paths = paths, ref_month = input$ppt_ref_month,
                              progress = function(m) incProgress(0.04, detail = m))
      })
      dir.create(paths$decks, recursive = TRUE, showWarnings = FALSE)
      file.copy(file, file.path(paths$decks, sprintf("EPI_Supervision_Deck_%s.pptx",
                                                     format(Sys.time(), "%Y%m%d_%H%M%S"))))
    })
  output$ppt_manifest <- renderDT({
    m <- epi_review_manifest()
    m <- data.frame(Slide = m$order, Part = ifelse(m$deck == "annex", paste(m$part, m$annex_label), m$part),
                    Title = gsub("\\{[a-z_]+\\}", "...", m$title), Visual = m$map_type, `From v6` = m$v6_source,
                    check.names = FALSE)
    datatable(m, rownames = FALSE, options = list(dom = "t", pageLength = 30, ordering = FALSE), class = "compact")
  })

  # ---- help ----
  output$help_changelog <- renderUI({
    f <- paths$changelog
    if (!file.exists(f)) return(tags$p("No changelog yet."))
    HTML(commonmark::markdown_html(paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")))
  })
}

shinyApp(ui, server)
