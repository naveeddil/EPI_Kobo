# CLAUDE.md

Guidance for Claude Code (and people) working in this repository.

## What this project is

**Routine EPI dashboard** is an R/Shiny app for WHO Afghanistan. It replaces the Power BI report
`reference/powerbi/Routine_EPI_Dashboard.pbix`. It downloads the Routine EPI checklist form data
straight from KoboToolbox (export setting EPI_BACKUP), shows the Power BI pages (Health center,
Session, Community) plus a combined Home summary, and builds two PowerPoint decks.

Standalone, but laid out like `../AFP_ZeroDose` and `../PAKAFG_Surveillance` (UI look, folder
layout, versioning, map protocol). Never read files from those folders at runtime; copy what is
needed (geography, template, CSS and logo were copied).

## Run / check (from the project folder)

Rscript is not on PATH: `C:/Users/saeedn/AppData/Local/Programs/R/R-4.6.1/bin/Rscript.exe`.

| Task | Command |
|---|---|
| App | `source("RUN_WEB_APP.R")` (port 3842). `EPI_START_TAB=<tab value>` opens a given page |
| Refresh from Kobo without app | `Rscript Scripts/01_refresh_from_kobo.R` |
| Build decks without app | `Rscript Scripts/02_build_presentation.R [dashboard\|review\|both] [REGION,..] [YEAR,..]` |
| Regression check | `Rscript Scripts/90_EPI_CHECK.R` (maths, data, map, both decks, shiny::testServer) |
| Deck B v7 build + QA | `Rscript Scripts/03_review_deck_qa.R [YYYY-MM] [out dir]` (builds the deck, v6 reconciliation, mapping, validation .md) |

Headless browser screenshots: chromote cannot open its debugging port on this machine (browser
policy). `chrome --headless=new --screenshot` works for static HTML (e.g. a plotly widget saved with
`htmlwidgets::saveWidget`) but does not wait for Shiny outputs. Slide renders: PowerPoint COM
`Slides.Item(i).Export(...)` - build into the scratch/temp folder first; files just written to
OneDrive can be locked by sync ("The cloud operation was unsuccessful").

## Layout

```
app.R                 Shiny UI + server (navbarPage; shared filter bar in `header`)
RUN_WEB_APP.R         launcher
R/epi_load.R          epi_source_all(): checks packages, sources R/ files in order
R/epi_config.R        paths, Kobo URL, start date, colours
R/epi_kobo.R          download (503/Retry-After), read CSV/XLSX, prepare, cache
R/epi_historic.R      data/Historic readers (old Kobo XML export, 2020-23 Excel dashboard), merge
R/epi_indicators.R    indicator definitions (from the Power Query/DAX), prep, filters, summaries
R/epi_geo.R           afg_geography.rds -> districts/provinces/regions; epi_map() (ggplot)
R/epi_charts.R        plotly (screen) + mschart (PowerPoint) chart builders
R/epi_deck.R          deck A: dashboard deck (reference/epi_template.pptx, PEI master)
R/epi_deck_review.R   deck B look + reused slides (trends, reasons, region x month); full v6 map annex
R/epi_deck_review_v7.R deck B v7: slide manifest, shared figure helpers, map-led modules, builder
reference/            geography/afg_geography.rds, epi_template.pptx, powerbi/ (old PBIX, Power
                      Query, Deneb specs, boundary JSONs, images - reference only)
data/                 EPI_Kobo_Data.xlsx (snapshot; used only until the first refresh),
                      Historic/ (old files merged into every load)
www/                  app.css + who-logo.svg (copied from PAKAFG_Surveillance)
app_data/             kobo_cache.rds, historic_raw.rds, epi_tips.csv (not in git; deployed)
archive/              kobo_downloads/ (raw Kobo exports, last 5; QA reads the newest header), code_v6/ (v6 code
                      baseline + last approved v7 module, v0.12.0) - not in git
outputs/presentations current Deck B v7 + its QA / validation files; Deck_B_EPI_Integrated_v6_Oct2026.pptx
                      = reference for the QA v6 cross-checks (keep) - not in git
```

## Data decisions (do not change silently)

- Source: public EPI_BACKUP export, CSV, `;`-separated. Optional `KOBO_TOKEN` in .Renviron.
- Split by "Select Checklist is to be filled:" = Health Center / Session / Community. "WHO Staff
  Monthly reports" rows are not used (they were not in Power BI either).
- Visits with no date or before `EPI_START_DATE` (default 2019-01-01 since v0.4.0; 2020-01-01 in v0.3.0; was 2025-01-01)
  are dropped.
- Historic files (`data/Historic/*.xlsx`, `R/epi_historic.R`) are added to every load: converted
  to the export's column labels, deduplicated by _id, skipped when the _id is in the live export.
  `Source` column = "Kobo" / "Historic (<file>)". Old dashboards (sheets Health / Community /
  Session, 1 = Yes / 2 = No, columns matched on header text): the 2020-2023 file (East only) has no
  Session sheet, so session rows are derived from its Health sheet with only 4 indicators (tally
  sheet, immunization cards, two messages) and its unheaded Community markers are in Kobo order;
  "1_Power BI  EPI 2023.xlsx" (no _id: id = row number) has Session Oct 2023 (8 indicators, not the
  two messages), Health + Community Jan 2024. No reasons in either. Cache rebuilds when the files
  change (`epi_historic_signature`).
- "RI Data  2019-2026.xlsx" (all regions, Jan 2019 - Sep 2024, user-made _ids) repeats the two
  files above under other ids, so historic rows are also matched on the visit
  (`.epi_visit_key`: checklist, date, district, facility, answers; session key without the two
  messages): skipped when already in the live export, or in a file earlier in file-name order.
  Within one file only the exact-duplicate rule applies. Non-standard regions (NE, SE, SR) are taken
  from the province; "Kundoz" -> Kunduz.
- Yes/No % = Yes / (Yes + No); blanks not counted. Region upper case. Province spelling taken from
  the geography file when it matches ignoring case.
- Community coverage = sum(vaccinated) / sum(children 12-23 m checked) (rows with children > 0).
  Drop-out = (Penta-1 - Penta-3) / Penta-1.
- Bars and tables by region; by province when one region OR any province is selected (v0.16.0,
  user: trickle-down; was one region only, Power BI GeoAxis). `epi_geo_level(choice, regions,
  provinces)` drives the app pages, Home tables and both decks (`ctx$geo_level`) - never hard-code
  "Region" in a grouping; the national deck (no filter) is still by region. Online bar-chart axes
  show regions as B, C, E, N, NE, S, SE, W (`epi_region_short`, v0.17.1, user; hover = full name);
  deck A keeps full names.
- Deck B shows VVM stage 3/4 inverted ("sessions with no vaccines in VVM stage 3/4") so higher
  is better everywhere. RAG bands: >= 90% green, 75-89% amber, < 75% red.
- Deliberate fixes vs Power BI: NGO supervision uses its own No measure (PBI used PEMT No); the
  last Session chart is titled "immunization cards" (PBI said "administration technique").
- The Year filter starts on the current year. "Last month" = the last complete calendar month
  (`epi_ref_month()`); if it has no data, the latest month that has data.
- Reporting compliance: a province complies in a month when it has >= 1 checklist of that type;
  provinces expected = all provinces of the selected regions in afg_geography.rds. Grid colours:
  0 = red, 1-4 = amber. Deck B counts districts instead (>= 1 checklist / districts in scope, on
  District Code).
- Deck B ignores the Year/Month filters: report month + Jan..report month (YTD); the
  checklists-by-year slide (v0.10.0) uses every year up to the report month.
- Deck B v7 figure rules (validated in v6, keep): completion counts a duplicate facility-month
  once at every level (rule below); mobile supervision only
  where mobile sessions planned > 0, PEMT monthly and NGO quarterly never combined; safety
  exception = session with any of 6 priority items unfavourable, ranked only with >= 3 sessions
  (fewer = listed, not ranked); community maps need >= 10 children, other maps >= 3 observations;
  map classes valid band / low sample / not applicable / no observations kept distinct.
- "Refresh from Kobo" is only on the Data page (avoid repeated clicks); the button disables
  itself until the download finishes.
- Automatic update (v0.17.0, user's design): when a session starts and the last Kobo download
  is older than `epi_auto_refresh_hours()` (Admin setting `auto_refresh_hours` >
  `EPI_AUTO_REFRESH_HOURS` > 48; 0 = off; a snapshot counts as too old), the export is downloaded
  in a callr child process (`epi_auto_refresh_start` / `epi_auto_refresh_status`, state in
  `.epi_auto`, one per R process; lock `app_data/kobo_refresh.lock`, 20 min; after a failure no new
  attempt for 30 min). The visitor gets an "Updating data from Kobo" dialog (can continue with the
  current data). Every session watches the cache file's mtime and reloads it, so the new data (or a
  Refresh-button download) reaches all open sessions; later visitors read the cache. Posit Connect
  Cloud cannot schedule a Shiny app, and app_data written at runtime is lost on restart, so this
  check on visit is what keeps the data fresh. 90_EPI_CHECK sets the hours to 0 for the app test
  (never downloads) and tests the job with fake workers.
- Page access (v0.14.0 Data, v0.15.0 PowerPoint + Help; user's decision): the managed tabs
  (`epi_managed_tabs`: data / ppt / help) are NOT in the static UI (`data_tab_ui`, `ppt_tab_ui`,
  `help_tab_ui`); the server inserts / removes them per session (`tab_allowed(tab)` = access
  "public" or signed-in admin). Access = Admin page setting (`app_data/admin_settings.rds`, key
  `access_<tab>`) > `EPI_<DATA|PPT|HELP>_ACCESS` > default (data "admin", ppt / help "public")
  (`epi_tab_access()`). Keep the server-side guards in `output$data_tbl`, `output$data_xlsx` and the
  deck download handlers - hiding a tab alone is not security. PowerPoint hidden also hides the
  `.epi-ppt-btn` buttons (custom message `epi-ppt-buttons`).
- Admin (v0.15.0): sign-in locks 10 min after 5 wrong passwords (per session); idle sign-out
  (`epi_idle_minutes`, JS input `epi_activity`); Data status card flags data older than
  `epi_stale_days`; "Did you know?" tips (v0.16.0, replaced the announcement banner) from
  `app_data/epi_tips.csv` (v0.16.1, was data/; deployed with app_data, not in git; id, category,
  tip, source, active; `epi_read_tips`, `epi_tips_settings`),
  random set per visit, plain text only - never render tips as HTML; every tip needs a source and
  should be checked by the EPI team; settings variables are read with `.epi_env()` (strips
  trailing `# comments` - R's .Renviron keeps them in the value);
  activity log `app_data/activity_log.csv` via `epi_log_activity()` (no names / IPs). Everything in
  app_data written while the app runs is lost on Connect Cloud restart (deployed files such as the
  tips come back) - env variables are the durable fallback.
  `EPI_ADMIN_SETTINGS` / `EPI_ACTIVITY_LOG` redirect the files (90_EPI_CHECK uses them; never let
  the checks write into the real app_data).

## Deck conventions

- Deck A (`epi_deck.R`): PEI template, layouts "Title Slide", "Custom Layout" (dividers),
  "Standard with No Body". Title + footer + "Data as of" on every content slide. Two indicators
  per slide. Native mschart charts; maps PNG 300 dpi. v0.17.1: category labels turn only when they
  do not fit (`.epi_ms_cat_labels`, else PowerPoint skips every other one); series outlines 0.5 pt
  (`.EPI_MS_LINE`); `epi_ft(width, height)` fills the width and shrinks the font so rows fit.
- Deck B (`epi_deck_review.R`): officer's default template resized to 16:9 at runtime. Text-box
  fills do not render on that template, so fills (bands, tiles, legend) are stretched solid PNGs
  (`.rv_rect`). Every slide: kicker, title, rule, footer, page number.
- Both decks call `epi_free_shapes()` just before `print()` (v0.11.4): officer's `ph_location()`
  shapes are untyped placeholders without geometry that PowerPoint will not move; keep that call
  (it also adds a rectangle prstGeom to every sp / pic that has none, v0.11.5).
- Neither deck has speaker notes (removed in v0.4.0). Deck B tables
  stretched to the content width with `.rv_fit()` (12.3 in, ~92% of the slide).
- Deck B v7 (v0.6.0): ONE deck (no management-only / map-annex exports - user's choice). Slides
  come only from `epi_review_manifest()`; each module adds exactly one slide (the builder stops
  otherwise). Titles / kickers live in the manifest; references use `.rv_ref(ctx, id)`. The v6
  "by area" tables are replaced by grids of provincial maps (`.rv_grid`): all 8 health-center
  categories, 4 supervision indicators, 5 session categories, 7 safety items, 8 antigens - national
  value + lowest area in each map title. Annex = tables only (question values, exception register).
- v0.7.0: manifest column `part` (Overview / Health-center / Session / Community checklist / Year to
  date and actions / Technical annex) drives divider slides (`.rv_m_divider`), the cover contents
  and the notes structure line. The health-center grid omits the two supervision averages (mapped
  by indicator on the supervision slide) and maps vaccinator training instead.
- v0.8.0: one vaccine-safety slide (`safety_practice`): 7 item maps + a "Sessions to follow up"
  panel in the 8th cell (exception count, expired / VVM, provinces to verify first, low-sample list).
  The combined exception map slide was dropped (user: too hard to explain, repeated the item maps);
  the exception rule and `.rv_safety*` helpers are unchanged and still feed findings, tracker, A2.
- Completion dedup (v0.9.0, user's decision, do not change silently): facility-month = District
  Code + facility + year + month; authoritative record = latest Kobo _id among records with planned
  values (latest overall when none has values), applied BEFORE splitting by region / province
  (`.rv_fm_keep` / `.rv_dedup_fm`, `.RV_DEDUP_RULE`); levels must reconcile. Every duplicate stays in
  the audit (`.rv_completion_dups`: kept, same_values, same_date, reason). v0.7.0-0.8.0 kept the
  first record in file order. Community "children 12-23 m" is an aggregate count - no child age
  (verified 20 Nov 2026 against the deployed form, version of 14 May 2026, and the export; re-check
  the asset JSON at api/v2/assets/<uid>/ if the form is redeployed - the deck cites that version).
- v0.9.0 (review feedback): never remove a map or slide without the user's confirmation. Category
  scores are labelled "Mean Favorable-Response Score (%)" (never all-criteria compliance); 90/75
  colours are "Screening bands (not targets)"; blue bar over a map title (`priority = TRUE` in
  `.rv_grid`) = priority indicator; year-to-date slides carry one Observation + one Verify line
  (`.rv_obs`, no improvement / decline wording - months are cross-sectional). Annex A3 = session
  questions; A1/A3 show n/N and records not counted. Tracker status comes from optional
  `data/action_status.csv` (Issue, Status, optional Month, Verified_on), else "Awaiting
  verification". QA writes a data-quality exceptions CSV (`epi_review_dq_exceptions`) and a
  question dictionary CSV (`epi_review_question_dictionary`).
- v0.10.0 (user request): 26 slides. Slide 4 = "Districts reached by each checklist" (3 district
  maps, `.rv_m_reach`, v6 slide 4 restored). The year-to-date part opens with "Checklists by year
  and checklist type" (`.rv_m_years`, manifest period `all` = every record up to the end of the
  report month, `ctx$data_all`; report year labelled partial; Verify line names historic-file years).
- v0.11.0 (user-confirmed): 25 slides. The one-map "Reporting presence and district gaps" slide is
  removed; slide 3 (`.rv_m_reach`) has 3 maps (one per checklist) with its 3 classes (checklist this
  month / none this month, earlier this year / none since January), a class table per checklist +
  "Any checklist" row (`.rv_reporting`), and the largest gaps. Findings / tracker cite `district_reach`.
  v0.11.2 (user): no legend chips on that slide - the coloured table headers are the map key; headers
  name the unit ("Checklists submitted in Oct" = forms vs "Districts with a checklist in Oct" etc.).
- v0.11.3 (review): counts of forms are "submitted checklists", never "visits", in slide text. The
  completion slide reconciles submitted HC checklists -> facility-months (repeat submissions set
  aside) -> counted + none planned + planned blank; QA checks both identities. The monthly and
  by-year activity charts carry small white value labels.
- v0.12.0 = user-approved release of that review round (25 slides). The validation .md lists the
  round's changes. QA cross-checks figures against the v6 deck only when
  `outputs/presentations/Deck_B_EPI_Integrated_v6_Oct2026.pptx` exists (it was removed from
  outputs on 21 Nov 2026, put back for the final review); otherwise they are skipped and the report
  says so.
- v0.13.0 (user): the action tracker hides "Accountable function", "Target" and "Verification
  status" for now (`.RV_TRACKER_HIDDEN`; empty it to show them again); headers come from
  `.RV_TRACKER_HEAD` (#, Finding, Where, What to verify, Evidence needed to close, Source slide).
  The tracker's # has no colour (the old red / amber was fixed per row, no rule). Question annexes
  are titled "... questions: % favourable answers by region" (never "exact values") and use
  "Left out of N" (blank / n/a), not "Not counted".

## Versioning

Same as AFP_ZeroDose: PATCH = fixes/wording; MINOR = new page/slide/feature or anything that can
change numbers; MAJOR = breaking. Bump `VERSION` + `DESCRIPTION`, add a dated `CHANGELOG.md`
entry, run `Scripts/90_EPI_CHECK.R`.

## Gotchas

- Write R scripts as files. Inline `Rscript -e` mangles backslashes in regexes (can even crash R).
- Kobo export can take ~1 minute; the app blocks while it runs (single R process).
- Kobo repeats the header "Name and Quantiry of the vaccine ?"; the reader renames the second one
  to `..._1` (as the old Power Query did).
