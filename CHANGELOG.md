# Changelog

## v0.18.0 — 2026-12-27

Numbers change: historic-only visits from one file were decoded with misaligned columns.
- `data/Historic/Routine EPI Dashboard _ KOBO.xlsx` (XML-named Kobo export, Jul 2024 - 2026):
  `.epi_kobo_xml_map()` paired its XML column names to `epi_health_indicators$column` /
  `epi_session_indicators$column` by table row position. Those tables gained rows ahead of
  existing ones for the v3 indicator expansion (`catchment_map`, `target_population` before
  `microplan`; `session_trained`, `contact_person`, `duration_3h`, `supplies`, `expired` before
  `vvm`) without the positional XML-name lists being updated, so every health indicator from
  `microplan` onward and every session indicator from `vvm` onward (incl. the two messages and
  `imm_cards`) was silently reading the wrong question's answer for visits in that file that are
  not also in the live export (`90_EPI_CHECK` check 12 caught it after a routine data refresh).
  The map is now keyed by indicator `key`, immune to future row insertions (`epi_historic_version`
  bumped to "5" to rebuild `app_data/historic_raw.rds`).
- Automatic update (v0.17.0) showed a blocking "Updating data from Kobo" modal on open; on Posit
  Connect Cloud, where a restart resets `app_data` to the last-deployed snapshot, every visitor
  after a restart hit this wait screen. It is now a small dismissible notification and the
  dashboard stays usable with the current data while the download runs in the background, like
  the Refresh button already did.

## v0.17.1 — 2026-12-08

User review of the online charts and the Meer Ali deck (deck A). Layout only, no numbers change.
- Online charts: region names under the Yes/No and coverage bars are shortened to B, C, E, N,
  NE, S, SE, W (user; the full names ran into each other on narrow cards and PNG downloads); the
  hover still shows the full name (`epi_region_short`). Province names stay in full and turn
  only when they do not fit (the labels were forced flat up to 8 bars). Bar % labels stay
  horizontal (were turned on to narrow bars) and the legend sits above the bars (it overlapped
  the 100% bars in PNG downloads).
- Deck A, region names: PowerPoint showed only every other region under the Yes/No bars. Labels
  now stay flat when they fit and are turned 45 degrees (90 for many provinces) when they do not,
  so every name shows (`.epi_ms_cat_labels`).
- Deck A, white borders: bar, pie and legend-key outlines are 0.5 pt (were 2 pt white), so the
  legend keys and thin No segments keep their colour. The Yes/No chart sits a little higher.
- Deck A, tables: tables fill their area (columns scaled to the width; were only shrunk) and the
  font steps down so every row fits above the footer - the Health center and Session summary
  tables ran off the slide. Overview tables are 5.2 in wide so they stay inside the slide frame.
- Deck A, "Coverage by region and marker": more space between regions, the antigen bars of one
  region still touch (user); the axis stops at 100% (went to 120%).

## v0.17.0 — 2026-12-07

User request: keep the data fresh on Posit Connect Cloud without anyone pressing Refresh.
- Automatic update from Kobo: when someone opens the app and the last Kobo download is more than
  48 hours old, the visitor sees "Updating data from Kobo" while the EPI_BACKUP export downloads in
  a background R process (`callr`, new dependency); the app keeps answering other visitors. When it
  finishes every open page switches to the new data; visitors after that use it until it is 48
  hours old again. They can close the dialog and keep using the current data meanwhile. A failed
  download (Kobo down, 404...) leaves the current data, shows a warning and is not retried for 30
  minutes. Only one download at a time (per process; a lock file across processes).
- Admin > Session and data settings: "Update from Kobo automatically ... older than (hours, 0 =
  off)", default 48 (`EPI_AUTO_REFRESH_HOURS`, 0-720). Admin > Data status shows when the next
  update is due and the last automatic attempt. Starts, results and failures go to the activity log.
- Every open session now reloads `app_data/kobo_cache.rds` when it changes, so a "Refresh from
  Kobo" by an administrator also reaches the other open sessions (before: only the admin's).
  The Refresh button tells the admin when an automatic update is already running.
- Header status shows "updating from Kobo..." while a download runs; Help and Data pages explain it.
- `Scripts/90_EPI_CHECK.R` (35 checks): setting, data age, background job with test workers (one at
  a time, lock, failure, 30-minute wait); the app test runs with the automatic update off.

## v0.16.1 — 2026-11-22

User request: keep the tips file out of the data folder.
- The knowledge tips moved from `data/epi_tips.csv` to `app_data/epi_tips.csv` (`epi_tips_file()`;
  `EPI_TIPS_FILE` still overrides). `app_data` is git-ignored but deployed, so the tips go to
  Posit but not to git. Admin page note and docs updated; tips unchanged (144).

## v0.16.0 — 2026-11-21

User requests: knowledge tips instead of the announcement; province drill-down; settings fix.
- "Did you know?" knowledge tips replace the v0.15.0 announcement banner (removed with its setting
  and `EPI_ANNOUNCEMENT`). `data/epi_tips.csv` holds 144 short facts (id, category, tip, source,
  active) in 29 categories - vaccine basics, cold chain, VVM, multi-dose vials, injection and
  vaccine safety, the vaccine-preventable diseases, schedule, equity / zero-dose, communication,
  planning, monitoring, supervision, vaccine management, history. Each cites a WHO / GPEI / IA2030
  source; `active = FALSE` switches a tip off. A random set (default 4) is shown under the menu
  at every visit; "More tips" draws others; "x" hides them for the visit. Admin card: show / hide,
  1-6 tips at a time, counts by category, CSV download (`EPI_TIPS`, `EPI_TIPS_N`). Shown as plain
  text. The tips should be reviewed by the EPI technical team before public use.
- Drill-down (user: a region filter should show provinces): Auto grouping is now by province when
  one region OR any province is selected (`epi_geo_level(choice, regions, provinces)`), in the app
  and both decks. Deck B: "District reporting presence by {geo} and month" (province rows, lowest
  province in the observation), supervision "Lowest province", tracker "Where" (outreach
  completion and mobile supervision by province), YTD verify line. App Home: "Responses by month",
  "Checklists by ... and type" and the monthly lines follow the same level, titles included.
  `epi_region_month_table()` / `epi_district_region_month()` take `by`. National deck unchanged.
- Fix: a `# comment` after a value in `.Renviron` (e.g. `EPI_HELP_ACCESS=admin   # Help page`) was
  read as part of the value, so the setting fell back to its default (Help stayed public). Settings
  variables now ignore trailing comments, quotes and spaces (`.epi_env`; not used for
  ADMIN_PASSWORD). `.Renviron.example` puts comments on their own lines.
- `Scripts/90_EPI_CHECK.R` (34 checks): tips file and settings, tips in the app session (count,
  More tips, hide), geography rule with provinces, province rows adding up to the region.

## v0.15.0 — 2026-11-21

Admin page: more controls (user request: items 2, 3, 4, 5, 7 of the suggestions).
- Data status (administrators): last Kobo download and its age, records per checklist, latest
  visit date, raw exports kept, data source, historic files loaded; flagged amber when the data is
  older than N days (default 7, setting / `EPI_STALE_DAYS`).
- Page visibility: Data, PowerPoint and Help can each be "Administrators only" or "Everyone"
  (replaces the v0.14.0 Data-access card; Data stays administrators-only by default, PowerPoint
  and Help public). Hidden pages are not in the page for the public; the server inserts them per
  session. PowerPoint hidden also hides the per-page "Export this page to PowerPoint" buttons and
  refuses the deck downloads. Variables: `EPI_DATA_ACCESS`, `EPI_PPT_ACCESS`, `EPI_HELP_ACCESS`.
- Automatic administrator sign-out after N minutes without activity (default 30, setting /
  `EPI_ADMIN_IDLE_MIN`); the browser reports activity at most every 30 s.
- Announcement banner: plain text (up to 300 characters), information or warning style, shown
  under the menu on every page for every visitor (setting / `EPI_ANNOUNCEMENT`).
- Activity log (`app_data/activity_log.csv`, last 5000 rows): sign-in, failed sign-in, lock-out,
  sign-out (manual / automatic / browser closed), refresh from Kobo, data and deck downloads
  (including refused ones), setting changes. Admin page shows the latest 200 and downloads the
  CSV. Stores the first 8 characters of the session id only - no names or IP addresses.
- On Connect Cloud, settings and the log saved by the app are lost on restart / redeploy; the
  Admin page says so and names the variables to set. `.Renviron.example` lists them.
- `EPI_ADMIN_SETTINGS` / `EPI_ACTIVITY_LOG` override the file locations (used by the checks).
  `Scripts/90_EPI_CHECK.R` (33 checks): settings precedence and limits, the log, and in the app
  server: 5 wrong passwords lock sign-in, sign-in, saving page visibility and the announcement,
  and the idle sign-out.

## v0.14.0 — 2026-11-21

Admin: control who sees the raw data (user request).
- New Admin card "Data access" (administrators only): Data tab for "Administrators only (hidden
  from the public)" or "Everyone (public)". Default = administrators only. Saved in
  `app_data/admin_settings.rds`; every open session picks the change up within a few seconds. On
  Connect Cloud a saved setting is lost on restart / redeploy, so the variable `EPI_DATA_ACCESS`
  (admin / public) sets the default (documented in `.Renviron.example` and on the Admin page).
- The Data tab is no longer part of the page: the server inserts it only for users allowed to see
  raw records and removes it again (e.g. when an administrator signs out or access is switched to
  administrators only). Server-side guards: the record table and the Excel download refuse a user
  without access even when requested directly (tested: direct download URL returns an error).
- Admin page: new status tile "Data tab (raw records)"; role descriptions updated.
- Sign-in: 5 wrong passwords lock sign-in for 10 minutes (per session).
- Help page: Data tab access explained. `Scripts/90_EPI_CHECK.R`: setting precedence and the
  public / administrator access to the record table (32 checks).

## v0.13.0 — 2026-11-21

User requests after the final review with the v6 deck; no figure changed.
- Action tracker: "Accountable function", "Target" and "Verification status" hidden for now
  (`.RV_TRACKER_HIDDEN`; still built, status still read from `data/action_status.csv`). Title
  "Action tracker: follow-up for each finding", kicker "Follow-up actions". Headers in plain
  language: #, Finding, Where (this month's figures), What to verify, Evidence needed to close,
  Source slide, with a one-line definition under the table. The red / amber fills on the priority
  number were fixed per row with no rule behind them and are removed; # = the finding's number on
  the executive slide (same order). Executive-slide footer updated (no owners mentioned).
- Question annexes (health-center and session): title "... questions: % favourable answers by
  region" instead of "(exact values)"; column "Not counted" renamed "Left out of N" ("none" when
  nothing is left out); the note defines %, n / N, blank and n/a.
- QA: checks the hidden columns, the new headers and the annex titles.
- Folder clean-up: old pilot decks (v1-v5, management / map-annex exports, early deck A / named
  builds), old slide renders (outputs/render_v5*, render_v6*) and intermediate code backups removed;
  9 unused functions removed from R/ (.rv_lines, .rv_scoring_defs, .rv_map_head, .rv_excluded_txt,
  epi_text_on, epi_yn_matrix, epi_yn_trend, epi_coverage_trend, epi_yn_month_matrix).

## v0.12.0 — 2026-11-21

Release of the second review round (v0.11.1 - v0.11.5); Deck B v7, 25 slides, user-approved.
Minor bump because v0.11.3 added slide content (reconciliation line, chart value labels); no
figure changed in this round.
- Validation report (`Deck_B_EPI_Integrated_v7_<Mon><YYYY>_Validation.md`): new section "Changes
  for the second review round" (child age, districts-reached wording / key, completion
  reconciliation, "submitted checklists", movable shapes); slide-mapping text for the
  districts-reached slide updated (no separate legend); duplication log notes the two elements
  replaced in v0.11.2 / v0.11.3 (no map or slide removed).
- QA reports whether the v6 reference deck (`outputs/presentations/Deck_B_EPI_Integrated_v6_Oct2026.pptx`)
  was found. Without it the v6 cross-checks are skipped (not failed); the report now says so.

## v0.11.5 — 2026-11-21

Fix (user: text boxes still could not be moved after v0.11.4).
- Root cause: officer writes shapes without a geometry (`<a:prstGeom>`). As placeholders they
  borrowed it from the layout; as plain text boxes (v0.11.4) they had none, so PowerPoint drew no
  frame to drag and only the text could be selected. `epi_free_shapes()` now gives every text box
  and picture without one a rectangle geometry (as PowerPoint's own text boxes have). Nothing on
  the slides moves. QA checks that no shape or picture is left without a geometry.

## v0.11.4 — 2026-11-21

Fix (user report: text boxes could not be moved in PowerPoint).
- officer::ph_location() wrote every free-placed text box, picture, table and chart as an untyped
  placeholder (`<p:ph/>`, "no grouping" lock). PowerPoint treated them as body placeholders of a
  layout that has none (autofit button, inherited hanging indent on wrapped lines, hard to move).
  New `epi_free_shapes()` turns them into ordinary shapes (text boxes marked as text boxes) just
  before saving, in both decks. Template title / body placeholders are untouched. Wrapped second
  lines no longer indent by a few points; content and positions are unchanged. QA checks that no
  untyped placeholder is left.

## v0.11.3 — 2026-11-21

Review feedback + user request; no numbers changed.
- Outreach / mobile completion slide (High): a line under the tiles reconciles the submitted
  health-center checklists with the facility-months (452 submitted -> 444 facility-months: 8 repeat
  submissions of a facility-month set aside, 4 identical, 4 with different values; latest with
  planned values kept). Each tile now shows facility-months = counted (planned > 0) + none planned +
  planned blank (outreach 444 = 393 + 36 + 15; mobile 444 = 106 + 284 + 54). Maps slightly shorter
  to make room; the bottom-left dedup note is replaced by the new line. QA checks both identities.
- Monthly checklist activity slide (user): small value labels inside each bar segment, as on the
  by-year slide.
- Wording (Minor): "submitted checklists" instead of visits on the by-year and monthly slides
  ("Counts are submitted checklists, not performance"; tiles "Health-center / Session / Community
  checklists"); same tile labels on the executive summary; "N checklists submitted in Oct" under the
  district-reach maps.

## v0.11.2 — 2026-11-21

Districts-reached slide (slide 3), wording and layout only, no numbers changed (user request).
- Table headers name the unit: "Checklists submitted in Oct" (forms) vs "Districts with a
  checklist in Oct", "Districts: none in Oct, some earlier this year", "Districts: none since
  January" (the old "Checklists (Oct)" / "Checklist in Oct" looked alike but counted different
  things).
- Map legend chips removed (user's choice): the coloured table headers are the map key. A line
  above the table says so ("Map colours = table header colours. Checklists = forms submitted;
  other columns = districts (400 in scope)"); the red-is-a-reporting-gap line stays.

## v0.11.1 — 2026-11-20

Review recommendations (wording only, no numbers changed).
- Child age (community slide, definitions, data-quality report): verified against the deployed
  Kobo form (asset definition via the Kobo API, version deployed 14 May 2026: 154 rows, no repeat
  group, no age / Age_Months field; community section = aggregate counts "children checked aged
  12-23 months" + antigen totals) and the EPI_BACKUP export (144 columns, no age column). The
  older form versions (129 since Sep 2024) are not readable without an API token. Wording now
  cites the deployed form; QA checks the export header for an age column.
- Districts-reached slide: "Red = no checklist submitted (a reporting gap), not poor EPI
  performance" beside the legend; footer says colours show submission, not performance.

## v0.11.0 — 2026-11-20

Request (user-confirmed removal): drop slide 3 and put its content on the districts-reached slide.
- Removed "Reporting presence and district gaps" (one combined district map, 3 tiles, table,
  gaps). Deck 26 -> 25 slides; Overview = slides 1-3.
- Slide 3 "Districts reached by each checklist": the 3 maps (health center, session, community)
  now use the same classes as the removed slide - checklist in the report month / none this
  month (some earlier this year) / none since January - with one shared legend. Below: a table
  with checklists and districts (n, %) per class for each checklist type plus "Any checklist"
  (the removed slide's tiles), and the largest gaps this month (provinces, no-checklist provinces).
- Executive findings and the action tracker now cite this slide. No calculation changes.

## v0.10.1 — 2026-11-20

- Deck B slide 16 (checklists by year): small value labels (8 pt, white) inside every bar
  segment; footer note reads "2026 covers Jan-Oct only". No numbers changed.

## v0.10.0 — 2026-11-20

Request: add two Deck B slides, all other slides unchanged (deck 24 -> 26 slides).
- Slide 4 "Districts reached by each checklist" (restored v6 slide 4, module `.rv_m_reach`):
  3 district maps (health center, session, community), blue = at least one visit in the report
  month; districts reached / districts in scope and visits per checklist (Oct 2026: 225 (56%),
  101 (25%), 94 (24%); 452 / 156 / 158 visits). Overview part is now slides 1-4.
- Slide 16 "Checklists by year and checklist type" (module `.rv_m_years`), first slide of the
  year-to-date part: same layout as the monthly activity slide, by calendar year, all records
  up to the end of the report month (new manifest period `all`; report year marked partial,
  e.g. "2026 (Jan-Oct)"). Observation = report-year count and highest / lowest full year;
  Verify = counts are visits captured, years from historic files are named, partial year.
- Year-to-date divider text mentions the yearly slide. QA: figure checks for both slides,
  position checks, content-slide range 21-23. No calculation changes on other slides.

## v0.9.0 — 2026-11-20

Request: apply the 11-point analytics review feedback; no map or slide removed without
confirmation. User decisions: dedup = latest submission with values; keep all 8 antigen maps
(emphasise 4); single deck (no compact export); combined safety map stays removed.

**Numbers that change**
- Duplicate facility-months (8 pairs in Oct 2026): authoritative record is now the latest Kobo
  _id with planned values (was: first record in file order). National outreach 6,371/6,851 ->
  6,395/6,877 (93% both); mobile 1,148/1,223 -> 1,173/1,250 (94% both). Samangan "Dehi" now
  counts the 30/30 record instead of the blank one. Levels still reconcile.

**Deck B (24 slides = 20 content + 4 dividers; nothing removed)**
- Category scores labelled "Mean Favorable-Response Score (%)", stated as not all-criteria
  compliance (health-center and session maps, trend tables, definitions).
- New annex A3: session questions by region with n/N and records not counted; A1 gains the
  "Not counted" column (blank / not applicable).
- Map and trend legends labelled "Screening bands (not targets)".
- Blue bar marks priority indicators: readiness, defaulter follow-up and vaccinator training
  (slide 6); administration/safety and readiness (slide 9); the 6 priority safety items (slide
  10); Penta-3, Measles-1, BCG and card (slide 12, now in a larger top row; all 8 maps kept).
- Slide 6: training 366/452 with assessments and blanks stated; lowest Badakhshan 8/17 (47%).
- Slide 10: AEFI awareness muted and marked "separate, not in the 14"; the expired-vaccine
  session is named (Hilmand, Kajaki CHC, 17 Oct).
- Slides 15-19: one Observation and one Verify line each (figures from the slide's own helper);
  wording avoids improvement / decline claims (months are cross-sectional).
- Action tracker: "Verification status" column (optional data/action_status.csv, else
  "Awaiting verification"); register A2 shows the Kobo _id and the status line.
- Definitions slide rewritten for the above, plus a note that child age is not collected.

**QA / outputs**
- 03_review_deck_qa.R: 189 checks (new: labels, bands, observations and their figures, wording,
  denominators, AEFI separation, status, annex values, independent dedup). Writes
  `Deck_B_v7_data_quality_exceptions_<Mon><YYYY>.csv` and `Deck_B_v7_question_dictionary_<Mon><YYYY>.csv`;
  the validation .md has a change list and a data-quality summary.
- 90_EPI_CHECK.R: completion helper test uses the new dedup rule.

## v0.8.0 — 2026-11-20

Request: the "Priority vaccine-safety exceptions" slide is hard to explain - redesign without
duplication or skip it.

**Deck B (23 slides = 19 content + 4 dividers)**
- The combined exception map slide is removed. Its content moves into the 8th cell of the
  safety-practice slide (now "Vaccine-safety practices by province"), which already maps each of the
  7 items: "Sessions to follow up" = 14 of 156 sessions with a problem in at least one of the six
  priority items (all but AEFI), expired vaccine 1 (Hilmand), VVM 3/4 0, verify first (3+ sessions)
  Ghor 3/19, Hilmand 2/11, Badakhshan 1/6, low-sample provinces listed, not ranked; reference to
  annex A2 (facility and date of every flagged session).
- Executive findings, action tracker, session-quality note and annex A2 now point to that slide.
  No figure changes: same `.rv_safety` / `.rv_safety_priority` helpers and rules.
- QA: safety figures checked on the merged slide; new check that no separate combined map slide exists.

## v0.7.0 — 2026-11-20

Requests: show how the three checklists are differentiated (chosen: divider slides); apply the
review feedback while keeping the full map grids.

**Deck B (24 slides = 20 content + 4 dividers)**
- Parts: Overview (1-3), Health-center checklist (4-7), Session checklist (8-11), Community
  checklist (12-14), Year to date and actions (15-22), Technical annex (23-24). One divider slide
  per part (checklist colour, what the checklist assesses, assessments / districts / provinces in
  the month, the slides in the part). The cover lists every part with its slide range. Kickers name
  the checklist ("Health-center checklist | October 2026"). All numbers follow the manifest.
- Session completion (slide 5): **number change** - one deduplication rule at every level: a
  facility-month (District Code + facility + year + month) counts once (first record kept) before
  splitting by region / province, so provinces and regions add up to the national total (outreach
  6,371/6,851; mobile 1,148/1,223). National values unchanged; five provincial values move by
  < 0.3 points (Hirat, Kandahar, Uruzgan outreach; Uruzgan, Zabul mobile). Dropped duplicates are
  written to Deck_B_v7_duplicate_facility_months.csv (3 of 8 pairs differ: Samangan Dehi first
  record blank; Uruzgan BHC and Kandahar Nazo Ana two visits with different values - verify).
- Health-center slide: the two supervision averages are no longer mapped (slide 7 maps the four
  indicators); vaccinator trained in the last 12 months is mapped instead (366/452, 81%; lowest
  region BADAKHSHAN 47%; valid Yes/No answers, not a staff census). Priority maps on the top row.
- Session and community grids: priority maps first (administration / safety, readiness, caregiver
  communication; Penta-3, Measles-1, BCG, vaccination card).
- Community age range: the form stores one count of "children aged 12-23 months" per assessment;
  no child-level age exists, so 24-month-old submissions cannot be identified. Reported in the
  validation file; no value changed (antigen count > children checked: 0 assessments).

## v0.6.0 — 2026-11-20

Requests: (1) the v0.5.0 deck left out maps that were in v6 - replace each table with the
provincial maps instead (like the v6 "Health-center performance by province" slide replacing
"Health-center performance by thematic category"); (2) one deck with all slides, no second export.
No number changes.

**Deck B v7 (20 slides, one deck)**
- Health center: the thematic table is replaced by the 8 category maps (national score and lowest
  region in each map title).
- Supervision: 4 tiles (rate, n/N, period) above the 4 provincial maps (PEMT / NGO outreach,
  PEMT monthly / NGO quarterly mobile), lowest region under each.
- Session quality: the 5 category maps (labels below 90%; provinces with an expired-vaccine / VVM
  observation starred) + the weakest administration / safety / readiness questions.
- Safety: combined exception map (unchanged) followed by the 7 safety-item maps (back from the v6
  annex), provinces with an unfavourable session labelled n/N.
- Community: the 8 antigen maps (national %, n/N, lowest province 10+ children) with the
  Measles-2 caveat, P1-P3 difference and negative-difference note.
- Annex = tables only: A1 all 22 health-center questions by region (exact values, n/N);
  A2 register of every flagged safety session.
- Removed: management-only export, the separate "full technical map annex" export
  (`epi_build_map_annex()` and its helpers) - all those maps are now in the deck.

**App / scripts**
- PowerPoint page: one "Build EPI deck" button plus the slide list.
- `epi_build_review_deck()` has no export option; Scripts/02 `review` builds the single deck;
  Scripts/03 checks every v6 map is present (32 maps) and compares each against the v6 values.

## v0.5.0 — 2026-11-20

Request: redesign deck B (v6 integrated deck, 29 slides) to ~19-21 slides: fewer duplicated
charts / maps, selected tables replaced by provincial maps, new order (finding -> geography ->
implication -> action), one manifest for both exports. No number changes: every figure uses the
v6 calculation rules (checked by Scripts/03_review_deck_qa.R).

**Generator**
- New `R/epi_deck_review_v7.R`: `epi_review_manifest()` lists the slides as named modules
  (id, section, title, module, period, map type, indicators, v6 source slides, main / annex).
  `epi_build_review_deck(export = "integrated" | "management")` builds both decks from it; each
  module adds one slide, so slide numbers and every "see slide / annex" reference are computed.
  The function returns the manifest (with slide numbers) and a log of the modules' map-selection
  decisions as attributes.
- One helper per figure shared by every slide that shows it: facility-month completion,
  priority safety exceptions (overall, by province, eligible / low-sample priorities), province
  frames for maps, map classes (valid band / low sample / not applicable / no observations).
- `R/epi_deck_review.R` keeps the look and the reused slides; obsolete v6 slide functions removed
  (v6 file kept in archive/code_v6/). `epi_build_map_annex()` (all v6 maps) is kept.
- New `Scripts/03_review_deck_qa.R`: builds both decks, rechecks figures and every provincial map
  against the v6 formulas, single-region / no-data / management-only builds, navigation
  references; writes manifest, v6 -> v7 mapping, build log, QA results and a validation report.

**Deck B v7 (21 slides integrated, 17 management-only; was 29)**
- Main: title; executive findings (tiles + five findings with the decision and evidence slide);
  reporting presence (district map + districts by checklist type); outreach / mobile completion
  (two maps + national KPIs); health-center readiness and defaulter follow-up (two maps; planning,
  cold chain, recording, proximity as KPIs); supervision (four indicator tiles with n/N and period
  + two mobile maps); session quality (maps only where geography adds information + national
  scores + administration / safety questions); safety exceptions (map + 156 / 14 / expired / VVM
  tiles, eligible priorities ranked, low-sample provinces listed separately); community status
  (Penta-3 and Measles-1 maps, Measles-2 caveat, negative P1-P3 difference flagged); reasons;
  YTD overview + monthly activity; district presence by region x month; three trend tables;
  action tracker (geography with n/N, evidence slide column); definitions.
- Technical annex A1-A4: health-center questions shown only as national scores (question x
  region table); outreach supervision maps; individual safety-practice maps (items with 2+
  exceptions) + register of every flagged session; additional antigen maps (antigens with the same
  provincial pattern as Penta-3 / Measles-1 are not mapped; table states why).
- Province labels larger; provinces with an expired-vaccine / VVM observation are starred on the
  session-quality maps (a high composite score does not clear them).

**App**
- PowerPoint page: deck B card describes v7, shows the slide manifest, and has a "Full technical
  map annex (all v6 maps)" download for technical users.

## v0.4.0 — 2026-11-19

Requests: (1) the Data page sometimes stays on "Downloading from Kobo..." after the data has
updated; (2) import "RI Data  2019-2026.xlsx" (some rows already imported, _id made up);
(3) Naveed Saeed EPI deck (deck B): monthly reporting trends to show provinces / districts that do
not report, no speaker notes, tables filling the slide. Numbers change for 2019-Sep 2024.

**Fix**
- Refresh button stuck on "Downloading from Kobo...": the second `on.exit()` in the refresh
  observer replaced the first one (no `add = TRUE`), so the message that re-enables the button
  was never sent. Fixed.

**Historic data**
- New file "RI Data  2019-2026.xlsx" (sheets Health / Community / Session, 55,342 rows, all
  regions, Jan 2019 - Sep 2024): 49,209 rows added; 6,030 skipped because the same visit is
  already in an earlier file (it contains the 2020-2023 East health/community rows and the
  Oct 2023 / Jan 2024 rows of "1_Power BI  EPI 2023.xlsx"); 103 skipped because the visit is
  already in Kobo (Sep 2024, when both were in use).
- Duplicates across sources are now found by the visit, not only the _id: same checklist, date,
  district, facility and answers. A row is skipped when it is in the live export or in a file
  read earlier (file-name order). The Data page lists, per file, rows read / already in Kobo /
  already in an earlier file / added.
- Region codes NE, SE, SR in old sheets are taken from the province (NORTHEAST, SOUTHEAST, SOUTH);
  "Kundoz" -> Kunduz. Malformed Day/Month/Year values no longer stop the file from loading (the
  row has no date and is left out, as before).
- Start date (EPI_START_DATE) default 2020-01-01 -> 2019-01-01, so 2019 shows.

**Naveed Saeed EPI deck (deck B, was "management review deck")**
- Renamed in the app, the cover and the file name (Naveed_Saeed_EPI_Deck_*.pptx). Footer:
  "Routine EPI Supportive Supervision · NS EPI deck | period | slide note"; "All regions" is no
  longer repeated there (a region / province selection still is).
- Reviewed for action (25 slides for all regions, was 23 in v0.3.0):
  - New "Action points" slide after "At a glance", built from the data: provinces with no
    checklist, provinces missing session / community checklists, districts with no checklist
    (largest gaps, and districts with none since January), health-center and session indicators
    below 75% with the regions / provinces that are red, community coverage below 75%
    (Penta-3, Measles-1, Measles-2) and drop-out of 10% or more. Each row says where and what to
    do (one action text per indicator).
  - New "Districts with no checklist in <month>": every province (reporting / not reporting,
    names; * = none since January), 17 provinces per slide (34 provinces = 2 slides).
  - New "Districts reporting by region and month" (count and % of the region's districts).
  - "Reporting compliance by region" (Part 1) now counts districts, not provinces: per region,
    districts with at least one health-center / session / community checklist in the month, and
    with any checklist, out of the region's districts in the boundary file (400 in all); same
    red -> white -> blue shading as the region x month slide. "No checklist at all" provinces kept.
    (The app's Home page still shows the province version.)
  - New "Maps" section at the end (report month, before the definitions; on trial): districts
    with a checklist (reported / none this month / none since January, with counts and the
    provinces with most districts missing), health-center and session score by province
    (average % Yes of the indicators, RAG, lowest provinces with their weakest indicator),
    Penta-3 coverage by province (provinces with >= 10 children; lowest with Measles-1 and
    drop-out). Builds take ~1 minute longer because of the maps.
  - Order for the flow: Part 1 = glance, action points, then reporting (maps -> region table ->
    district names), then performance. Part 2 = reporting (region x month -> province x month),
    then one checklist at a time (health center by month + scorecard, session by month +
    scorecard, community coverage by month + reasons), provinces needing attention.
  - "Provinces needing attention" adds months with no checklist and the weakest health-center
    indicator per province.
  - Removed: "Reporting compliance by month" and "Key indicators by month" (line charts; the
    month-by-month tables show the same with names).
  - Districts expected = all 400 districts of the boundary file in the selected regions,
    matched on District Code.
- Speaker notes removed from every slide, in this deck and in the dashboard deck (deck A).
- Part dividers redesigned: the period in large type ("October 2026", "January - October 2026"),
  with "Last month" / "Year to date" in small capitals underneath.
- Tables are stretched to the content width (12.3 in, ~92% of the slide); rows grow to use the
  height; tables stretched a lot get a 2 pt larger font.

## v0.3.0 — 2026-11-18

Request: import the historic data in data/Historic (old Kobo export, and the 2022-2023 Excel
dashboard), drop duplicates by _id, flag it as historic. Numbers change for any selection that
includes years before 2025.

- New `R/epi_historic.R`: every .xlsx in data/Historic is read on load and refresh, turned into
  rows with the live export's column labels, and added to the Kobo data. Rows whose _id is already
  in the live export are skipped (live wins); duplicates inside a file are dropped by _id. Read once,
  then cached in app_data/historic_raw.rds until a file changes.
- "Routine EPI Dashboard _ KOBO.xlsx" (Kobo XML column names, Jul 2024 - Aug 2026): all 24,945
  rows are still in today's Kobo export with identical values (checked by _id), so it adds 0 rows
  now. It is kept as a fallback in case Kobo drops old submissions.
- "Dashboard of Routine EPI 2022-2023.xlsx" actually covers Jan 2020 - Dec 2023, East region
  (Kunar, Laghman, Nangarhar, Nuristan): 2,662 health-center, 2,619 session and 2,454 community
  rows added (answers 1 = Yes, 2 = No; 15 health rows and 1 community row have no valid date and
  are left out; 55 community rows identical to another row except _id were dropped as double
  entries). The old form was one combined checklist:
  - Health center: all 9 indicators.
  - Session (visits where a session was seen): only tally sheet, immunization cards and the two
    messages; the other 6 session questions did not exist and stay blank.
  - Community: children checked + the 13 markers (the marker columns had no header; they follow
    the Kobo order, confirmed by Penta-3 <= Penta-1 etc. in > 98% of rows). No reasons.
- "1_Power BI  EPI 2023.xlsx" (all regions, no _id: ids = row number, exact duplicate rows
  dropped): Health sheet Jan 2024 (552 health-center rows, 8 without a valid date), "Supervision
  Session" sheet Oct 2023 (149 session rows: 8 of the 10 session questions; its single "deliver
  communication messages" question is not the two Kobo messages, so those stay blank; 17 exact
  duplicates dropped), Community sheet Jan 2024 (193 rows, markers matched by header). No overlap
  with Kobo (starts Jul 2024) or the 2020-2023 file. When a file has its own Session sheet, no
  session rows are derived from its Health sheet.
- Every sheet named Health / Community / Session in an old dashboard file is read, with columns
  matched on header text; a new or changed file in data/Historic is picked up on the next app start
  (the cache stores a signature of the files).
- Start date (EPI_START_DATE) default 2025-01-01 -> 2020-01-01, so the history and Jul-Dec 2024
  from Kobo show. The Year filter still opens on the current year, so default views do not change.
- Flag: a `Source` column on every record ("Kobo" or "Historic (<file>)"), shown on the Data page
  and in the Excel download; an amber note under the filters when a selection includes historic
  records; the Data page lists rows read / added per file; both decks' source line adds
  "+ N historic records" when they include any.
- If the cache is from an older version, it is now rebuilt from the last raw download in
  archive/ (no need to refresh from Kobo after an upgrade).

Verified: `Scripts/90_EPI_CHECK.R` (25 checks pass, 5 new: decoding, historic rows flagged, every file read, no
duplicate _id, Kobo historic file = live export for the same _id).

## v0.2.1 — 2026-11-18

Requests: blank space on the Data page; a label under each coverage bar, with years side by side
when several are selected; make the compliance denominator clear. No numbers change.

- Data page: short column headers on screen (the long Kobo question texts made the header row
  very tall and left a blank band); the Excel download keeps the full question text.
- Community "Overall coverage by marker" (app and dashboard deck): one bar per marker with its name
  under the bar and the % on top; years side by side when more than one year is selected (current
  year dark blue, earlier years lighter).
- Compliance by region (Home and management deck): cells read "6 of 8 (75%)"; the denominator
  column is labelled, with a note: denominator = provinces of the region in the boundary file
  (34 for Afghanistan), numerator = provinces with at least one checklist of that type in the month.

Verified: `Scripts/90_EPI_CHECK.R` (20 checks pass); chart, table and both slides rendered.

## v0.2.0 — 2026-11-18

Request: last month analysis first, then the current year with month-wise trends, and tracking of
compliance; the pages should show the current year by default.

**App**
- Year filter starts on the current year (Reset also returns to it).
- Home: "Last month" card (last complete month: checklists by type with change vs the previous
  month, provinces reporting, reporting compliance by region) - uses the region/province filters
  only. Then the selected period: compliance by month (share of provinces reporting each
  checklist type) and a province x month grid (red = no checklist, amber = fewer than 5).
- PowerPoint page: "Report month" for the management review deck (default: last complete month).

**Management review deck (restructured, 23 slides for all regions)**
- Part 1, last month: at a glance (vs previous month), reporting compliance by region, districts
  reached, health-center and session scorecards, community coverage by region.
- Part 2, year to date (January to report month): key numbers and findings, checklists per month,
  compliance by month, province x month grid (split over slides, whole regions), health-center /
  session indicators by month, community coverage by month (+ drop-out), trend lines, YTD
  scorecards, reasons, provinces needing attention, definitions.
- The deck ignores the Year/Month filters; period = report month and its year to date.
- Rankings and the region x month slide were dropped (covered by the month-wise tables and grid).

**Compliance definition (new)**: a province complies in a month when it has at least one checklist
of that type; provinces expected = all provinces of the selected regions in the boundary file.

Verified: `Scripts/90_EPI_CHECK.R` (18 checks pass), both decks rendered in PowerPoint.

## v0.1.0 — 2026-11-18

First version. Replaces the Power BI report `Routine_EPI_Dashboard.pbix`, which read the Kobo
export through Excel/Power Query, with a Shiny app that downloads the Kobo export directly.

**Data**
- "Refresh from Kobo" (Data page only) downloads the public EPI_BACKUP export
  (`.../export-settings/esKvGvapbsM4y4zohJ2AuRL/data.csv`); handles Kobo's 503 + Retry-After
  while the export is built. Last 5 raw downloads kept in `archive/kobo_downloads/`.
- Prepared tables cached in `app_data/kobo_cache.rds`; until the first refresh the app uses the
  Excel snapshot `data/EPI_Kobo_Data.xlsx` copied from the old Power BI folder.
- Same rules as the Power Query: checklist type split (Health Center / Session / Community),
  visits from 2025-01-01 (`EPI_START_DATE`), Yes/No % = Yes / (Yes + No), region in upper case.

**Pages**
- Home: checklists per month by type, region x month table, region x type table, regions by month.
- Health center (9 indicators), Session (10 indicators), Community (coverage by marker, by year
  and by region/province, reasons not vaccinated, coverage table), as in Power BI.
- Maps follow the project protocol: `reference/geography/afg_geography.rds` + ggplot, joined on
  District Code (all codes in the current data match).
- Data page: filtered records + Excel download.

**PowerPoint (two separate decks)**
- A. Dashboard deck (PEI template): the three dashboard pages slide by slide.
- B. Management review deck (own white 16:9 design): executive summary, reporting activity,
  geographic reach, RAG scorecards, rankings, community coverage and drop-out, trends,
  provinces needing attention, definitions.

**Differences from Power BI (deliberate)**
- The Power BI "NGO supervision" chart used the PEMT "No" measure; here NGO uses its own Yes/No.
- The last Session chart was titled "administration technique" but showed immunization cards;
  it is titled "immunization cards" here.

Verified: `Scripts/90_EPI_CHECK.R` (all checks pass), live Kobo refresh (27,898 rows, ~60 s),
both decks rendered in PowerPoint and reviewed slide by slide.
