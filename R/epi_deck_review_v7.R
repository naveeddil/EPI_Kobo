# epi_deck_review_v7.R ----------------------------------------------------
# Deck B v7 (EPI supportive-supervision deck, one deck): a manifest of named
# slide modules (main slides, then a short technical annex of tables). Each
# module adds exactly one slide. Slide numbers and every "see slide / annex"
# reference come from the manifest, so reordering or dropping a module
# renumbers the deck automatically.
#
# Principle: finding -> geographical evidence -> operational implication ->
# corrective action. The v6 tables (health-center, supervision, session and
# community by area) are replaced by grids of provincial maps, one map per
# category / indicator / antigen, with the national figure in the map title.
# Tables stay where exact values, denominators or owners matter (trends,
# tracker, annex). Calculation rules are the validated v6 ones (shared helpers
# below are used by every slide that shows the same figure).

# ---- Manifest ------------------------------------------------------------------
# id: stable module name. deck: main / annex. kicker / title: {ref} = report
# month, {ytd} = Jan - report month, {geo} = region / province. period: data
# the module gets (month = report month, ytd = Jan..report month).
# map_type: what the slide draws. v6: source slides in the v6 deck (29 slides).
epi_review_manifest <- function() {
  r <- function(id, part, deck, kicker, title, module, period, map_type, indicators, v6)
    data.frame(id = id, part = part, deck = deck, kicker = kicker, title = title, module = module, period = period,
               map_type = map_type, indicators = indicators, v6_source = v6, stringsAsFactors = FALSE)
  ov <- "Overview"; hc <- "Health-center checklist"; ss <- "Session checklist"; cm <- "Community checklist"
  yt <- "Year to date and actions"; an <- "Technical annex"
  m <- rbind(
    r("cover", ov, "main", "", "Routine EPI Supportive Supervision", ".rv_m_cover", "month", "none",
      "Period, scope, data date, contents", "1"),
    r("exec_findings", ov, "main", "Executive findings | {ref}", "Five operational findings and the decisions needed",
      ".rv_m_exec", "month", "none (KPI tiles + findings)",
      "Checklists, reporting, completion, mobile supervision, safety exceptions, Penta-3", "2-3"),
    # v0.11.0 (user-confirmed): the one-map "Reporting presence and district gaps" slide is dropped;
    # its 3-class legend, table and gaps are on this slide (one map per checklist type)
    r("district_reach", ov, "main", "All checklists | {ref}", "Districts reached by each checklist", ".rv_m_reach",
      "month", "district status by checklist (3 maps) + table",
      "Districts with a checklist this month / earlier this year / none since January, by checklist type and any checklist; largest gaps", "4-5"),
    r("div_health", hc, "main", "", "Health-center checklist", ".rv_m_divider", "month", "none (section divider)",
      "Assessments, districts and provinces reached; slides in the part", ""),
    r("implementation", hc, "main", "Health-center checklist | {ref}", "Outreach and mobile session completion",
      ".rv_m_implementation", "month", "province rate (2 maps)", "Planned, conducted, completion (outreach, mobile)", "6-7"),
    r("hc_thematic", hc, "main", "Health-center checklist | {ref}", "Health-center performance by province - {ref}",
      ".rv_m_hc_thematic", "month", "province score (7-map grid)",
      "Readiness, defaulter follow-up, vaccinator training, planning, cold chain, recording, proximity", "8, 25"),
    r("supervision", hc, "main", "Health-center checklist | {ref}", "Supervision indicators by province - {ref}",
      ".rv_m_supervision", "month", "province rate (4 maps + 4 tiles)",
      "PEMT/NGO outreach (quarterly), PEMT mobile (monthly), NGO mobile (quarterly)", "9-10, 26"),
    r("div_session", ss, "main", "", "Session checklist", ".rv_m_divider", "month", "none (section divider)",
      "Sessions observed, districts and provinces reached; slides in the part", ""),
    r("session_thematic", ss, "main", "Session checklist | {ref}", "Session quality by province - {ref}",
      ".rv_m_session_thematic", "month", "province category score (5-map grid)",
      "5 session categories; administration/safety and readiness questions", "11, 27"),
    # v0.8.0: the combined "priority safety exceptions" map (v6 12-13) is merged here: the 7 item
    # maps already show where each problem was; the 8th cell lists the sessions to follow up.
    r("safety_practice", ss, "main", "Session checklist | {ref}", "Vaccine-safety practices by province - {ref}",
      ".rv_m_safety_practice", "month", "province rate (7-map grid) + follow-up panel",
      "7 safety items (expired / VVM reverse-coded); sessions with a problem in 6 priority items; provinces to verify", "12-13, 28"),
    r("div_community", cm, "main", "", "Community checklist", ".rv_m_divider", "month", "none (section divider)",
      "Assessments, children checked, districts reached; slides in the part", ""),
    r("community_status", cm, "main", "Community checklist | {ref}", "Vaccination status of assessed children by province",
      ".rv_m_community", "month", "province vaccination status (8-map grid)",
      "8 antigens; P1-P3 difference; Measles-2 caveat", "14-15, 29"),
    r("community_reasons", cm, "main", "Community checklist | {ytd}", "Reasons reported during community assessments, {ytd}",
      ".rv_reasons", "ytd", "none (bar chart)", "8 reasons, assessment-level multi-select", "16"),
    r("div_ytd", yt, "main", "", "Year to date and actions", ".rv_m_divider", "ytd", "none (section divider)",
      "Checklists in the year; slides in the part", ""),
    # v0.10.0 (user request): checklists by calendar year, same layout as the monthly slide
    r("checklists_by_year", yt, "main", "All checklists | {years}", "Checklists by year and checklist type",
      ".rv_m_years", "all", "none (stacked bars + KPI tiles)", "Checklists by year and type (all years up to the report month); districts reached", ""),
    r("ytd_activity", yt, "main", "All checklists | {ytd}", "Year-to-date overview and monthly checklist activity",
      ".rv_m_ytd_activity", "ytd", "none (stacked bars + KPI tiles)", "Checklists by month and type; districts reached", "17-18"),
    r("district_region_month", yt, "main", "All checklists | {ytd}", "District reporting presence by {geo} and month",
      ".rv_m_district_region", "ytd", "none (heat table + observation)", "Districts with >= 1 checklist / districts in {geo}", "19"),
    r("hc_trends", yt, "main", "Health-center checklist | {ytd}", "Health-center thematic trends by month", ".rv_m_hc_trends", "ytd",
      "none (heat table)", "8 health-center categories by month", "20"),
    r("session_trends", yt, "main", "Session checklist | {ytd}", "Session thematic trends by month", ".rv_m_session_trends", "ytd",
      "none (heat table)", "5 session categories by month", "21"),
    r("community_trends", yt, "main", "Community checklist | {ytd}", "Vaccination-status trends by month", ".rv_m_community_trends", "ytd",
      "none (heat table)", "9 antigens + P1-P3 difference by month", "22"),
    r("action_tracker", yt, "main", "Follow-up actions | {ref}", "Action tracker: follow-up for each finding", ".rv_m_tracker",
      "month", "none (table)", "Five findings: where, what to verify, evidence to close (owner, target, status hidden for now)", "3, 23"),
    r("definitions", yt, "main", "Notes", "Definitions, sources, scoring and methods", ".rv_m_notes", "ytd", "none",
      "Definitions, thresholds, map classes", "24"),
    r("annex_hc_questions", an, "annex", "Health-center checklist", "Health-center questions: % favourable answers by {geo}",
      ".rv_m_annex_hc_questions", "month", "none (question x {geo} table)",
      "22 health-center questions with n/N and records not counted", "8"),
    r("annex_safety_register", an, "annex", "Session checklist", "Safety exception register (every flagged session)",
      ".rv_m_annex_register", "month", "none (table)", "Province, district, facility, date, Kobo _id, unfavourable items, verification status", "12-13"),
    # v0.9.0: question dictionary for the session category scores (added, nothing removed)
    r("annex_session_questions", an, "annex", "Session checklist", "Session questions: % favourable answers by {geo}",
      ".rv_m_annex_session_questions", "month", "none (question x {geo} table)",
      "20 session questions with n/N and records not counted", "11"))
  m$order <- seq_len(nrow(m))
  m$annex_label <- ifelse(m$deck == "annex", paste0("A", cumsum(m$deck == "annex")), "")
  rownames(m) <- NULL
  m
}

# Before -> after slide mapping (v6 -> v7) and the duplication-removal log
epi_review_v6_mapping <- function(man = epi_review_manifest()) {
  v6 <- c("Cover", "At a glance", "Action points", "Districts reached by checklist (3 maps)", "Districts with a checklist (map)",
          "Implementation table", "Completion maps (outreach, mobile)", "Health-center thematic table", "Supervision table",
          "Mobile supervision maps", "Session thematic table", "Safety KPI table", "Safety exception map",
          "Vaccination status by region (table)", "Penta-3 map", "Reasons", "YTD key numbers", "Checklists per month",
          "Districts reporting by region and month", "Health-center trends", "Session trends", "Vaccination-status trends",
          "Action tracker", "Definitions", "Annex: 8 health-center thematic maps", "Annex: 4 supervision maps",
          "Annex: 5 session thematic maps", "Annex: 7 safety indicator maps", "Annex: 8 antigen maps")
  to <- lapply(seq_along(v6), function(i) {
    hit <- man$order[vapply(man$v6_source, function(s) {
      parts <- trimws(strsplit(s, ",")[[1]])
      any(vapply(parts, function(p) { b <- as.integer(strsplit(p, "-")[[1]]); i >= b[1] && i <= b[length(b)] }, logical(1)))
    }, logical(1))]
    if (length(hit)) paste(hit, collapse = ", ") else "removed"
  })
  data.frame(`v6 slide` = seq_along(v6), `v6 content` = v6, `v7 slide(s)` = unlist(to), check.names = FALSE)
}

# ---- Shared computations (one definition per figure) ----------------------------
.RV_SAFETY_KEYS <- c("expired", "vvm", "icepacks", "safety_box", "technique", "open_vial")
.RV_CRITICAL <- c("expired", "vvm")
.RV_CLS <- c("90%+", "75-89%", "Below 75%", "Low sample", "Not applicable", "No observations")
.RV_CLS_COL <- stats::setNames(c("#CDEBD3", "#FCE8B2", "#F8C9C4", "#AEB6C2", "#D4D8DE", "#EEF0F3"), .RV_CLS)
.RV_EXC <- c("No exception", "1-9%", "10%+", "Low sample", "No observations")
.RV_EXC_COL <- stats::setNames(c("#67b97a", "#f2bd4b", "#e8635c", "#AEB6C2", "#EEF0F3"), .RV_EXC)
.RV_MIN_N <- 3L; .RV_MIN_CHILD <- 10L
.RV_HC_MAPPED <- c("Staff and community readiness", "Defaulter follow-up")
.RV_HC_SUPERVISION <- c("Outreach supervision", "Mobile supervision")
.RV_SESSION_PRIORITY <- c("Administration and safety", "Session readiness")

.rv_log <- function(ctx, module, decision) {
  if (is.environment(ctx$log)) ctx$log$rows[[length(ctx$log$rows) + 1]] <-
    data.frame(module = module, decision = decision, stringsAsFactors = FALSE)
  invisible(NULL)
}

# "slide 6" / "annex A2, slide 19"; NULL when the module is not in the manifest
.rv_ref <- function(ctx, id) {
  man <- ctx$manifest; k <- match(id, man$id)
  if (is.null(man) || is.na(k)) return(NULL)
  if (man$deck[k] == "annex") sprintf("annex %s, slide %d", man$annex_label[k], man$order[k]) else sprintf("slide %d", man$order[k])
}
.rv_note <- function(...) { x <- unlist(list(...)); x <- x[!is.na(x) & nzchar(x)]; if (length(x)) paste(x, collapse = " | ") else NULL }

.rv_fav <- function(key, o) if (key %in% .RV_CRITICAL) o$No else o$Yes
.rv_nN <- function(n, N) sprintf("%s/%s", .epi_n(n), .epi_n(N))

# Facility-month completion = conducted / planned among records with planned > 0.
# One authoritative rule at every level: a facility-month (District Code +
# facility + year + month) counts once BEFORE splitting by region / province, so
# provinces and regions add up to the national total.
# Authoritative record (v0.9.0, user's decision): the LATEST submission (highest
# Kobo _id) that has planned values (outreach or mobile planned not blank); when
# no record of the facility-month has planned values, the latest submission.
# Order-independent. Ids that are not numeric (historic files) fall back to the
# visit date, then file order. v0.7.0-v0.8.0 kept the first record in file order.
# Every duplicate stays listed with the reason by .rv_completion_dups().
.RV_DEDUP_RULE <- "latest submission (highest Kobo _id) with planned values; if none has values, the latest submission"
.rv_fm_key <- function(h) paste(h$DCode, h$Facility, h$Year, h$Month, sep = "|")
.rv_fm_keep <- function(h) {
  if (!nrow(h)) return(logical())
  k <- .rv_fm_key(h)
  hv <- (if (is.null(h$outreach_planned)) FALSE else !is.na(h$outreach_planned)) |
        (if (is.null(h$mobile_planned)) FALSE else !is.na(h$mobile_planned))
  id <- suppressWarnings(as.numeric(as.character(h$kobo_id %||% rep(NA, nrow(h)))))
  dt <- as.numeric(h$VisitDate %||% rep(NA, nrow(h)))
  o <- order(k, -hv, -ifelse(is.na(id), -Inf, id), -ifelse(is.na(dt), -Inf, dt), -seq_len(nrow(h)))
  keep <- logical(nrow(h)); keep[o[!duplicated(k[o])]] <- TRUE
  keep
}
.rv_dedup_fm <- function(h) if (nrow(h)) h[.rv_fm_keep(h), , drop = FALSE] else h
.rv_completion_dups <- function(h) {
  cols <- c("Region", "Province", "District", "DCode", "Facility", "VisitDate", "kobo_id", "outreach_planned",
            "outreach_conducted", "mobile_planned", "mobile_conducted")
  if (!nrow(h)) { x <- h[0, intersect(cols, names(h)), drop = FALSE]; x$kept <- logical(); x$same_values <- logical()
    x$same_date <- logical(); x$reason <- character(); return(x) }
  k <- .rv_fm_key(h); dup <- k %in% k[duplicated(k)]
  keep <- .rv_fm_keep(h)
  x <- h[dup, intersect(cols, names(h)), drop = FALSE]; kd <- k[dup]
  x$kept <- keep[dup]
  vals <- apply(as.matrix(x[, intersect(cols[8:11], names(x)), drop = FALSE]), 1, paste, collapse = "|")
  x$same_values <- ave(vals, kd, FUN = function(v) rep(length(unique(v)) == 1, length(v))) == "TRUE"
  x$same_date <- ave(as.character(x$VisitDate), kd, FUN = function(v) rep(length(unique(v)) == 1, length(v))) == "TRUE"
  x$reason <- ifelse(x$kept, paste("kept:", .RV_DEDUP_RULE), "dropped: another submission of the same facility-month kept")
  x[order(kd, !x$kept), , drop = FALSE]
}
.rv_completion <- function(h, type, dedup = TRUE) {
  if (dedup) h <- .rv_dedup_fm(h)
  p <- h[[paste0(type, "_planned")]]; c <- h[[paste0(type, "_conducted")]]
  if (is.null(p)) p <- c <- numeric(0)
  ok <- !is.na(p) & !is.na(c) & p > 0
  list(records = nrow(h), applicable = sum(ok), planned = sum(p[ok]), conducted = sum(c[ok]),
       rate = if (sum(p[ok]) > 0) sum(c[ok]) / sum(p[ok]) else NA_real_,
       zero = sum(!is.na(p) & p == 0), over = sum(ok & c > p),
       blank = sum(is.na(p)), blank_c = sum(is.na(p) & !is.na(c)))   # v0.11.3: planned blank (not counted)
}
.rv_completion_by <- function(h, type, by = "Province") {
  h <- .rv_dedup_fm(h)
  h <- h[!is.na(h[[by]]), , drop = FALSE]
  if (!nrow(h)) return(data.frame(group = character(), records = integer(), applicable = integer(), planned = numeric(),
                                  conducted = numeric(), rate = numeric(), over = integer()))
  do.call(rbind, lapply(split(h, h[[by]]), function(x) {
    o <- .rv_completion(x, type)
    data.frame(group = x[[by]][1], records = o$records, applicable = o$applicable, planned = o$planned,
               conducted = o$conducted, rate = o$rate, over = o$over, stringsAsFactors = FALSE)
  }))
}

# Priority safety exceptions: a session counts once when any of the six items is
# unfavourable (expired / VVM = Yes, the others = No); valid = >= 1 item answered.
.rv_safety <- function(s) {
  if (!nrow(s)) return(list(bad = matrix(NA, 0, length(.RV_SAFETY_KEYS), dimnames = list(NULL, .RV_SAFETY_KEYS)),
                            valid = logical(), exception = logical(), N = 0L, n = 0L))
  bad <- do.call(cbind, lapply(.RV_SAFETY_KEYS, function(k) if (k %in% .RV_CRITICAL) s[[k]] == "Yes" else s[[k]] == "No"))
  colnames(bad) <- .RV_SAFETY_KEYS
  valid <- rowSums(!is.na(bad)) > 0
  exception <- rowSums(bad, na.rm = TRUE) > 0 & valid
  list(bad = bad, valid = valid, exception = exception, N = sum(valid), n = sum(exception))
}
.rv_safety_province <- function(s) {
  f <- .rv_safety(s)
  ok <- !is.na(s$Province)
  if (!any(ok)) return(data.frame(Province = character(), n = integer(), N = integer(), Rate = numeric()))
  z <- do.call(rbind, lapply(split(which(ok), s$Province[ok]), function(ix)
    data.frame(Province = s$Province[ix[1]], n = sum(f$exception[ix]), N = sum(f$valid[ix]), stringsAsFactors = FALSE)))
  z$Rate <- ifelse(z$N > 0, z$n / z$N, NA_real_)
  rownames(z) <- NULL
  z
}
# Eligible priorities: >= 3 assessed sessions and >= 1 exception, most exceptions first
.rv_safety_priority <- function(s) {
  z <- .rv_safety_province(s)
  list(eligible = { e <- z[z$N >= .RV_MIN_N & z$n > 0, ]; e[order(-e$n, -e$Rate), ] },
       low = { l <- z[z$N < .RV_MIN_N & z$n > 0, ]; l[order(-l$n, l$Province), ] })
}

# Province frames for maps: province (all of the boundary file), observed (any
# record of that checklist), n (denominator used for the sample rule), value.
.rv_provs <- function() epi_geo()$provinces$province
.rv_pv_indicator <- function(d, key) {
  prov <- .rv_provs(); app <- .rv_applicable(d, key)
  z <- epi_yn_by(app, key, "Province"); i <- match(prov, z$group)
  flip <- key %in% .RV_CRITICAL
  data.frame(province = prov, observed = prov %in% d$Province, n = ifelse(is.na(i), 0, z$Total[i]),
             fav = if (flip) z$No[i] else z$Yes[i], value = if (flip) 1 - z$pct[i] else z$pct[i], stringsAsFactors = FALSE)
}
.rv_pv_category <- function(d, keys) {
  prov <- .rv_provs(); n <- table(d$Province)
  v <- vapply(prov, function(p) {
    x <- d[!is.na(d$Province) & d$Province == p, , drop = FALSE]
    if (!nrow(x)) return(NA_real_)
    q <- vapply(keys, function(k) .rv_value(.rv_overall(x, k)$pct, k %in% .RV_CRITICAL), numeric(1))
    if (all(is.na(q))) NA_real_ else mean(q, na.rm = TRUE)
  }, numeric(1))
  nn <- as.numeric(n[prov]); nn[is.na(nn)] <- 0
  data.frame(province = prov, observed = prov %in% d$Province, n = nn, value = unname(v), stringsAsFactors = FALSE)
}
.rv_pv_completion <- function(h, type) {
  prov <- .rv_provs(); z <- .rv_completion_by(h, type, "Province"); i <- match(prov, z$group)
  data.frame(province = prov, observed = prov %in% h$Province, n = ifelse(is.na(i), 0, z$applicable[i]),
             value = z$rate[i], over = ifelse(is.na(i), 0, z$over[i]), stringsAsFactors = FALSE)
}
.rv_pv_coverage <- function(cm, marker) {
  prov <- .rv_provs(); cv <- epi_coverage(cm, marker, by = "Province"); i <- match(prov, cv$group)
  data.frame(province = prov, observed = prov %in% cm$Province, n = ifelse(is.na(i), 0, cv$children[i]),
             fav = cv$vaccinated[i], value = cv$pct[i], stringsAsFactors = FALSE)
}

# Class of each province: valid data (RAG band), low sample, not applicable
# (records but no applicable answer), no observations (no record).
.rv_classify <- function(pv, min_n = .RV_MIN_N) {
  ifelse(!pv$observed, "No observations",
         ifelse(is.na(pv$n) | pv$n == 0 | is.na(pv$value), "Not applicable",
                ifelse(pv$n < min_n, "Low sample",
                       ifelse(pv$value >= .RV_GOOD, "90%+", ifelse(pv$value >= .RV_WARN, "75-89%", "Below 75%")))))
}
.rv_valid <- function(pv, min_n = .RV_MIN_N) .rv_classify(pv, min_n) %in% .RV_CLS[1:3]

# Lowest valid provinces below 90%, "Kandahar 46%, Uruzgan 51%"
.rv_lowest <- function(pv, min_n = .RV_MIN_N, k = 4, nN = FALSE) {
  x <- pv[.rv_valid(pv, min_n) & pv$value < .RV_GOOD, , drop = FALSE]
  if (!nrow(x)) return(sprintf("none below 90%% (provinces with >= %d)", min_n))
  x <- x[order(x$value), , drop = FALSE]
  lab <- if (nN) sprintf("%s %s (%s)", x$province, .rv_nN(x$fav, x$n), .epi_pct(x$value)) else sprintf("%s %s", x$province, .epi_pct(x$value))
  .rv_list(lab, k)
}
.rv_list <- function(x, max = 6) {
  x <- x[!is.na(x) & nzchar(x)]
  if (length(x) > max) paste0(paste(x[seq_len(max)], collapse = ", "), sprintf(" + %s more", length(x) - max))
  else paste(x, collapse = ", ")
}

.rv_prov_map <- function(ctx, pv, min_n = .RV_MIN_N, label = c("all", "flag", "red", "none"), mark = NULL, text_size = 1.9,
                         base_size = 9) {
  label <- match.arg(label)
  if (length(ctx$regions) == 1 && label %in% c("flag", "red")) label <- "all"   # zoomed to one region: room for every label
  st <- .rv_classify(pv, min_n); valid <- st %in% .RV_CLS[1:3]
  show <- switch(label, all = valid, flag = valid & pv$value < .RV_GOOD, red = valid & pv$value < .RV_WARN,
                 none = rep(FALSE, nrow(pv)))
  nm <- ifelse(pv$province %in% mark, paste0(pv$province, "*"), pv$province)
  text <- ifelse(show, paste0(nm, "\n", .epi_pct(pv$value)), ifelse(pv$province %in% mark, nm, ""))
  epi_map_status(st, .RV_CLS_COL, "province", text = text, focus_regions = ctx$regions, base_size = base_size,
                 legend = FALSE, text_size = text_size)
}
.rv_put_map <- function(pres, plot, l, t, w, h, dpi = 250) {
  png <- tempfile(fileext = ".png")
  epi_save_map(plot, png, w, h, dpi = dpi)
  .epi_at(pres, officer::external_img(png, width = w, height = h), l, t, w, h)
}
.rv_cls_legend <- function(pres, l, t, low = "<3", w = 1.3, size = 8) {
  labs <- c("90%+", "75-89%", "Below 75%", sprintf("Low n (%s)", low), "Not applicable", "No obs")
  for (i in seq_along(labs))
    pres <- .rv_text(pres, labs[i], l + (i - 1) * (w + 0.05), t, w, 0.26, size = size, align = "center", bg = .RV_CLS_COL[[i]])
  pres
}
.rv_accent <- function(v) if (is.na(v)) .RV$blue else if (v >= .RV_GOOD) "#67b97a" else if (v >= .RV_WARN) "#f2bd4b" else "#e8635c"

# Compact KPI tile: value, bold label, optional muted sub-line
.rv_ktile <- function(pres, l, t, w, h, value, label, sub = NULL, accent = .RV$blue, vsize = 20) {
  pres <- .rv_text(pres, "", l, t, w, h, bg = .RV$tile)
  pres <- .rv_text(pres, "", l, t, 0.06, h, bg = accent)
  vh <- vsize / 72 + 0.12
  pres <- .rv_text(pres, value, l + 0.14, t + 0.02, w - 0.2, vh, size = vsize, bold = TRUE, color = .RV$navy)
  pres <- .rv_text(pres, label, l + 0.14, t + vh, w - 0.2, 0.26, size = 10, bold = TRUE, color = .RV$ink)
  if (!is.null(sub)) pres <- .rv_text(pres, sub, l + 0.14, t + vh + 0.23, w - 0.2, 0.26, size = 8.5, color = .RV$muted)
  pres
}
# Small KPI tile for a strip: value on the left, label and sub-line beside it
.rv_mtile <- function(pres, l, t, w, h, value, label, sub = NULL, accent = .RV$blue) {
  pres <- .rv_text(pres, "", l, t, w, h, bg = .RV$tile)
  pres <- .rv_text(pres, "", l, t, 0.06, h, bg = accent)
  pres <- .rv_text(pres, value, l + 0.1, t + 0.1, 0.92, 0.42, size = 16, bold = TRUE, color = .RV$navy)
  pres <- .rv_text(pres, label, l + 1.02, t + 0.03, w - 1.07, 0.28, size = 9.5, bold = TRUE, color = .RV$ink)
  if (!is.null(sub)) pres <- .rv_text(pres, sub, l + 1.02, t + 0.29, w - 1.07, h - 0.3, size = 8, color = .RV$muted)
  pres
}
# One paragraph of runs: list(list("text", bold = TRUE, color = ...), ...)
.rv_runs <- function(pres, runs, l, t, w, h, size = 11, align = "left") {
  ft <- lapply(runs, function(r) officer::ftext(r[[1]], epi_fp(size, r$color %||% .RV$ink, isTRUE(r$bold), isTRUE(r$italic))))
  par <- do.call(officer::fpar, c(ft, list(fp_p = officer::fp_par(text.align = align, padding = 2, line_spacing = 1.05))))
  officer::ph_with(pres, officer::block_list(par), location = officer::ph_location(left = l, top = t, width = w, height = h))
}

# Reporting status of the districts in scope (report month, Jan..report month)
.rv_reporting <- function(ctx) {
  scope <- epi_district_scope(ctx$regions, ctx$provinces)
  r <- epi_responses(ctx$ytd$data)
  dc <- scope$DCode
  in_ref <- dc %in% r$DCode[r$month %in% ctx$ref]; in_any <- dc %in% r$DCode
  by_type <- data.frame(Checklist = unname(epi_pages), stringsAsFactors = FALSE)
  by_type$Districts <- vapply(names(epi_pages), function(p) sum(dc %in% ctx$data[[p]]$DCode), numeric(1))
  by_type$Checklists <- vapply(names(epi_pages), function(p) nrow(ctx$data[[p]]), numeric(1))
  pscope <- epi_province_scope(ctx$regions, ctx$provinces)
  prov_none <- pscope$Province[!pscope$Province %in% epi_responses(ctx$data)$Province]
  silent <- epi_silent_districts(ctx$ytd$data, ctx$ref, ctx$ytd$months, ctx$regions, ctx$provinces)
  if (!is.null(silent) && nrow(silent)) silent <- silent[order(-silent$`Not reporting`, -silent$`None all period`), ]
  list(scope = scope, status = ifelse(in_ref, 1L, ifelse(in_any, 2L, 3L)), nd = length(dc),
       n = c(sum(in_ref), sum(!in_ref & in_any), sum(!in_any)), by_type = by_type,
       prov_none = prov_none, nprov = nrow(pscope), silent = silent)
}

# ---- Main-deck modules --------------------------------------------------------------
.rv_m_cover <- function(pres, ctx) .rv_cover(pres, ctx)

# ---- Part dividers: one per checklist (and the year-to-date part) --------------------
.RV_PART_COL <- c(`Overview` = "#9FB3C8", `Health-center checklist` = "#2a78d6", `Session checklist` = "#eb6834",
                  `Community checklist` = "#1baf7a", `Year to date and actions` = "#00A6D6", `Technical annex` = "#6B7785")
.RV_PART_TEXT <- c(
  `Health-center checklist` = "Facility visit: planning, staff and community readiness, cold chain, recording, defaulter follow-up, implementation of planned outreach / mobile sessions and their supervision.",
  `Session checklist` = "Observed immunization session (fixed, outreach, mobile): readiness, vaccine management, administration and safety, recording and caregiver communication.",
  `Community checklist` = "Children 12-23 months checked in the community around the facility: recorded vaccination status and reasons for non-vaccination.",
  `Year to date and actions` = "Checklists by year, then January to the report month across all three checklists: reporting, monthly trends, the action tracker and definitions.")
# "5-7" for the main slides of a part
.rv_part_range <- function(man, part) { o <- man$order[man$part == part]; if (length(o) > 1) sprintf("%s-%s", min(o), max(o)) else as.character(o) }

.rv_m_divider <- function(pres, ctx) {
  ctx$page_no$n <- ctx$page_no$n + 1
  man <- ctx$manifest; part <- ctx$mod$part; col <- .RV_PART_COL[[part]]
  pres <- officer::add_slide(pres, layout = "Blank", master = "Office Theme")
  pres <- .rv_text(pres, "", 0, 0, 4.6, 7.5, bg = .RV$navy)
  pres <- .rv_text(pres, "", 0, 0, 0.18, 7.5, bg = col)
  k <- match(part, unique(man$part[man$deck == "main"]))
  pres <- .rv_text(pres, sprintf("PART %s", k), 0.6, 2.5, 3.6, 0.45, size = 16, bold = TRUE, color = col)
  pres <- .rv_text(pres, if (part == "Year to date and actions") ctx$ytd_label else ctx$ref_label, 0.6, 2.95, 3.8, 0.5,
                   size = 18, color = "#D6E4F0")
  page <- c(`Health-center checklist` = "health", `Session checklist` = "session", `Community checklist` = "community")[part]
  stats <- if (!is.na(page)) {
    d <- ctx$data[[page]]; scope <- epi_district_scope(ctx$regions, ctx$provinces)
    x <- c(sprintf("%s %s", .epi_n(nrow(d)), c(health = "health-center assessments", session = "sessions observed",
                                                 community = "community assessments")[[page]]),
           sprintf("%s of %s districts", sum(scope$DCode %in% d$DCode), nrow(scope)),
           sprintf("%s provinces", length(unique(d$Province[!is.na(d$Province)]))))
    if (page == "community") x[3] <- sprintf("%s children 12-23 m checked", .epi_n(sum(d$children[d$children > 0], na.rm = TRUE)))
    x
  } else sprintf("%s checklists", .epi_n(sum(vapply(ctx$data, nrow, integer(1)))))
  for (i in seq_along(stats)) pres <- .rv_text(pres, stats[i], 0.6, 3.75 + (i - 1) * 0.42, 3.8, 0.4, size = 13, color = "#FFFFFF")
  pres <- .rv_text(pres, part, 5.2, 1.2, 7.9, 0.9, size = 36, bold = TRUE, color = .RV$navy)
  pres <- .rv_text(pres, "", 5.3, 2.12, 0.9, 0.07, bg = col)
  pres <- .rv_text(pres, .RV_PART_TEXT[[part]], 5.2, 2.3, 7.6, 0.85, size = 13, color = .RV$muted)
  sl <- man[man$part == part & man$module != ".rv_m_divider", ]
  pres <- .rv_text(pres, "In this part", 5.2, 3.35, 7.6, 0.35, size = 12, bold = TRUE, color = col)
  for (i in seq_len(nrow(sl))) {
    t <- 3.75 + (i - 1) * 0.42
    pres <- .rv_text(pres, as.character(sl$order[i]), 5.2, t, 0.6, 0.38, size = 14, bold = TRUE, color = col)
    pres <- .rv_text(pres, sl$title[i], 5.8, t, 7.1, 0.38, size = 14, color = .RV$ink)
  }
  .rv_text(pres, as.character(ctx$page_no$n), 12.33, 7.08, 0.5, 0.28, size = 9, color = .RV$muted, align = "right")
}


.rv_m_exec <- function(pres, ctx) {
  pres <- .rv_slide(pres, ctx, "", "", note = "Findings condensed from the evidence slides; what to verify and the evidence to close each one on the action tracker")
  dat <- ctx$data; prev <- ctx$data_prev
  n <- vapply(dat, nrow, integer(1)); np <- vapply(prev, nrow, integer(1))
  if (!sum(n)) return(epi_no_data(pres))
  rp <- .rv_reporting(ctx)
  tiles <- list(
    list(.epi_n(sum(n)), "Checklists", .rv_delta(sum(n), sum(np))),
    list(.epi_n(n[["health"]]), "Health-center checklists", .rv_delta(n[["health"]], np[["health"]])),
    list(.epi_n(n[["session"]]), "Session checklists", .rv_delta(n[["session"]], np[["session"]])),
    list(.epi_n(n[["community"]]), "Community checklists", .rv_delta(n[["community"]], np[["community"]])),
    list(sprintf("%s / %s", rp$nprov - length(rp$prov_none), rp$nprov), "Provinces reporting", "at least one checklist"))
  for (i in seq_along(tiles))
    pres <- .rv_ktile(pres, 0.5 + (i - 1) * 2.49, 1.4, 2.35, 1.0, tiles[[i]][[1]], tiles[[i]][[2]], tiles[[i]][[3]],
                      accent = if (i == 5 && length(rp$prov_none)) "#e34948" else .RV$blue, vsize = 22)
  f <- .rv_exec_findings(ctx, rp)
  pres <- .rv_text(pres, "Finding", 2.2, 2.6, 6.6, 0.3, size = 10, bold = TRUE, color = .RV$muted)
  pres <- .rv_text(pres, "Decision needed", 8.95, 2.6, 3.0, 0.3, size = 10, bold = TRUE, color = .RV$muted)
  pres <- .rv_text(pres, "Evidence", 11.95, 2.6, 0.9, 0.3, size = 10, bold = TRUE, color = .RV$muted)
  cols <- c(Reporting = "#e34948", Implementation = .RV$blue, Supervision = "#6250d6", `Vaccine safety` = "#eb6834",
            Community = "#1baf7a")
  for (i in seq_len(nrow(f))) {
    t <- 2.92 + (i - 1) * 0.8
    pres <- .rv_text(pres, "", 0.5, t, 12.35, 0.74, bg = if (i %% 2) "#F6F8FA" else "#FFFFFF")
    pres <- .rv_text(pres, f$area[i], 0.5, t, 1.6, 0.74, size = 11, bold = TRUE, color = "#FFFFFF", bg = cols[[f$area[i]]])
    pres <- .rv_text(pres, f$text[i], 2.2, t + 0.02, 6.6, 0.72, size = 10.5, color = .RV$ink)
    pres <- .rv_text(pres, f$decision[i], 8.95, t + 0.02, 2.95, 0.72, size = 10, color = .RV$navy, bold = TRUE)
    pres <- .rv_text(pres, f$ref[i], 11.95, t + 0.02, 0.9, 0.72, size = 10, color = .RV$blue)
  }
  pres
}

.rv_exec_findings <- function(ctx, rp = .rv_reporting(ctx)) {
  h <- ctx$data$health; s <- ctx$data$session; cm <- ctx$data$community
  ml <- month.abb[as.integer(substr(ctx$ref, 6, 7))]
  ref <- function(id) { x <- .rv_ref(ctx, id); if (is.null(x)) "" else sub("^slide", "Slide", x) }
  out <- data.frame(area = character(), text = character(), decision = character(), ref = character(), stringsAsFactors = FALSE)
  add <- function(a, t, dcs, id) out[nrow(out) + 1, ] <<- c(a, t, dcs, ref(id))
  add("Reporting", sprintf("%s of %s districts (%s) sent a checklist in %s; %s had none this month and %s none since January.%s",
                           rp$n[1], rp$nd, .epi_pct(rp$n[1] / max(rp$nd, 1)), ml, rp$n[2], rp$n[3],
                           if (length(rp$prov_none)) sprintf(" No checklist from %s province(s): %s.", length(rp$prov_none),
                                                             .rv_list(rp$prov_none, 4)) else ""),
      "Reconcile submissions with visit plans", "district_reach")
  if (nrow(h)) {
    o <- .rv_completion(h, "outreach", dedup = TRUE); m <- .rv_completion(h, "mobile", dedup = TRUE)
    add("Implementation", sprintf("Outreach completion %s (%s of %s planned sessions), mobile %s (%s of %s). Lowest provinces (outreach): %s.",
                                  .epi_pct(o$rate), .epi_n(o$conducted), .epi_n(o$planned), .epi_pct(m$rate), .epi_n(m$conducted),
                                  .epi_n(m$planned), .rv_lowest(.rv_pv_completion(h, "outreach"), k = 2)),
        "Verify plans, access and over-plan records", "implementation")
    pm <- .rv_overall(h, "pemt_mobile_supervision"); ng <- .rv_overall(h, "ngo_mobile_supervision")
    po <- .rv_overall(h, "pemt_supervision"); no <- .rv_overall(h, "ngo_supervision")
    add("Supervision", sprintf("Mobile supervision where mobile sessions were planned: PEMT %s (%s, monthly), NGO %s (%s, quarterly). Outreach supervision: PEMT %s, NGO %s.",
                               .rv_nN(pm$Yes, pm$Total), .epi_pct(pm$pct), .rv_nN(ng$Yes, ng$Total), .epi_pct(ng$pct),
                               .epi_pct(po$pct), .epi_pct(no$pct)),
        "Check mobile plans and supervision logbooks", "supervision")
  }
  if (nrow(s)) {
    sf <- .rv_safety(s); pr <- .rv_safety_priority(s)
    add("Vaccine safety", sprintf("%s of %s assessed sessions (%s) had a priority safety exception: %s expired-vaccine and %s VVM stage 3/4 observation(s). Priority provinces: %s.",
                                  sf$n, sf$N, .epi_pct(if (sf$N) sf$n / sf$N else NA), sum(s$expired == "Yes", na.rm = TRUE),
                                  sum(s$vvm == "Yes", na.rm = TRUE),
                                  if (nrow(pr$eligible)) .rv_list(sprintf("%s %s", pr$eligible$Province, .rv_nN(pr$eligible$n, pr$eligible$N)), 3)
                                  else "none with 3+ sessions"),
        "Trace flagged sessions; confirm vaccine disposition", "safety_practice")
  }
  if (nrow(cm)) {
    cv <- epi_coverage(cm, c("Penta-3", "Measles-1")); pv <- .rv_pv_coverage(cm, "Penta-3")
    ok <- .rv_valid(pv, .RV_MIN_CHILD); low <- pv[ok, ][which.min(pv$value[ok]), ]
    add("Community", sprintf("Penta-3 recorded for %s of %s assessed children (%s), Measles-1 %s; not population coverage. Lowest province (10+ children): %s.",
                             .epi_n(cv$vaccinated[1]), .epi_n(cv$children[1]), .epi_pct(cv$pct[1]), .epi_pct(cv$pct[2]),
                             if (nrow(low)) sprintf("%s %s (%s)", low$province, .rv_nN(low$fav, low$n), .epi_pct(low$value)) else "none"),
        "Validate child lists and due-dose follow-up", "community_status")
  }
  out
}
# v0.11.0 (user request): one slide for reporting presence. The v6 / v0.9.0 "reporting
# presence" slide (one combined map) is dropped; its legend, table and gaps move here.
# One district map per checklist type with the same 3 classes (checklist in the report
# month / none this month but earlier this year / none since January), a table of the
# districts per class by checklist type + any checklist, and the largest gaps.
.rv_reach_status <- function(dc, d_ref, d_ytd) ifelse(dc %in% d_ref$DCode, 1L, ifelse(dc %in% d_ytd$DCode, 2L, 3L))
.rv_m_reach <- function(pres, ctx) {
  rp <- .rv_reporting(ctx)
  scope <- rp$scope; dc <- scope$DCode; nd <- max(length(dc), 1)
  pres <- .rv_slide(pres, ctx, "", "", note = sprintf("%s districts in scope (District Code); colours = checklist submitted or not, not EPI performance or plan compliance",
                                                    length(dc)))
  mon <- month.abb[as.integer(substr(ctx$ref, 6, 7))]
  # v0.11.2: class labels name the unit (districts); they are the table headers and the map colour key
  lv <- c(sprintf("Districts with a checklist in %s", mon), sprintf("Districts: none in %s, some earlier this year", mon),
          "Districts: none since January")
  cols <- stats::setNames(c("#86b6ef", "#f9d77e", "#e8635c"), lv)
  g <- epi_geo()
  w <- 4.1; lefts <- c(0.4, 4.62, 8.84)
  cnt <- function(s) c(sum(s == 1L), sum(s == 2L), sum(s == 3L))
  tab <- list(); out <- character()
  for (i in seq_along(epi_pages)) {
    p <- names(epi_pages)[i]; d <- ctx$data[[p]]
    s <- .rv_reach_status(dc, d, ctx$ytd$data[[p]]); k <- cnt(s)
    st <- rep(lv[3], nrow(g$districts)); st[match(dc, g$districts$district_code)] <- lv[s]
    pres <- .rv_text(pres, epi_pages[[p]], lefts[i], 1.3, w, 0.34, size = 14, bold = TRUE, color = .RV$navy, align = "center")
    pres <- .rv_put_map(pres, epi_map_status(st, cols, "district", focus_regions = ctx$regions, base_size = 9, legend = FALSE),
                        lefts[i], 1.62, w, 3.0, dpi = 300)
    pres <- .rv_text(pres, sprintf("%s districts  (%s)", k[1], .epi_pct(k[1] / nd)), lefts[i], 4.62, w, 0.34, size = 15,
                     bold = TRUE, color = .RV$blue, align = "center")
    pres <- .rv_text(pres, sprintf("%s checklists submitted in %s", .epi_n(nrow(d)), mon), lefts[i], 4.94, w, 0.26, size = 9.5,
                     color = .RV$muted, align = "center")
    tab[[i]] <- c(epi_pages[[p]], .epi_n(nrow(d)), sprintf("%s (%s)", k, .epi_pct(k / nd)))
    out <- c(out, sprintf("%s %s / %s / %s", epi_pages[[p]], k[1], k[2], k[3]))
  }
  tab[[4]] <- c("Any checklist", .epi_n(sum(vapply(ctx$data, nrow, integer(1)))), sprintf("%s (%s)", rp$n, .epi_pct(rp$n / nd)))
  # v0.11.2 (user): no separate legend - the coloured table headers are the map key
  pres <- .rv_text(pres, sprintf("Map colours = table header colours. Checklists = forms submitted; other columns = districts (%s in scope).",
                                 length(dc)), 0.5, 5.2, 8.4, 0.22, size = 8.5, color = .RV$ink)
  # v0.11.1 (review): colours are about submission, not programme performance
  pres <- .rv_runs(pres, list(list("Red = no checklist submitted", bold = TRUE, color = "#C0392B"),
                              list(" (a reporting gap), not poor EPI performance.", color = .RV$ink)),
                   0.5, 5.4, 8.4, 0.22, size = 8.5)
  df <- as.data.frame(do.call(rbind, tab), stringsAsFactors = FALSE)
  names(df) <- c("Checklist", sprintf("Checklists submitted in %s", mon), lv)
  ft <- .rv_heat_ft(df, character(), font_size = 9.5)
  ft <- flextable::align(ft, j = 1, align = "left", part = "all")
  ft <- flextable::bold(ft, i = 4, part = "body")
  ft <- flextable::bg(ft, i = 4, bg = "#EEF3F8", part = "body")
  for (j in 1:3) ft <- flextable::bg(ft, j = 2 + j, bg = cols[[j]], part = "header")
  ft <- flextable::color(ft, j = 3:5, color = .RV$ink, part = "header")
  ft <- flextable::width(ft, j = 1:5, width = c(1.25, 1.35, 1.65, 2.45, 1.7))
  ft <- flextable::height_all(ft, height = 0.23, part = "all")
  pres <- .epi_at(pres, ft, 0.5, 5.66, 8.4, 1.3)
  pres <- .rv_text(pres, sprintf("Largest gaps in %s (any checklist)", mon), 9.2, 5.28, 3.7, 0.28, size = 11, bold = TRUE, color = .RV$navy)
  gaps <- if (!is.null(rp$silent) && nrow(rp$silent)) {
    s <- head(rp$silent, 3)
    sprintf("%s: %s of %s districts%s", s$Province, s$`Not reporting`, s$Districts,
            ifelse(s$`None all period` > 0, sprintf(" (%s none since Jan)", s$`None all period`), ""))
  } else "Every district in scope reported"
  if (length(rp$prov_none)) gaps <- c(gaps, sprintf("No checklist at all: %s", .rv_list(rp$prov_none, 5)))
  pres <- .rv_bullets(pres, gaps, 9.2, 5.6, 3.7, 1.3, size = 9.5)
  .rv_log(ctx, "district_reach", paste("Districts in", mon, "/ none this month / none since January:", paste(out, collapse = "; "),
                                       sprintf("; any checklist %s / %s / %s of %s.", rp$n[1], rp$n[2], rp$n[3], length(dc))))
  pres
}



.rv_m_implementation <- function(pres, ctx) {
  h <- ctx$data$health
  pres <- .rv_slide(pres, ctx, "", "", note = "Completion = conducted / planned, facility-month records with planned > 0; a facility-month counts once at every level")
  if (!nrow(h)) return(epi_no_data(pres))
  # v0.11.3 (review): reconcile submitted checklists -> facility-months -> records counted
  dp <- .rv_completion_dups(h); ndrop <- sum(!dp$kept); nfm <- nrow(h) - ndrop
  rec <- if (ndrop) list(list(sprintf("%s health-center checklists submitted -> %s facility-months: ", .epi_n(nrow(h)), .epi_n(nfm)), bold = TRUE, color = .RV$navy),
                         list(sprintf("%s repeat submission%s of a facility-month set aside (%s identical, %s with different values); the latest with planned values is kept.",
                                      ndrop, if (ndrop == 1) "" else "s", sum(!dp$kept & dp$same_values), sum(!dp$kept & !dp$same_values)), color = .RV$ink))
         else list(list(sprintf("%s health-center checklists submitted = %s facility-months (no repeat submissions).", .epi_n(nrow(h)), .epi_n(nfm)), bold = TRUE, color = .RV$navy))
  pres <- .rv_runs(pres, rec, 0.45, 2.42, 12.43, 0.26, size = 8.5)
  for (i in 1:2) {
    type <- c("outreach", "mobile")[i]; l <- c(0.45, 6.88)[i]
    o <- .rv_completion(h, type, dedup = TRUE)
    pres <- .rv_ktile(pres, l, 1.38, 6.0, 0.98, sprintf("%s  completion", .epi_pct(o$rate)),
                      sprintf("%s: %s conducted of %s planned sessions", tools::toTitleCase(type), .epi_n(o$conducted), .epi_n(o$planned)),
                      sprintf("%s = %s counted (planned > 0) + %s none planned + %s planned blank | %s conducted > planned (verify)",
                              .epi_n(o$records), .epi_n(o$applicable), .epi_n(o$zero), .epi_n(o$blank), .epi_n(o$over)),
                      accent = .rv_accent(o$rate), vsize = 20)
    .rv_log(ctx, "implementation", sprintf("%s: %s checklists -> %s facility-months (%s repeat submissions set aside) = %s counted + %s none planned + %s planned blank (%s of them with conducted recorded).",
                                           type, nrow(h), o$records, ndrop, o$applicable, o$zero, o$blank, o$blank_c))
    pv <- .rv_pv_completion(h, type)
    pres <- .rv_put_map(pres, .rv_prov_map(ctx, pv, label = "all", text_size = 2.0), l, 2.72, 6.0, 3.48)
    lowtxt <- sprintf("Below 90%% (3+ records): %s. Low sample: %s province(s).", .rv_lowest(pv, k = 5),
                      sum(.rv_classify(pv) == "Low sample"))
    pres <- .rv_text(pres, lowtxt, l, 6.22, 6.0, 0.42, size = 9, color = .RV$ink)
    .rv_log(ctx, "implementation", sprintf("%s map: %s valid provinces; %s", type, sum(.rv_valid(pv)), lowtxt))
  }
  pres <- .rv_text(pres, "Screening bands (not targets):", 4.1, 6.72, 1.88, 0.26, size = 7.5, bold = TRUE, color = .RV$muted, align = "right")
  .rv_cls_legend(pres, 6.05, 6.72, w = 1.09, size = 7.5)
}

# ---- Map grids (replace the v6 tables: one small provincial map per category / indicator) ----
# Cell k (1-based, row-wise) of an ncol x nrow grid inside [left, left + width] x [top, bottom]
.rv_cell <- function(k, ncol, nrow, top = 1.36, bottom = 6.62, left = 0.42, width = 12.5, gap = 0.12) {
  cw <- (width - gap * (ncol - 1)) / ncol; ch <- (bottom - top) / nrow
  list(l = left + ((k - 1) %% ncol) * (cw + gap), t = top + ((k - 1) %/% ncol) * ch, w = cw, h = ch)
}
# panels: list of list(name, value, sub, pv, min_n, mark, text). Title + muted sub-line over each
# map; provinces below 75% are labelled unless `text` gives the labels.
.rv_grid <- function(pres, ctx, panels, ncol, nrow = ceiling(length(panels) / ncol), top = 1.36, bottom = 6.62,
                     text_size = 1.6) {
  for (i in seq_along(panels)) {
    p <- panels[[i]]; c <- .rv_cell(i, ncol, nrow, top, bottom)
    # priority panel: short blue bar over the title (explained on the slide)
    if (isTRUE(p$priority)) pres <- .rv_text(pres, "", c$l + c$w * 0.3, c$t - 0.05, c$w * 0.4, 0.045, bg = .RV$blue)
    pres <- .rv_runs(pres, list(list(p$name, bold = TRUE, color = if (isTRUE(p$muted)) .RV$muted else .RV$navy),
                                list(if (length(p$value) && nzchar(p$value)) paste0("  ", p$value) else "", bold = TRUE,
                                     color = if (isTRUE(p$muted)) .RV$muted else .RV$blue)),
                     c$l, c$t, c$w, 0.3, size = 10.5, align = "center")
    if (!is.null(p$sub)) pres <- .rv_text(pres, p$sub, c$l, c$t + 0.27, c$w, 0.24, size = 8, color = .RV$muted, align = "center")
    mn <- p$min_n %||% .RV_MIN_N
    plot <- if (!is.null(p$text)) epi_map_status(.rv_classify(p$pv, mn), .RV_CLS_COL, "province", text = p$text,
                                                 focus_regions = ctx$regions, base_size = 6, legend = FALSE, text_size = text_size)
            else .rv_prov_map(ctx, p$pv, min_n = mn, label = p$label %||% "red", mark = p$mark, text_size = text_size, base_size = 6)
    pres <- .rv_put_map(pres, plot, c$l, c$t + 0.52, c$w, c$h - 0.56, dpi = 220)
  }
  pres
}
# Map colours are descriptive screening bands (90% / 75%), not approved performance targets
.rv_grid_legend <- function(pres, low = "<3", note = NULL) {
  if (!is.null(note)) pres <- .rv_text(pres, note, 0.5, 6.66, 4.4, 0.42, size = 8, italic = TRUE, color = .RV$muted)
  pres <- .rv_text(pres, "Screening bands (not targets):", 4.85, 6.72, 1.88, 0.26, size = 7.5, bold = TRUE, color = .RV$muted, align = "right")
  .rv_cls_legend(pres, 6.75, 6.72, low = low, w = 0.97, size = 7.5)
}

.rv_m_hc_thematic <- function(pres, ctx) {
  d <- ctx$data$health
  ann <- .rv_ref(ctx, "annex_hc_questions")
  pres <- .rv_slide(pres, ctx, "", "", note = .rv_note("Category % = Mean Favorable-Response Score (equal-weight mean of question rates), not all-criteria compliance",
                                                       if (!is.null(ann)) paste("Questions, n/N:", ann)))
  if (!nrow(d)) return(epi_no_data(pres))
  # Supervision categories are left out here: slide "supervision" maps the four indicators.
  cats <- c("Staff and community readiness", "Defaulter follow-up", "Planning and microplanning", "Cold-chain management",
            "Recording and reporting", "Outreach proximity (context)")
  tab <- .rv_category_table(d, .rv_hc_categories, ctx$geo_level); gl <- tolower(ctx$geo_level)
  cat_panel <- function(nm) {
    tr <- tab[tab$Category == nm, ]
    list(name = nm, value = .epi_pct(tr$National), sub = sprintf("national | lowest %s: %s %s", gl, tr$`Lowest area`, .epi_pct(tr$`Lowest score`)),
         pv = .rv_pv_category(d, .rv_hc_categories[[nm]]), priority = nm %in% .RV_HC_MAPPED)
  }
  tr_o <- .rv_overall(d, "trained"); tr_g <- epi_yn_by(d, "trained", ctx$geo_level); tr_g <- tr_g[order(tr_g$pct), ][1, ]
  tr_blank <- nrow(d) - tr_o$Total
  trained <- list(name = "Vaccinator trained (12 m)", value = .epi_pct(tr_o$pct), pv = .rv_pv_indicator(d, "trained"), priority = TRUE,
                  sub = sprintf("%s | lowest %s: %s %s", .rv_nN(tr_o$Yes, tr_o$Total), gl, tr_g$group, .epi_pct(tr_g$pct)))
  panels <- c(lapply(cats[1:2], cat_panel), list(trained), lapply(cats[3:6], cat_panel))
  pres <- .rv_grid(pres, ctx, panels, 4)
  c8 <- .rv_cell(8, 4, 2)
  pres <- .rv_text(pres, "Reading this slide", c8$l, c8$t, c8$w, 0.3, size = 11, bold = TRUE, color = .RV$navy)
  pres <- .rv_bullets(pres, c("Blue bar = priority: staff and community readiness, defaulter follow-up, vaccinator training.",
                              "Category % = Mean Favorable-Response Score: each question's Yes / valid answers, averaged with equal weight.",
                              sprintf("Training: %s valid answers of %s assessments (%s blank, excluded); lowest %s %s/%s. Not a staff census.",
                                      .rv_nN(tr_o$Yes, tr_o$Total), .epi_n(nrow(d)), .epi_n(tr_blank), tr_g$group,
                                      .epi_n(round(tr_g$pct * tr_g$Total)), .epi_n(tr_g$Total)),
                              paste0("Supervision: ", .rv_ref(ctx, "supervision") %||% "supervision slide", ".")),
                      c8$l, c8$t + 0.3, c8$w, c8$h - 0.32, size = 8)
  .rv_log(ctx, "hc_thematic", sprintf("Vaccinator trained %s (%s) of %s assessments, %s blank; lowest %s %s/%s; supervision categories mapped by indicator on the supervision slide.",
                                      .rv_nN(tr_o$Yes, tr_o$Total), .epi_pct(tr_o$pct), nrow(d), tr_blank, tr_g$group,
                                      round(tr_g$pct * tr_g$Total), tr_g$Total))
  .rv_grid_legend(pres, note = "Labels: provinces below 75%. Provinces need 3+ assessments to be coloured.")
}

.rv_m_supervision <- function(pres, ctx) {
  h <- ctx$data$health
  pres <- .rv_slide(pres, ctx, "", "", note = "Mobile rates: facilities with mobile sessions planned only; reference periods are not combined")
  if (!nrow(h)) return(epi_no_data(pres))
  keys <- c("pemt_supervision", "ngo_supervision", "pemt_mobile_supervision", "ngo_mobile_supervision")
  labs <- c("PEMT outreach", "NGO outreach", "PEMT mobile", "NGO mobile"); per <- c("quarterly", "quarterly", "monthly", "quarterly")
  reg <- .rv_matrix(h, epi_health_indicators[epi_health_indicators$key %in% keys, ], ctx$geo_level)   # v0.16.0: follows the filter
  if (is.null(reg)) reg <- data.frame(key = character(), group = character(), pct = numeric(), Total = numeric())
  for (i in 1:4) {
    o <- .rv_overall(h, keys[i]); c <- .rv_cell(i, 4, 1, top = 1.38, bottom = 6.6)
    pres <- .rv_ktile(pres, c$l, 1.38, c$w, 0.95, .epi_pct(o$pct), sprintf("%s (%s)", labs[i], per[i]),
                      sprintf("%s %s", .rv_nN(o$Yes, o$Total), if (i > 2) "with mobile sessions planned" else "facilities answering"),
                      accent = .rv_accent(o$pct), vsize = 20)
    pv <- .rv_pv_indicator(h, keys[i])
    pres <- .rv_put_map(pres, .rv_prov_map(ctx, pv, label = "red", text_size = 1.7, base_size = 6), c$l, 2.5, c$w, 2.9, dpi = 220)
    r <- reg[reg$key == keys[i] & reg$Total > 0, ]; r <- r[order(r$pct), ][1, ]
    pres <- .rv_text(pres, if (!is.na(r$pct)) sprintf("Lowest %s: %s %s (%s)", tolower(ctx$geo_level), r$group, .rv_nN(round(r$pct * r$Total), r$Total), .epi_pct(r$pct)) else "",
                     c$l, 5.5, c$w, 0.26, size = 9, bold = TRUE, color = .RV$navy, align = "center")
    pres <- .rv_text(pres, sprintf("Provinces below 75%%: %s", sum(.rv_valid(pv) & pv$value < .RV_WARN)), c$l, 5.78, c$w, 0.26,
                     size = 8.5, color = .RV$muted, align = "center")
  }
  .rv_grid_legend(pres, note = "Labels: provinces below 75%. Not applicable (mobile) = no facility with mobile sessions planned.")
}

.rv_m_session_thematic <- function(pres, ctx) {
  s <- ctx$data$session
  pres <- .rv_slide(pres, ctx, "", "", note = .rv_note("Category % = Mean Favorable-Response Score, not all-criteria compliance; expired / VVM reverse-coded",
                                                       if (!is.null(.rv_ref(ctx, "annex_session_questions"))) paste("Questions, n/N:", .rv_ref(ctx, "annex_session_questions")),
                                                       if (!is.null(.rv_ref(ctx, "safety_practice"))) paste("* see", .rv_ref(ctx, "safety_practice"))))
  if (!nrow(s)) return(epi_no_data(pres))
  cats <- .rv_session_categories; tab <- .rv_category_table(s, cats, ctx$geo_level); gl <- tolower(ctx$geo_level)
  crit <- unique(s$Province[!is.na(s$Province) & (s$expired %in% "Yes" | s$vvm %in% "Yes")])
  panels <- lapply(c("Administration and safety", "Session readiness", "Caregiver communication", "Vaccine management", "Recording"), function(nm) {
    tr <- tab[tab$Category == nm, ]
    list(name = nm, value = .epi_pct(tr$National), sub = sprintf("national | lowest %s: %s %s", gl, tr$`Lowest area`, .epi_pct(tr$`Lowest score`)),
         pv = .rv_pv_category(s, cats[[nm]]), mark = crit, label = "flag", priority = nm %in% .RV_SESSION_PRIORITY)
  })
  pres <- .rv_grid(pres, ctx, panels, 3, nrow = 2, text_size = 1.8)
  c <- .rv_cell(6, 3, 2)
  pres <- .rv_text(pres, "Administration, safety and readiness", c$l, c$t, c$w, 0.3, size = 11, bold = TRUE, color = .RV$navy)
  defs <- .rv_defs(epi_session_indicators)
  qk <- c(cats[["Administration and safety"]], cats[["Session readiness"]])
  qv <- vapply(qk, function(k) .rv_overall(s, k)$pct, numeric(1)); qk <- qk[order(qv)][1:min(5, length(qk))]
  obs <- vapply(qk, function(k) { o <- .rv_overall(s, k)
    sprintf("%s: %s (%s)", defs$label[defs$key == k], .rv_nN(.rv_fav(k, o), o$Total), .epi_pct(.rv_value(o$pct, k %in% .RV_CRITICAL))) },
    character(1))
  pres <- .rv_bullets(pres, obs, c$l, c$t + 0.32, c$w, c$h - 0.35, size = 9.5)
  .rv_grid_legend(pres, note = "Blue bar = priority. Labels: provinces below 90%; * = expired vaccine or VVM 3/4 observed (a high score does not clear it).")
}

# v0.8.0: one safety slide. Seven item maps (where each problem was) + a follow-up
# panel in the 8th cell (the old combined exception map, v6 12-13, is no longer drawn:
# it repeated the item maps). Same figures as before: .rv_safety / .rv_safety_priority.
.rv_m_safety_practice <- function(pres, ctx) {
  s <- ctx$data$session
  reg <- .rv_ref(ctx, "annex_safety_register")
  pres <- .rv_slide(pres, ctx, "", "", note = .rv_note("Favourable among valid answers; expired vaccine and VVM 3/4 reverse-coded (green = not observed)",
                                                       if (!is.null(reg)) paste("Every flagged session:", reg)))
  if (!nrow(s)) return(epi_no_data(pres))
  keys <- c("icepacks", "expired", "vvm", "safety_box", "technique", "open_vial", "aefi_aware")
  nm <- c(icepacks = "Carrier + 4 icepacks", expired = "No expired vaccine", vvm = "No VVM stage 3/4", safety_box = "Safety box",
          technique = "Admin technique", open_vial = "Open-vial policy", aefi_aware = "AEFI awareness")
  sf <- .rv_safety(s); pr <- .rv_safety_priority(s)
  panels <- lapply(keys, function(k) {
    o <- .rv_overall(s, k); pv <- .rv_pv_indicator(s, k); bad <- pv$n - pv$fav; aefi <- !k %in% .RV_SAFETY_KEYS
    list(name = nm[[k]], value = .epi_pct(.rv_value(o$pct, k %in% .RV_CRITICAL)), priority = !aefi, muted = aefi,
         sub = if (aefi) sprintf("%s unfavourable of %s | separate, not in the %s", .epi_n(o$Total - .rv_fav(k, o)), .epi_n(o$Total), sf$n)
               else sprintf("%s unfavourable of %s sessions", .epi_n(o$Total - .rv_fav(k, o)), .epi_n(o$Total)), pv = pv,
         text = ifelse(!is.na(bad) & bad > 0, sprintf("%s\n%s/%s", pv$province, bad, pv$n), ""))
  })
  pres <- .rv_grid(pres, ctx, panels, 4, text_size = 1.6)
  # 8th cell: sessions to follow up (a session counts once, whatever number of items failed)
  crit_txt <- function(k, lab) {
    i <- which(s[[k]] %in% "Yes")
    if (!length(i)) return(sprintf("%s: 0 sessions.", lab))
    sprintf("%s: %s session(s) - %s.", lab, length(i),
            .rv_list(sprintf("%s, %s, %s", s$Province[i], s$Facility[i], format(s$VisitDate[i], "%d %b")), 2))
  }
  lst <- function(z, k) .rv_list(sprintf("%s %s", z$Province, .rv_nN(z$n, z$N)), k)
  c <- .rv_cell(8, 4, 2)
  pres <- .rv_text(pres, "", c$l, c$t + 0.02, c$w, c$h - 0.06, bg = .RV$tile)
  pres <- .rv_text(pres, "", c$l, c$t + 0.02, 0.06, c$h - 0.06, bg = if (sf$n) "#e8635c" else "#67b97a")
  pres <- .rv_text(pres, "Sessions to follow up", c$l + 0.14, c$t + 0.04, c$w - 0.2, 0.3, size = 11, bold = TRUE, color = .RV$navy)
  pres <- .rv_runs(pres, list(list(sprintf("%s of %s", sf$n, .epi_n(sf$N)), bold = TRUE, color = .RV$navy),
                              list(sprintf(" sessions (%s) failed at least one of the 6 priority items (blue bar). AEFI awareness is reported separately.",
                                           .epi_pct(if (sf$N) sf$n / sf$N else NA)))),
                   c$l + 0.14, c$t + 0.32, c$w - 0.2, 0.52, size = 8.5)
  lines <- c(crit_txt("expired", "Expired vaccine"), crit_txt("vvm", "VVM stage 3/4"),
             sprintf("Verify first (3+ sessions): %s.", if (nrow(pr$eligible)) lst(pr$eligible, 3) else "none"),
             if (nrow(pr$low)) sprintf("Check each, not ranked (<3 sessions): %s.", lst(pr$low, 4)),
             if (!is.null(reg)) sprintf("Every flagged session: %s.", reg))
  pres <- .rv_bullets(pres, lines, c$l + 0.1, c$t + 0.84, c$w - 0.16, c$h - 0.86, size = 8)
  .rv_log(ctx, "safety_practice", sprintf("%s/%s sessions with a priority exception (6 items, AEFI excluded); verify first %s; low-sample (not ranked) %s", sf$n, sf$N,
                                          lst(pr$eligible, 8), lst(pr$low, 8)))
  .rv_grid_legend(pres, note = "Blue bar = 6 priority items behind the flagged sessions. Labels: provinces with an unfavourable session (unfavourable / assessed).")
}

.rv_m_community <- function(pres, ctx) {
  cm <- ctx$data$community
  pres <- .rv_slide(pres, ctx, "", "", note = "Assessed children 12-23 m (aggregate count; no child-age field in the deployed form); not population coverage; 10+ children per province")
  cv <- epi_coverage(cm, c("Vaccination card", "BCG", "Penta-1", "Penta-3", "PCV-3", "OPV-3", "Rota-1", "Measles-1", "Measles-2"))
  if (!nrow(cv)) return(epi_no_data(pres, "No community assessments for this selection"))
  mk <- c("Penta-3", "Measles-1", "BCG", "Vaccination card", "Penta-1", "PCV-3", "OPV-3", "Rota-1")   # priority row first
  panels <- lapply(mk, function(m) {
    o <- cv[cv$marker == m, ]; pv <- .rv_pv_coverage(cm, m); ok <- .rv_valid(pv, .RV_MIN_CHILD)
    low <- pv[ok, , drop = FALSE]; low <- low[order(low$value), , drop = FALSE][1, ]
    list(name = m, value = .epi_pct(o$pct), min_n = .RV_MIN_CHILD, pv = pv, priority = m %in% mk[1:4],
         sub = sprintf("%s | lowest: %s", .rv_nN(o$vaccinated, o$children),
                       if (!is.na(low$value)) sprintf("%s %s", low$province, .rv_nN(low$fav, low$n)) else "-"))
  })
  # priority antigens (blue bar) in a larger top row; the other four kept below at a smaller size
  pres <- .rv_grid(pres, ctx, panels[1:4], 4, nrow = 1, top = 1.4, bottom = 3.98)
  pres <- .rv_grid(pres, ctx, panels[5:8], 4, nrow = 1, top = 4.0, bottom = 5.95, text_size = 1.35)
  dr <- epi_dropout(cm); drp <- epi_dropout(cm, "Province")
  ch <- epi_coverage(cm, "Penta-3", by = "Province"); keep <- ch$group[ch$children >= .RV_MIN_CHILD]
  neg <- drp[!is.na(drp$dropout) & drp$dropout < 0 & drp$group %in% keep, ]
  m2 <- cv[cv$marker == "Measles-2", ]
  pres <- .rv_mtile(pres, 0.45, 5.97, 3.0, 0.68, .epi_n(cv$children[1]), "Children 12-23 m",
                    sprintf("assessed in %s community assessments", .epi_n(nrow(cm))), "#1baf7a")
  pres <- .rv_mtile(pres, 3.56, 5.97, 3.0, 0.68, .epi_pct(dr$dropout[1], 1), "Penta-1 to Penta-3",
                    "cross-sectional difference, not cohort dropout", "#1baf7a")
  pres <- .rv_mtile(pres, 6.67, 5.97, 3.0, 0.68, .epi_pct(m2$pct), "Measles-2 recorded",
                    "age eligibility not applied; not mapped", "#AEB6C2")
  pres <- .rv_text(pres, if (nrow(neg)) sprintf("Validate: more Penta-3 than Penta-1 recorded in %s (difference kept, not set to zero).",
                                                .rv_list(sprintf("%s (by %s)", neg$group, .epi_pct(-neg$dropout, 1)), 3))
                   else "No province (10+ children) records more Penta-3 than Penta-1.", 9.8, 5.97, 3.05, 0.68, size = 8.5, color = .RV$ink)
  .rv_grid_legend(pres, low = "<10", note = "Blue bar = priority antigens (larger maps). Labels: provinces below 75%.")
}

.rv_m_ytd_activity <- function(pres, ctx) {
  pres <- .rv_slide(pres, ctx, "", "", note = "Month of the visit date; the latest month may still receive late submissions")
  m <- epi_responses_by_month(ctx$data)
  if (!nrow(m) || !sum(m$n)) return(epi_no_data(pres))
  m$x <- factor(epi_month_label(m$month), levels = epi_month_label(sort(unique(m$month))))
  cols <- stats::setNames(epi_colors$series[1:3], unname(epi_pages))
  m$checklist <- factor(m$checklist, levels = names(cols))
  ch <- mschart::ms_barchart(m, x = "x", y = "n", group = "checklist")
  ch <- mschart::as_bar_stack(ch, gap_width = 50)
  ch <- mschart::chart_data_fill(ch, values = cols)
  ch <- mschart::chart_data_stroke(ch, values = stats::setNames(rep("#FFFFFF", 3), names(cols)))
  ch <- mschart::chart_labels(ch, title = NULL, xlab = NULL, ylab = NULL)
  ch <- mschart::chart_ax_y(ch, num_fmt = "#,##0", limit_min = 0)
  ch <- .epi_ms_theme(ch, legend = "t", axis_size = 9)
  # v0.11.3 (user request): small value labels inside each segment, as on the by-year slide
  ch <- mschart::chart_data_labels(ch, show_val = TRUE, position = "ctr", num_fmt = "#,##0")
  ch <- mschart::chart_labels_text(ch, values = lapply(cols, function(z) epi_fp(8, "#FFFFFF")))
  pres <- .epi_at(pres, ch, 0.4, 1.4, 8.6, 4.45)
  tot <- tapply(m$n, m$month, sum); tot <- tot[order(names(tot))]; rn <- if (ctx$ref %in% names(tot)) tot[[ctx$ref]] else 0
  obs <- sprintf("%s checklists in %s (monthly average %s; highest %s %s, lowest %s %s).", .epi_n(rn), ctx$ref_label,
                 .epi_n(round(mean(tot))), epi_month_label(names(tot)[which.max(tot)]), .epi_n(max(tot)),
                 epi_month_label(names(tot)[which.min(tot)]), .epi_n(min(tot)))
  .rv_log(ctx, "ytd_activity", obs)
  pres <- .rv_obs(pres, obs, sprintf("Counts are submitted checklists, not performance: compare with each %s's visit plan; the latest month may still receive late submissions.", tolower(ctx$geo_level)),
                  l = 0.45, t = 5.95, w = 8.55, h = 0.9, size = 9.5)
  dat <- ctx$data; n <- vapply(dat, nrow, integer(1))
  scope <- epi_district_scope(ctx$regions, ctx$provinces)
  reached <- sum(scope$DCode %in% epi_responses(dat)$DCode)
  nm <- length(unique(m$month))
  tl <- list(list(.epi_n(sum(n)), "Checklists", sprintf("%s per month on average", .epi_n(round(sum(n) / nm))), .RV$blue),
             list(.epi_n(n[["health"]]), "Health-center checklists", NULL, cols[[1]]),
             list(.epi_n(n[["session"]]), "Session checklists", NULL, cols[[2]]),
             list(.epi_n(n[["community"]]), "Community checklists",
                  sprintf("%s children checked", .epi_n(sum(dat$community$children[dat$community$children > 0], na.rm = TRUE))), cols[[3]]),
             list(sprintf("%s / %s", reached, nrow(scope)), "Districts reached", "1+ checklist this year", .RV$blue))
  for (i in seq_along(tl)) pres <- .rv_ktile(pres, 9.3, 1.42 + (i - 1) * 1.07, 3.55, 0.98, tl[[i]][[1]], tl[[i]][[2]],
                                             tl[[i]][[3]], accent = tl[[i]][[4]], vsize = 20)
  pres
}

# v0.10.0 (user request): same layout as the monthly slide, by calendar year, all years up
# to the report month (the report year is partial: Jan - report month). Counts only.
.rv_year_label <- function(ctx, y) ifelse(y == substr(ctx$ref, 1, 4) & substr(ctx$ref, 6, 7) != "12",
                                          sprintf("%s (Jan-%s)", y, month.abb[as.integer(substr(ctx$ref, 6, 7))]), y)
.rv_m_years <- function(pres, ctx) {
  dat <- ctx$data_all
  r <- epi_responses(dat); r <- r[!is.na(r$month), , drop = FALSE]
  r$year <- substr(r$month, 1, 4)
  # same row order as epi_responses(): pages in epi_pages order
  hist <- unlist(lapply(names(epi_pages), function(p) { x <- dat[[p]]; if (is.null(x) || !nrow(x)) logical()
                                                         else grepl("^Historic", x$Source %||% rep("", nrow(x))) }))
  hist <- hist[!is.na(epi_responses(dat)$month)]
  yrs <- if (nrow(r)) as.character(seq(min(as.integer(r$year)), as.integer(substr(ctx$ref, 1, 4)))) else character()
  pres <- .rv_slide(pres, ctx, "", "", note = if (substr(ctx$ref, 6, 7) == "12") "Year of the visit date"
                      else sprintf("Year of the visit date; %s covers Jan-%s only", substr(ctx$ref, 1, 4),
                                   month.abb[as.integer(substr(ctx$ref, 6, 7))]))
  if (!nrow(r)) return(epi_no_data(pres))
  m <- as.data.frame(table(year = factor(r$year, levels = yrs), checklist = factor(r$checklist, levels = unname(epi_pages))),
                     stringsAsFactors = FALSE)
  names(m)[3] <- "n"
  m$x <- factor(.rv_year_label(ctx, m$year), levels = .rv_year_label(ctx, yrs))
  cols <- stats::setNames(epi_colors$series[1:3], unname(epi_pages))
  m$checklist <- factor(m$checklist, levels = names(cols))
  ch <- mschart::ms_barchart(m, x = "x", y = "n", group = "checklist")
  ch <- mschart::as_bar_stack(ch, gap_width = 50)
  ch <- mschart::chart_data_fill(ch, values = cols)
  ch <- mschart::chart_data_stroke(ch, values = stats::setNames(rep("#FFFFFF", 3), names(cols)))
  ch <- mschart::chart_labels(ch, title = NULL, xlab = NULL, ylab = NULL)
  ch <- mschart::chart_ax_y(ch, num_fmt = "#,##0", limit_min = 0)
  ch <- .epi_ms_theme(ch, legend = "t", axis_size = 9)
  # v0.10.1 (user request): small value labels inside each segment
  ch <- mschart::chart_data_labels(ch, show_val = TRUE, position = "ctr", num_fmt = "#,##0")
  ch <- mschart::chart_labels_text(ch, values = lapply(cols, function(z) epi_fp(8, "#FFFFFF")))
  pres <- .epi_at(pres, ch, 0.4, 1.4, 8.6, 4.45)
  tot <- tapply(m$n, m$year, sum)[yrs]
  full <- tot[yrs != substr(ctx$ref, 1, 4) | substr(ctx$ref, 6, 7) == "12"]
  ry <- substr(ctx$ref, 1, 4)
  obs <- sprintf("%s checklists in %s.%s", .epi_n(tot[[ry]]), .rv_year_label(ctx, ry),
                 if (length(full)) sprintf(" Full years: highest %s %s, lowest %s %s (average %s per year).",
                                           names(full)[which.max(full)], .epi_n(max(full)), names(full)[which.min(full)],
                                           .epi_n(min(full)), .epi_n(round(mean(full)))) else "")
  hy <- sort(unique(r$year[hist]))
  .rv_log(ctx, "checklists_by_year", paste(obs, sprintf("Historic-file records: %s of %s (%s).", .epi_n(sum(hist)), .epi_n(length(hist)),
                                                      if (length(hy)) paste(range(hy), collapse = "-") else "none")))
  ver <- if (length(hy)) sprintf("Counts are submitted checklists, not performance. %s-%s come partly or fully from historic files (merged, duplicates removed); %s is a partial year - compare full years and each year's visit plan.",
                                 min(hy), max(hy), ry)
         else sprintf("Counts are submitted checklists, not performance; %s is a partial year - compare full years and each year's visit plan.", ry)
  pres <- .rv_obs(pres, obs, ver, l = 0.45, t = 5.95, w = 8.55, h = 0.9, size = 9.5)
  n <- vapply(dat, nrow, integer(1))
  scope <- epi_district_scope(ctx$regions, ctx$provinces)
  reached <- sum(scope$DCode %in% r$DCode)
  span <- sprintf("%s - %s", yrs[1], epi_month_label(ctx$ref))
  tl <- list(list(.epi_n(sum(n)), "Checklists", sprintf("%s, %s years", span, length(yrs)), .RV$blue),
             list(.epi_n(n[["health"]]), "Health-center checklists", NULL, cols[[1]]),
             list(.epi_n(n[["session"]]), "Session checklists", NULL, cols[[2]]),
             list(.epi_n(n[["community"]]), "Community checklists",
                  sprintf("%s children checked", .epi_n(sum(dat$community$children[dat$community$children > 0], na.rm = TRUE))), cols[[3]]),
             list(sprintf("%s / %s", reached, nrow(scope)), "Districts reached", sprintf("1+ checklist since %s", yrs[1]), .RV$blue))
  for (i in seq_along(tl)) pres <- .rv_ktile(pres, 9.3, 1.42 + (i - 1) * 1.07, 3.55, 0.98, tl[[i]][[1]], tl[[i]][[2]],
                                             tl[[i]][[3]], accent = tl[[i]][[4]], vsize = 20)
  pres
}

# ---- Year-to-date trend slides: one validated observation + one verification action each ----
# Figures come from the same helpers as the table on the slide. Months are
# cross-sectional samples (different facilities / sessions / children), so the
# wording never reads a difference between months as a change within the same units.
.rv_obs <- function(pres, obs, verify, l = 0.5, t = 5.93, w = 12.3, h = 0.6, size = 9.5) {
  pres <- .rv_text(pres, "", l, t, w, h, bg = .RV$tile)
  pres <- .rv_text(pres, "", l, t, 0.06, h, bg = .RV$blue)
  pres <- .rv_runs(pres, list(list("Observation: ", bold = TRUE, color = .RV$navy), list(obs)), l + 0.14, t + 0.01, w - 0.2, h / 2, size = size)
  .rv_runs(pres, list(list("Verify: ", bold = TRUE, color = "#C2410C"), list(verify)), l + 0.14, t + h / 2, w - 0.2, h / 2, size = size)
}
.rv_month_n <- function(d, months) vapply(months, function(m) sum(format(d$VisitDate, "%Y-%m") == m, na.rm = TRUE), numeric(1))
# Lowest category in the report month (context categories left out) and its monthly range
.rv_trend_obs_cat <- function(ctx, page, cats, unit) {
  d <- ctx$data[[page]]; tab <- .rv_cat_month(d, cats, ctx$months)
  tab <- tab[!grepl("(context)", tab$Category, fixed = TRUE), , drop = FALSE]
  rc <- epi_month_label(ctx$ref); mc <- epi_month_label(ctx$months); n <- .rv_month_n(d, ctx$months)
  if (!rc %in% names(tab) || all(is.na(tab[[rc]])))
    return(list(obs = sprintf("No %s in %s.", unit, ctx$ref_label), verify = "Confirm whether visits took place and were submitted."))
  i <- which.min(tab[[rc]]); v <- unlist(tab[i, mc]); ok <- !is.na(v)
  list(obs = sprintf("%s: lowest category %s %s. Its monthly score ranged %s (%s) to %s (%s); %s-%s %s per month.",
                     ctx$ref_label, tab$Category[i], .epi_pct(tab[[rc]][i]), .epi_pct(min(v[ok])), names(v)[ok][which.min(v[ok])],
                     .epi_pct(max(v[ok])), names(v)[ok][which.max(v[ok])], .epi_n(min(n[n > 0])), .epi_n(max(n)), unit),
       verify = sprintf("Different %s are assessed each month (cross-sectional): check the same facilities' records before calling a difference an improvement or decline.", unit),
       category = tab$Category[i], value = tab[[rc]][i])
}
.rv_m_hc_trends <- function(pres, ctx) {
  pres <- .rv_category_trends(pres, ctx, "health", .rv_hc_categories, "", tab_h = 4.4)
  if (!nrow(ctx$data$health)) return(pres)
  o <- .rv_trend_obs_cat(ctx, "health", .rv_hc_categories, "health-center assessments")
  o$verify <- "Different facilities are assessed each month (cross-sectional): check the same facilities' records before calling a difference an improvement or decline."
  .rv_log(ctx, "hc_trends", o$obs)
  .rv_obs(pres, o$obs, o$verify)
}
.rv_m_session_trends <- function(pres, ctx) {
  pres <- .rv_category_trends(pres, ctx, "session", .rv_session_categories, "", tab_h = 4.4)
  if (!nrow(ctx$data$session)) return(pres)
  o <- .rv_trend_obs_cat(ctx, "session", .rv_session_categories, "sessions")
  o$verify <- "Different sessions and facilities are observed each month (cross-sectional): do not read a difference between months as a change in the same sessions."
  .rv_log(ctx, "session_trends", o$obs)
  .rv_obs(pres, o$obs, o$verify)
}
.rv_m_district_region <- function(pres, ctx) {
  pres <- .rv_district_region(pres, ctx, tab_h = 4.3, caption = FALSE)
  gl <- ctx$geo_level; g <- tolower(gl)
  t <- epi_district_region_month(ctx$data, ctx$months, ctx$regions, ctx$provinces, by = gl)
  if (is.null(t) || !nrow(t)) return(pres)
  rc <- epi_month_label(ctx$ref); tot <- t[t[[1]] == "Total", ]; rg <- t[t[[1]] != "Total", , drop = FALSE]
  sh <- rg[[rc]] / rg$Districts; lo <- which.min(sh)
  obs <- sprintf("%s: %s of %s districts (%s) had at least one checklist; lowest %s %s %s/%s (%s); %s of %s districts had one in any month.",
                 ctx$ref_label, tot[[rc]], tot$Districts, .epi_pct(tot[[rc]] / tot$Districts), g, rg[[1]][lo], rg[[rc]][lo], rg$Districts[lo],
                 .epi_pct(sh[lo]), tot$`Any month`, tot$Districts)
  .rv_log(ctx, "district_region_month", obs)
  pres <- .rv_obs(pres, obs, sprintf("Reconcile each %s's districts with its monthly visit plan: presence of a checklist is not compliance with the plan; late submissions may still arrive.", g))
  .rv_text(pres, "Cell colour: red = few districts reporting that month, blue = most. Any checklist type counts (District Code).",
           0.5, 6.62, 9.0, 0.3, size = 9, italic = TRUE, color = .RV$muted)
}
.rv_m_community_trends <- function(pres, ctx) {
  pres <- .rv_cov_month(pres, ctx, tab_h = 4.4)
  d <- ctx$data$community
  if (!nrow(d)) return(pres)
  rc <- ctx$ref
  m <- vapply(ctx$months, function(mo) { x <- d[format(d$VisitDate, "%Y-%m") == mo, , drop = FALSE]
    if (!nrow(x)) return(c(NA, 0, 0)); cv <- epi_coverage(x, "Penta-3"); c(cv$pct[1], cv$vaccinated[1], cv$children[1]) }, numeric(3))
  ok <- !is.na(m[1, ]) & m[3, ] > 0; r <- match(rc, ctx$months)
  obs <- if (is.na(m[1, r])) sprintf("No community assessment with children in %s.", ctx$ref_label) else
    sprintf("%s: Penta-3 recorded for %s of assessed children (%s). Monthly values ranged %s to %s with %s-%s children assessed per month.",
            ctx$ref_label, .epi_pct(m[1, r]), .rv_nN(m[2, r], m[3, r]), .epi_pct(min(m[1, ok])), .epi_pct(max(m[1, ok])),
            .epi_n(min(m[3, ok])), .epi_n(max(m[3, ok])))
  .rv_log(ctx, "community_trends", obs)
  .rv_obs(pres, obs, "Different children and communities each month: not a cohort or population-coverage trend. Validate child lists and due-dose records before comparing months.")
}

# Verified action status from an action register, when one exists:
# data/action_status.csv with columns Issue (as on the tracker), Status, and
# optionally Month (YYYY-MM; blank = any month) and Verified_on. Nothing is
# inferred: without a matching row the status is "Awaiting verification".
.rv_action_status <- function(ctx, issues) {
  f <- file.path((ctx$paths %||% epi_paths())$root, "data", "action_status.csv")
  out <- list(status = rep("Awaiting verification", length(issues)), source = "no action register (data/action_status.csv not found)")
  if (!file.exists(f)) return(out)
  a <- tryCatch(utils::read.csv(f, stringsAsFactors = FALSE, check.names = FALSE), error = function(e) NULL)
  if (is.null(a) || !all(c("Issue", "Status") %in% names(a))) { out$source <- "action register unreadable or without Issue / Status columns"; return(out) }
  if ("Month" %in% names(a)) a <- a[is.na(a$Month) | !nzchar(a$Month) | a$Month == ctx$ref, , drop = FALSE]
  i <- match(issues, a$Issue)
  vo <- if ("Verified_on" %in% names(a)) a$Verified_on[i] else rep(NA, length(i))
  sv <- as.character(a$Status[i])
  out$status <- ifelse(is.na(i) | is.na(sv) | !nzchar(trimws(sv)), "Awaiting verification",
                       ifelse(!is.na(vo) & nzchar(vo), sprintf("%s (%s)", a$Status[i], vo), a$Status[i]))
  out$source <- sprintf("action register %s: %s of %s issues matched", basename(f), sum(!is.na(i)), length(issues))
  out
}

# v0.13.0 (user): columns hidden "for now" - still built (status still read from the register),
# not shown. Empty this vector to show them again.
.RV_TRACKER_HIDDEN <- c("Accountable function", "Target", "Verification status")
# v0.13.0: plain-language headers for the tracker columns (internal name -> slide header)
.RV_TRACKER_HEAD <- c(Priority = "#", Issue = "Finding", Geography = "Where (this month's figures)",
                      `Accountable function` = "Accountable function", `Verification task` = "What to verify",
                      Target = "Target", `Closure evidence` = "Evidence needed to close",
                      `Verification status` = "Verification status", `Evidence slide` = "Source slide")
.rv_m_tracker <- function(pres, ctx) {
  pres <- .rv_slide(pres, ctx, "", "", note = sprintf("One follow-up action per finding on %s (same numbers and order); figures as on the source slide, with its sample-size rules",
                                                    .rv_ref(ctx, "exec_findings") %||% "the executive findings slide"))
  h <- ctx$data$health; s <- ctx$data$session; cm <- ctx$data$community
  if (!nrow(h) || !nrow(s) || !nrow(cm)) return(epi_no_data(pres, "Insufficient data to generate the action tracker"))
  rp <- .rv_reporting(ctx); ml <- month.abb[as.integer(substr(ctx$ref, 6, 7))]
  gaps <- if (!is.null(rp$silent) && nrow(rp$silent)) .rv_list(sprintf("%s %s/%s", rp$silent$Province, rp$silent$`Not reporting`,
                                                                         rp$silent$Districts), 3) else "none"
  comp <- .rv_completion_by(h, "outreach", ctx$geo_level); comp <- comp[!is.na(comp$rate), ]   # v0.16.0: follows the filter
  comp_geo <- if (nrow(comp)) { cw <- comp[which.min(comp$rate), ]
    sprintf("%s: %s of %s planned (%s)", cw$group, .epi_n(cw$conducted), .epi_n(cw$planned), .epi_pct(cw$rate)) } else "No planned outreach recorded"
  keys <- c("pemt_mobile_supervision", "ngo_mobile_supervision")
  sup <- .rv_matrix(h, epi_health_indicators[epi_health_indicators$key %in% keys, ], ctx$geo_level)
  sup_geo <- if (!is.null(sup) && nrow(sup)) {
    sw <- sup[order(sup$pct), ][1, ]; both <- sup[sup$group == sw$group, ]
    sprintf("%s: %s", sw$group, paste(sprintf("%s %s (%s)", c(pemt_mobile_supervision = "PEMT", ngo_mobile_supervision = "NGO")[both$key],
                                              .rv_nN(round(both$pct * both$Total), both$Total), .epi_pct(both$pct)), collapse = ", "))
  } else "No facility with mobile sessions planned"
  pr <- .rv_safety_priority(s)
  safety_where <- if (nrow(pr$eligible)) .rv_list(sprintf("%s %s", pr$eligible$Province, .rv_nN(pr$eligible$n, pr$eligible$N)), 3) else "No eligible province flagged"
  pv <- .rv_pv_coverage(cm, "Penta-3"); ok <- .rv_valid(pv, .RV_MIN_CHILD); lp <- pv[ok, ][which.min(pv$value[ok]), ]
  ev <- function(id) { x <- .rv_ref(ctx, id); if (is.null(x)) "-" else sub("^slide ", "", x) }
  rows <- data.frame(
    Priority = 1:5,
    Issue = c("District reporting gaps", "Outreach implementation gap", "Applicable mobile supervision gap",
              "Priority session-safety exceptions", "Low Penta-3 status among assessed children"),
    Geography = c(sprintf("%s districts without a checklist in %s (%s none since Jan); largest: %s", rp$n[2] + rp$n[3], ml, rp$n[3], gaps),
                  comp_geo, sup_geo, safety_where,
                  if (nrow(lp)) sprintf("%s: %s (%s)", lp$province, .rv_nN(lp$fav, lp$n), .epi_pct(lp$value)) else "-"),
    `Accountable function` = c("REMT/PEMT focal points", "PEMT + implementing NGO", "PEMT + NGO supervisors",
                               "PEMT/REMT EPI teams", "PEMT/NGO follow-up teams"),
    `Verification task` = c("Reconcile Kobo submissions with visit records", "Verify plans, access constraints and over-plan records",
                            "Check applicable mobile plans and supervision logbooks", "Trace checklist, facility, date and corrective response",
                            "Validate child records, eligibility and due-dose follow-up"),
    Target = rep("Next review", 5),
    `Closure evidence` = c("Matched submission or documented reason", "Corrected plan and verified completion",
                           "Signed supervision log", "Facility verification and corrective action",
                           "Validated child list and follow-up record"),
    Evidence = c(ev("district_reach"), ev("implementation"), ev("supervision"), ev("safety_practice"), ev("community_status")),
    check.names = FALSE)
  names(rows)[names(rows) == "Evidence"] <- "Evidence slide"
  st <- .rv_action_status(ctx, rows$Issue)
  rows$`Verification status` <- st$status
  rows <- rows[, c(setdiff(names(rows), c("Verification status", "Evidence slide")), "Verification status", "Evidence slide")]
  .rv_log(ctx, "action_tracker", sprintf("Status source: %s; columns hidden on the slide: %s", st$source,
                                         if (length(.RV_TRACKER_HIDDEN)) paste(.RV_TRACKER_HIDDEN, collapse = ", ") else "none"))
  wd <- c(Priority = 0.6, Issue = 1.5, Geography = 2.45, `Accountable function` = 1.3, `Verification task` = 1.85, Target = 0.7,
          `Closure evidence` = 1.7, `Verification status` = 1.15, `Evidence slide` = 0.7)
  rows <- rows[, setdiff(names(rows), .RV_TRACKER_HIDDEN), drop = FALSE]
  wd <- wd[names(rows)]
  # v0.13.0: the priority colours were fixed per row (no rule behind them), so the # column is
  # neutral; the number is the finding's number on the executive slide.
  ft <- flextable::flextable(rows)
  ft <- flextable::set_header_labels(ft, values = as.list(.RV_TRACKER_HEAD[names(rows)]))
  ft <- flextable::border_remove(ft); ft <- flextable::font(ft, fontname = epi_font, part = "all")
  ft <- flextable::fontsize(ft, size = 10, part = "all"); ft <- flextable::bold(ft, part = "header")
  ft <- flextable::color(ft, color = .RV$navy, part = "header")
  ft <- flextable::bold(ft, j = c("Priority", "Issue"), part = "body")
  ft <- flextable::bg(ft, i = c(2, 4), j = seq_len(ncol(rows)), bg = "#F6F8FA", part = "body")
  ft <- flextable::hline_bottom(ft, border = officer::fp_border(color = .RV$navy, width = 1), part = "header")
  if ("Verification status" %in% names(rows)) {
    aw <- which(st$status == "Awaiting verification")
    if (length(aw)) {
      ft <- flextable::italic(ft, i = aw, j = "Verification status", part = "body")
      ft <- flextable::color(ft, i = aw, j = "Verification status", color = "#B45309", part = "body")
    }
  }
  ft <- flextable::vline(ft, j = 1:(ncol(rows) - 1), border = officer::fp_border(color = "#D9E2EC", width = 0.6), part = "all")
  ft <- flextable::align(ft, j = intersect(c("Priority", "Target", "Evidence slide"), names(rows)), align = "center", part = "all")
  ft <- flextable::valign(ft, valign = "center", part = "body")
  ft <- flextable::padding(ft, padding = 5, part = "all")
  ft <- flextable::width(ft, j = seq_len(ncol(rows)), width = unname(wd))
  .epi_at(pres, .rv_fit(ft, 12.3, 5.0, max_row = 0.95), 0.5, 1.45, 12.3, 5.0)
  pres <- .rv_text(pres, paste("Finding = the issue on the executive slide. Where = provinces / regions with the largest gap this month.",
                               "What to verify = the check before any corrective action. Evidence needed to close = what shows the action is done."),
                   0.5, 6.5, 12.3, 0.4, size = 8.5, italic = TRUE, color = .RV$muted)
  pres
}

.rv_m_notes <- function(pres, ctx) {
  pres <- .rv_slide(pres, ctx, "", "")
  man <- ctx$manifest
  parts <- unique(man$part)
  struct <- sprintf("Structure: %s. Every indicator stays in the dashboard app (Health center, Session, Community pages).",
                    paste(sprintf("%s = slides %s", parts, vapply(parts, function(p) .rv_part_range(man, p), character(1))), collapse = "; "))
  lines <- c(
    sprintf("Source: KoboToolbox Routine EPI checklist (export EPI_BACKUP), unchanged form. Report month = %s; year to date = %s; month = month of the visit date.",
            ctx$ref_label, ctx$ytd_label),
    struct,
    "Reporting presence: districts with at least one checklist / districts of the selected regions in the boundary file (District Code). Presence is not compliance with a supervision plan.",
    "Yes/No indicators: favourable answers / valid Yes + No answers; blanks excluded, so denominators (n/N) differ by question. Vaccines/supplies multi-select is excluded from scores.",
    sprintf("Category %% = Mean Favorable-Response Score (%%): equal-weight mean of the applicable question rates - descriptive, NOT an all-criteria compliance rate. Expired vaccine and VVM 3/4 reverse-coded. Questions, n/N and records not counted: %s.",
            paste(c(.rv_ref(ctx, "annex_hc_questions"), .rv_ref(ctx, "annex_session_questions")), collapse = " and ")),
    "Supervision: four questions kept separate. PEMT mobile = monthly, NGO mobile and both outreach questions = quarterly (form wording); periods never combined. Mobile rates only where mobile sessions planned > 0.",
    sprintf("Implementation: completion = conducted / planned, records with planned > 0. A duplicate facility-month (district, facility, year, month) counts once at every level: %s. Every duplicate is listed in the data-quality report.", .RV_DEDUP_RULE),
    "Safety: a session is flagged once when any of 6 priority items is unfavourable (carrier + icepacks, expired vaccine, VVM 3/4, safety box, technique, open-vial); AEFI awareness is reported separately. Ranking needs 3+ sessions.",
    "Community: recorded vaccinated / children 12-23 m checked, not population coverage. The deployed Kobo form (version deployed 14 May 2026, checked 20 Nov 2026: no repeat group, no age field) and the export record only an aggregate count of children 12-23 m, so inclusion of 24-month-olds cannot be checked. Measles-2 eligibility not applied.",
    sprintf("Map colours are descriptive screening bands (green >= %d%%, amber %d-%d%%, red < %d%%), not approved performance targets. Grey: low sample (< 3 assessments / sessions, < 10 children), not applicable, no observations.",
            .RV_GOOD * 100, .RV_WARN * 100, .RV_GOOD * 100 - 1, .RV_WARN * 100),
    "Trends: each month is a different sample of facilities, sessions and children (cross-sectional); a difference between months is not a change within the same units. Action status = action register, otherwise 'Awaiting verification'.")
  .rv_bullets(pres, lines, 0.5, 1.38, 12.3, 5.62, size = 9.5)
}

# ---- Technical annex modules ------------------------------------------------------
# One question: records, applicable records (mobile supervision: mobile sessions
# planned > 0), valid Yes/No answers, favourable answers (expired / VVM: "No"),
# blanks among applicable records, not applicable, favourable rate.
.rv_qstats <- function(d, key) {
  app <- .rv_applicable(d, key); o <- epi_yn_overall(app, key)
  data.frame(records = nrow(d), applicable = nrow(app), valid = o$Total, favourable = .rv_fav(key, o),
             blank = nrow(app) - o$Total, not_applicable = nrow(d) - nrow(app),
             rate = if (o$Total > 0) .rv_fav(key, o) / o$Total else NA_real_, stringsAsFactors = FALSE)
}

# Question dictionary behind the Mean Favorable-Response Scores (one row per
# question, report-month data): checklist, category, question text, scoring rule,
# denominators and excluded records. Written as a CSV next to the deck.
epi_review_question_dictionary <- function(data) {
  one <- function(page, cats, defs_all) {
    d <- data[[page]]
    do.call(rbind, lapply(names(cats), function(nm) do.call(rbind, lapply(cats[[nm]], function(k) {
      df <- defs_all[defs_all$key == k, ]; q <- .rv_qstats(d, k)
      data.frame(checklist = epi_pages[[page]], category = nm, key = k, short_label = df$label, question = df$column,
                 favourable_answer = if (k %in% .RV_CRITICAL) "No (reverse-coded)" else "Yes",
                 applicability = if (k %in% c("pemt_mobile_supervision", "ngo_mobile_supervision")) "facilities with mobile sessions planned > 0" else "all records",
                 q, scoring = "category score = equal-weight mean of question rates (Mean Favorable-Response Score); not all-criteria compliance",
                 stringsAsFactors = FALSE)
    }))))
  }
  rbind(one("health", .rv_hc_categories, epi_health_indicators), one("session", .rv_session_categories, epi_session_indicators))
}

# Data-quality exceptions for the report month (one row per record or province).
# Nothing is corrected: `handling` says how the deck treats the record.
epi_review_dq_exceptions <- function(data) {
  cols <- c("Region", "Province", "District", "Facility", "VisitDate", "kobo_id")
  rows <- list()
  add <- function(check, checklist, d, detail, handling) {
    if (!nrow(d)) return(invisible())
    x <- as.data.frame(lapply(stats::setNames(cols, cols), function(k) if (k %in% names(d)) as.character(d[[k]]) else NA_character_),
                       stringsAsFactors = FALSE)
    rows[[length(rows) + 1]] <<- data.frame(check = check, checklist = checklist, x, detail = detail, handling = handling, stringsAsFactors = FALSE)
  }
  h <- data$health; s <- data$session; cm <- data$community
  if (nrow(h)) {
    dp <- .rv_completion_dups(h)
    if (nrow(dp)) add("Duplicate facility-month", "Health center", dp,
                      sprintf("outreach %s/%s, mobile %s/%s; %s; %s", dp$outreach_conducted, dp$outreach_planned, dp$mobile_conducted, dp$mobile_planned,
                              ifelse(dp$same_values, "same values as the other submission", "values differ from the other submission"),
                              ifelse(dp$same_date, "same visit date", "different visit dates - verify whether two visits")),
                      ifelse(dp$kept, "counted (authoritative record)", "not counted in completion"))
    hd <- .rv_dedup_fm(h)
    for (type in c("outreach", "mobile")) {
      p <- hd[[paste0(type, "_planned")]]; c <- hd[[paste0(type, "_conducted")]]; i <- which(!is.na(p) & !is.na(c) & p > 0 & c > p)
      add(paste("Conducted > planned,", type), "Health center", hd[i, , drop = FALSE], sprintf("%s conducted of %s planned", c[i], p[i]),
          "kept as recorded (completion can exceed 100%)")
    }
    i <- which(is.na(hd$outreach_planned) & is.na(hd$mobile_planned))
    add("No planned sessions recorded", "Health center", hd[i, , drop = FALSE], "outreach and mobile planned both blank",
        "not counted in completion")
    i <- which(is.na(h$DCode) | !h$Province %in% .rv_provs())
    add("Location not matched", "Health center", h[i, , drop = FALSE], "no District Code or province not in the boundary file", "not mapped")
  }
  if (nrow(s)) {
    sf <- .rv_safety(s); i <- which(!sf$valid)
    add("No priority safety item answered", "Session", s[i, , drop = FALSE], "all 6 priority safety items blank", "not counted in the safety-exception denominator")
    i <- which(is.na(s$DCode) | !s$Province %in% .rv_provs())
    add("Location not matched", "Session", s[i, , drop = FALSE], "no District Code or province not in the boundary file", "not mapped")
  }
  if (nrow(cm)) {
    mcols <- intersect(epi_markers$key, names(cm))
    if (length(mcols)) {
      mx <- as.matrix(cm[, mcols, drop = FALSE]); ch <- cm$children
      over <- which(!is.na(ch) & ch > 0 & apply(mx > ch, 1, any, na.rm = TRUE))
      add("Antigen count > children checked", "Community", cm[over, , drop = FALSE],
          vapply(over, function(r) paste(epi_markers$label[match(mcols[which(mx[r, ] > ch[r])], epi_markers$key)], collapse = ", "), character(1)),
          "kept as recorded")
      nz <- which((is.na(ch) | ch == 0) & apply(mx > 0, 1, any, na.rm = TRUE))
      add("Vaccinated counts without children checked", "Community", cm[nz, , drop = FALSE], "children 12-23 m blank or 0", "excluded from status rates")
    }
    drp <- epi_dropout(cm, "Province"); chp <- epi_coverage(cm, "Penta-3", by = "Province")
    neg <- drp[!is.na(drp$dropout) & drp$dropout < 0 & drp$group %in% chp$group[chp$children >= .RV_MIN_CHILD], ]
    if (nrow(neg)) add("More Penta-3 than Penta-1 (province)", "Community", data.frame(Province = neg$group),
                       sprintf("Penta-1 to Penta-3 difference %s", .epi_pct(neg$dropout, 1)), "kept (not set to zero); validate child records")
    add("Child age not collected", "Community", data.frame(Province = NA),
        "deployed Kobo form (version deployed 14 May 2026) and export record an aggregate count of children 12-23 months, no child-level age field; 24-month-olds cannot be identified or excluded", "information")
  }
  if (!length(rows)) return(data.frame(check = character(), checklist = character()))
  out <- do.call(rbind, rows); rownames(out) <- NULL
  out
}

# Question x area table with national n/N and records not counted (blank / not applicable)
.rv_question_annex <- function(pres, ctx, d, cats, defs_all, id, map_ref, note) {
  pres <- .rv_slide(pres, ctx, "", "", note = .rv_note(note, if (!is.null(map_ref)) paste("Category maps:", map_ref)))
  if (!nrow(d)) return(epi_no_data(pres))
  keys <- unlist(cats, use.names = FALSE)
  defs <- .rv_defs(defs_all[match(keys, defs_all$key), ])
  short <- c("Planning and microplanning" = "Planning", "Staff and community readiness" = "Readiness", "Cold-chain management" = "Cold chain",
             "Recording and reporting" = "Recording", "Defaulter follow-up" = "Defaulter", "Outreach supervision" = "Outreach supervision",
             "Mobile supervision" = "Mobile supervision", "Outreach proximity (context)" = "Outreach proximity",
             "Session readiness" = "Readiness", "Vaccine management" = "Vaccine management", "Administration and safety" = "Administration and safety",
             "Recording" = "Recording", "Caregiver communication" = "Caregiver communication")
  cat_of <- rep(unname(ifelse(is.na(short[names(cats)]), names(cats), short[names(cats)])), lengths(cats))
  mat <- .rv_matrix(d, defs, ctx$geo_level)
  flip <- mat$key %in% .RV_CRITICAL; mat$pct[flip] <- 1 - mat$pct[flip]
  groups <- sort(unique(mat$group))
  rev_lab <- c(expired = "No expired vaccine (reversed)", vvm = "No VVM stage 3/4 (reversed)")
  tab <- data.frame(Category = cat_of, Question = ifelse(defs$key %in% names(rev_lab), rev_lab[defs$key], defs$label),
                    stringsAsFactors = FALSE)
  for (g in groups) { x <- mat[mat$group == g, ]; tab[[g]] <- x$pct[match(defs$key, x$key)] }
  q <- do.call(rbind, lapply(defs$key, function(k) .rv_qstats(d, k)))
  tab$National <- q$rate
  tab$`n / N` <- .rv_nN(q$favourable, q$valid)
  # v0.13.0 (user: "Not counted" unclear): checklists left out of N, by reason
  tab$`Left out of N` <- mapply(function(b, na) { x <- c(if (b > 0) sprintf("%s blank", b), if (na > 0) sprintf("%s n/a", na))
                                                    if (length(x)) paste(x, collapse = ", ") else "none" }, q$blank, q$not_applicable)
  pc <- c(groups, "National")
  ft <- .rv_heat_ft(tab, pc, font_size = 8)
  ft <- flextable::merge_v(ft, j = "Category")
  ft <- flextable::valign(ft, j = "Category", valign = "top", part = "body")
  ft <- flextable::bold(ft, j = c("Category", "National"), part = "all")
  ft <- flextable::align(ft, j = 1:2, align = "left", part = "all")
  ft <- flextable::color(ft, j = "Left out of N", color = .RV$muted, part = "body")
  ft <- flextable::padding(ft, padding.top = 0.5, padding.bottom = 0.5, part = "all")
  ft <- flextable::fit_to_width(ft, max_width = 12.3)
  ft <- flextable::width(ft, j = seq_len(ncol(tab)), width = ft$body$colwidths * 12.3 / sum(ft$body$colwidths))
  ft <- flextable::height_all(ft, height = min(0.215, 5.25 / (nrow(tab) + 1)), part = "all")
  pres <- .epi_at(pres, ft, 0.5, 1.36, 12.3, 5.3)
  pres <- .rv_text(pres, paste("% = favourable answers / Yes-No answers, report month. n / N = the national numbers behind the National %.",
                               "Left out of N: blank = question not answered; n/a = question does not apply to that checklist (e.g. mobile supervision where no mobile session was planned).",
                               "Category score (maps) = mean of its question rates, equal weight."),
                   0.5, 6.58, 7.5, 0.55, size = 8, italic = TRUE, color = .RV$muted)
  .rv_log(ctx, id, sprintf("%s questions by %s with national n/N and records not counted (blank %s, not applicable %s).", length(keys),
                           tolower(ctx$geo_level), sum(q$blank), sum(q$not_applicable)))
  .rv_rag_legend(pres, 9.65, 6.72)
}
.rv_m_annex_hc_questions <- function(pres, ctx)
  .rv_question_annex(pres, ctx, ctx$data$health, .rv_hc_categories, epi_health_indicators, "annex_hc_questions", .rv_ref(ctx, "hc_thematic"),
                     "Favourable answers / valid Yes-No answers; mobile supervision: facilities with mobile sessions planned")
.rv_m_annex_session_questions <- function(pres, ctx)
  .rv_question_annex(pres, ctx, ctx$data$session, .rv_session_categories, epi_session_indicators, "annex_session_questions",
                     .rv_ref(ctx, "session_thematic"), "Favourable answers / valid Yes-No answers; expired vaccine and VVM 3/4 reverse-coded (No = favourable)")

.rv_m_annex_register <- function(pres, ctx) {
  s <- ctx$data$session
  pres <- .rv_slide(pres, ctx, "", "", note = .rv_note("Sessions with any of six priority items unfavourable; critical items (expired / VVM) shaded",
                                                       if (!is.null(.rv_ref(ctx, "safety_practice"))) paste("Item maps:", .rv_ref(ctx, "safety_practice"))))
  if (!nrow(s)) return(epi_no_data(pres))
  sf <- .rv_safety(s); defs <- .rv_defs(epi_session_indicators)
  lab <- defs$label[match(.RV_SAFETY_KEYS, defs$key)]; names(lab) <- .RV_SAFETY_KEYS
  fl <- which(sf$exception)
  if (!length(fl)) return(epi_no_data(pres, "No session with a priority safety exception"))
  items <- vapply(fl, function(r) paste(lab[.RV_SAFETY_KEYS[which(sf$bad[r, ] %in% TRUE)]], collapse = ", "), character(1))
  crit <- vapply(fl, function(r) any(sf$bad[r, .RV_CRITICAL] %in% TRUE), logical(1))
  reg <- data.frame(Region = s$Region[fl], Province = s$Province[fl], District = s$District[fl], Facility = s$Facility[fl],
                    Date = format(s$VisitDate[fl], "%d %b %Y"), Session = s$SessionType[fl], `Kobo _id` = as.character(s$kobo_id[fl]),
                    `Unfavourable items` = items, check.names = FALSE, stringsAsFactors = FALSE)
  ord <- order(!crit, reg$Region, reg$Province, reg$District); reg <- reg[ord, ]; crit <- crit[ord]
  shown <- head(reg, 22)
  cnt <- colSums(sf$bad, na.rm = TRUE)
  st <- .rv_action_status(ctx, "Priority session-safety exceptions")
  pres <- .rv_text(pres, sprintf("%s of %s assessed sessions flagged%s. By item: %s.", nrow(reg), sf$N,
                                 if (nrow(reg) > nrow(shown)) sprintf("; first %s shown, all in the app (Session page)", nrow(shown)) else "",
                                 paste(sprintf("%s %s", lab, cnt), collapse = ", ")),
                   0.5, 1.36, 12.3, 0.3, size = 10.5, bold = TRUE, color = .RV$navy)
  pres <- .rv_text(pres, sprintf("Verification status: %s%s. AEFI awareness is not one of the six items.", st$status,
                                 if (st$status == "Awaiting verification") " (no action register on file)" else ""),
                   0.5, 1.64, 12.3, 0.26, size = 9.5, italic = TRUE, color = "#B45309")
  ft <- flextable::flextable(shown)
  ft <- flextable::border_remove(ft); ft <- flextable::font(ft, fontname = epi_font, part = "all")
  ft <- flextable::fontsize(ft, size = if (nrow(shown) > 16) 8.5 else 10, part = "all"); ft <- flextable::bold(ft, part = "header")
  ft <- flextable::color(ft, color = .RV$navy, part = "header")
  ft <- flextable::hline(ft, border = officer::fp_border(color = "#E6EBF0", width = 0.5), part = "body")
  ft <- flextable::hline_bottom(ft, border = officer::fp_border(color = .RV$navy, width = 1), part = "header")
  ci <- which(crit[seq_len(nrow(shown))])
  if (length(ci)) ft <- flextable::bg(ft, i = ci, bg = .RV$bad, part = "body")
  ft <- flextable::padding(ft, padding.top = 1.5, padding.bottom = 1.5, padding.left = 3, padding.right = 3, part = "all")
  ft <- flextable::width(ft, j = 1:8, width = c(1.1, 1.2, 1.4, 2.0, 1.05, 0.8, 1.05, 3.7))
  ft <- .rv_fit(ft, 12.3, 4.85, max_row = 0.3)
  pres <- .epi_at(pres, ft, 0.5, 1.95, 12.3, 4.85)
  .rv_log(ctx, "annex_safety_register", sprintf("%s flagged sessions listed (%s critical).", nrow(reg), sum(crit)))
  pres
}

# ---- Build -------------------------------------------------------------------------
# data: the three tables filtered by region / province only (the period comes
# from ref_month: the report month and its year to date). ref_month = "YYYY-MM";
# NULL = last complete month (epi_ref_month()). One deck: every slide of the
# manifest. Returns the file path with attributes "manifest" (with slide
# numbers) and "log" (notes written by the modules).
epi_build_review_deck <- function(data, file, filters = list(), geo_choice = "Auto", as_of = NA, paths = epi_paths(),
                                  ref_month = NULL, progress = NULL, ...) {
  step <- function(msg) if (is.function(progress)) progress(msg)
  ref <- if (length(ref_month) && nzchar(ref_month)) ref_month else epi_ref_month(data)
  months <- epi_ytd_months(ref)
  prev <- .epi_add_months(ref, -1)
  base_filters <- filters[c("regions", "provinces")]
  ref_label <- format(as.Date(paste0(ref, "-01")), "%B %Y")
  ytd_label <- if (length(months) > 1) paste(month.abb[1], "-", epi_month_label(ref)) else epi_month_label(ref)
  man <- epi_review_manifest()
  geo_level <- epi_geo_level(geo_choice, filters$regions, filters$provinces)
  # all years up to the end of the report month (period "all")
  data_all <- lapply(data, function(d) d[!is.na(d$VisitDate) & .epi_month_key(d) <= ref, , drop = FALSE])
  y0 <- suppressWarnings(min(unlist(lapply(data_all, function(d) as.integer(format(d$VisitDate, "%Y")))), na.rm = TRUE))
  years_label <- if (is.finite(y0) && y0 < as.integer(substr(ref, 1, 4))) paste(y0, "-", epi_month_label(ref)) else ytd_label
  fill <- function(x) {
    x <- gsub("{ref}", ref_label, x, fixed = TRUE); x <- gsub("{ytd}", ytd_label, x, fixed = TRUE)
    x <- gsub("{years}", years_label, x, fixed = TRUE)
    x <- gsub("{geo}", tolower(geo_level), x, fixed = TRUE)
    x <- gsub("{community_status}", as.character(man$order[match("community_status", man$id)]), x, fixed = TRUE)
    x
  }
  man$title <- fill(man$title); man$kicker <- fill(man$kicker)
  man$kicker[man$deck == "annex"] <- paste0("Technical annex ", man$annex_label[man$deck == "annex"], " | ",
                                            man$kicker[man$deck == "annex"], " | ", ref_label)
  parts <- unique(man$part)
  contents <- data.frame(part = parts, range = vapply(parts, function(p) .rv_part_range(man, p), character(1)),
                         color = unname(.RV_PART_COL[parts]), stringsAsFactors = FALSE)

  ctx <- list(regions = filters$regions, provinces = filters$provinces, geo_level = geo_level, as_of = as_of,
              filter_label = if (length(unlist(base_filters))) epi_filter_label(base_filters) else "All regions",
              ref = ref, ref_label = ref_label, ytd_label = ytd_label, months = months, page_no = new.env(),
              integrated = TRUE, manifest = man, log = new.env(), contents = contents, paths = paths,
              source_note = epi_source_note(epi_subset_months(data, months), "Source: KoboToolbox (EPI_BACKUP)"))
  ctx$page_no$n <- 1; ctx$log$rows <- list()
  ytd <- ctx; ytd$data <- epi_subset_months(data, months); ytd$period <- ytd_label
  last <- ctx; last$data <- epi_subset_months(data, ref); last$data_prev <- epi_subset_months(data, prev)
  last$period <- ref_label; last$ytd <- ytd
  ytd$ytd <- ytd
  allp <- ytd; allp$data_all <- data_all; allp$period <- years_label

  pres <- officer::read_pptx(.epi_review_template())
  for (i in seq_len(nrow(man))) {
    m <- man[i, ]
    cx <- switch(m$period, ytd = ytd, all = allp, last)
    cx$mod <- if (m$id == "cover") NULL else list(kicker = m$kicker, title = m$title, part = m$part)
    step(m$title)
    pres <- get(m$module, mode = "function")(pres, cx)
    if (length(pres) != i) stop(sprintf("Deck module '%s' made %s slides; each module must add exactly one", m$id, length(pres) - i + 1))
  }
  step("Writing file")
  pres <- epi_free_shapes(pres)   # v0.11.4: plain movable text boxes, not untyped placeholders
  print(pres, target = file)
  log <- if (length(ctx$log$rows)) do.call(rbind, ctx$log$rows) else data.frame(module = character(), decision = character())
  invisible(structure(file, manifest = man, log = log))
}
