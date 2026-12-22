# A printable dossier report (2026-12-20): one self-contained HTML page with the plan as
# profiled, the evidence tier, how the close precedents ended, every precedent with its
# similarity levels and outcome, the user's answers and overrides, the advisor's checked
# suggestions, the background forecast, and the run's settings. Built from the dossier
# state alone, so the app and scripts give the same page. No model calls.

TIER_TEXT <- c(too_few = "Too few similar precedents to show a failure rate",
               indicative = "Indicative: enough precedents for a rough rate",
               informative = "Informative: precise enough to compare designs")
TIER_WORDS <- c(too_few = "Too few", indicative = "Indicative", informative = "Informative")
OUTCOME_NOTE <- paste("Each close precedent counted once; hover a slice for its trials. A failure is a stop within four years of the start for a recruitment reason;",
                      "a trial that stopped later, or was still open when its four years ended, does not count as one, whatever its reason.",
                      "Stop categories follow Bowling et al. (2026).")
WEIGHT_NOTE <- paste("Weight: similarity to the plan over every attribute (tumour and setting, line, biomarker, eligibility and design), relative to the most similar precedent (1.00); higher is more similar.",
                     "A precedent is close when it is same or adjacent on tumour and line alone, so a trial that differs on line can still carry a high weight.")
.na_word <- function(x, word = "not available") { x <- as.character(x); ifelse(is.na(x) | !nzchar(x), word, htmltools::htmlEscape(x)) }
.elig_words <- function(t) ifelse(!(t$read_elig %||% TRUE), "not read", ifelse(is.na(t$elig_cats) | !nzchar(t$elig_cats), "none listed",
                                  vapply(strsplit(as.character(t$elig_cats), ";", fixed = TRUE), function(k) paste(field_words(k), collapse = ", "), "")))

REPORT_CSS <- "
body{font-family:'Segoe UI',system-ui,sans-serif;color:#1f2933;max-width:1100px;margin:24px auto;padding:0 16px;font-size:14px;line-height:1.45}
h1{font-size:22px;margin-bottom:2px;color:#10243a}h2{font-size:17px;margin-top:28px;border-bottom:1px solid #dbe6ef;padding-bottom:4px;color:#10243a}
.muted{color:#6b7a8c;font-size:12px}.box{box-sizing:border-box;display:inline-block;vertical-align:top;width:48%;margin:0 1% 10px 0;padding:10px 12px;border:1px solid #d8dee6;border-radius:6px}
.box .v{font-size:20px;font-weight:600}.warn{border-left:4px solid #e0a21b;background:#fffaf0;padding:8px 12px;margin:10px 0}
table{border-collapse:collapse;width:100%;margin:8px 0;font-size:12px}th,td{border:1px solid #d8dee6;padding:4px 6px;text-align:left;vertical-align:top}
th{background:#f3f6f9}tr.close td:first-child{border-left:4px solid #1d76c2}.fail{color:#b42318}.pass{color:#1b7f3b}
.lv{min-width:0;padding:1px 6px}.wbar{width:40px}
.panel{border:1px solid #dbe6ef;border-radius:8px;padding:12px 14px;margin:10px 0}.funnel{display:flex;gap:8px;margin:6px 0 10px}
.fs{flex:1;background:#f4f7fa;border-radius:6px;padding:8px 10px}.fs:last-child{background:#e3f0fb}.fs .v,.tierline .v{font-size:20px;font-weight:600}
.tierline{border-top:1px solid #eef2f6;padding-top:8px}
@media print{body{margin:0;max-width:none}h2{page-break-after:avoid}tr{page-break-inside:avoid}}
"

.rp_table <- function(df, cls = NULL) {
  if (is.null(df) || !nrow(df)) return(htmltools::p(class = "muted", "None."))
  htmltools::tags$table(htmltools::tags$thead(htmltools::tags$tr(lapply(names(df), htmltools::tags$th))),
    htmltools::tags$tbody(lapply(seq_len(nrow(df)), function(i) htmltools::tags$tr(class = cls[i],
      lapply(df[i, , drop = TRUE], function(x) htmltools::tags$td(htmltools::HTML(as.character(x))))))))
}
.rp_esc <- function(x) htmltools::htmlEscape(ifelse(is.na(x), "", as.character(x)))

# `adv`: the advisor result as the app keeps it (list with out and table), or NULL.
dossier_report_html <- function(state, adv = NULL) {
  st <- state; ev <- st$evidence; o <- ev$overall; f <- st$result$forecast; bs <- st$base; p <- st$profile; m <- st$meta
  H <- htmltools::tags
  pv <- function(k) { x <- .s(p[[k]]$value); if (!nzchar(x) || x == "NOT_STATED") "not stated in the plan" else value_label(k, x) }
  labels <- c(purpose = "Trial purpose", indication = "Tumour and setting", line_of_therapy = "Line of therapy",
              biomarker = "Biomarker selection", intervention = "Intervention", comparator = "Comparator",
              primary_endpoint = "Primary endpoint", statistical_assumptions = "Statistical assumptions",
              enrollment = "Planned enrollment", accrual_months = "Accrual period (months)", sites = "Number of sites",
              countries = "Countries", sponsor_name = "Sponsor", sponsor_class = "Sponsor class", planned_start = "Planned start")
  labels <- labels[names(labels) %in% names(p)]
  elig <- p$eligibility$items %||% list()
  t <- st$result$trials
  t <- t[order(-t$weight), ]
  g <- outcome_group_of(t)
  prec <- data.frame(
    NCT = sprintf('<a href="https://clinicaltrials.gov/study/%s">%s</a>', t$nct, t$nct),
    Title = paste0(.rp_esc(substr(t$title, 1, 90)), ifelse(t$included, "", '<span class="excl-tag">excluded by user</span>')),
    Weight = weight_bar(t$weight), Outcome = outcome_cell(t, g),
    Tumour = level_boxes(t, "ind"), Line = level_boxes(t, "line"), Biomarker = level_boxes(t, "bio"),
    Purpose = purpose_label(t$purpose %||% rep(NA_character_, nrow(t))),
    Eligibility = .elig_words(t),
    Start = .na_word(t$start), Sponsor = .na_word(SPONSOR_TYPE_LABELS[t$sponsor_type]),
    Sites = .na_word(t$sites), Enrolled = .na_word(t$enrolled),
    check.names = FALSE, stringsAsFactors = FALSE)
  b <- ev$breakdown
  asof_note <- if (!is.null(m$look_back_from)) sprintf(" Look-back: only trials whose four-year window had closed by %s, the start of %s, were used.",
                                                        m$look_back_from, m$look_back_nct %||% "the trial") else ""
  # The head is written as text: htmltools drops a tags$head when it renders a page to a string.
  body <- H$body(
      H$h1("Precedent dossier"),
      H$p(class = "muted", sprintf("Created %s from registry data of %s.%s %s", m$created, substr(m$registry_timestamp %||% "", 1, 10), asof_note,
                                   if (isTRUE(m$example)) "Example dossier of a fictional plan, built with live model calls." else "")),
      H$p(H$strong(pv("indication"))),
      if (o$tier == "too_few") H$div(class = "warn", sprintf(
        "Too few close precedents to show a failure rate: with %d close precedent%s of known outcome, the %.0f%% interval of their failure share runs from %s to %s, wider than %s points. Read the precedents one by one.",
        ev$n_close, if (ev$n_close == 1) "" else "s", 100 * PRECEDENT$tier_level, fmt_pct(o$lo, 0), fmt_pct(o$hi, 0), 100 * PRECEDENT$tier_widths[["too_few"]])),
      H$div(class = "panel",
        H$div(class = "muted", "Precedents"),
        H$div(class = "funnel", lapply(list(c(st$counts$group, "trials in the condition group"), c(st$counts$at_risk, if (is.null(m$start_years)) "with a closed four-year window and a known status" else
                                              sprintf("started %s, with a closed four-year window and a known status", start_years_label(m$start_years))),
                                            c(ev$n_read, "ranked highest and read by the matcher"), c(ev$n_close, "close precedents: same or adjacent on tumour and line")),
          function(x) H$div(class = "fs", H$div(class = "v", format(as.numeric(x[1]), big.mark = ",")), H$div(class = "muted", x[2])))),
        if (ev$n_no_reason) H$div(class = "muted", sprintf("%d close precedent%s stopped with no usable reason and left out of the tier.", ev$n_no_reason, if (ev$n_no_reason == 1) "" else "s")),
        H$div(class = "tierline", H$span(class = "muted", "Evidence tier "), H$span(class = "v", TIER_WORDS[[o$tier]]),
              H$span(sprintf(" %s, from the %d close precedents with a known outcome, each counted once.", TIER_TEXT[[o$tier]], ev$n_close)))),
      H$h2("How the close precedents ended"),
      outcome_pie(b, setNames(t$title, t$nct)),
      H$p(class = "muted", OUTCOME_NOTE),
      H$h2("The plan as profiled"),
      .rp_table(data.frame(Entry = unname(labels), Value = .rp_esc(vapply(names(labels), function(k)
        pv(k), "")),
        Status = .rp_esc(vapply(names(labels), function(k) .s(p[[k]]$status), "")), stringsAsFactors = FALSE)),
      H$p(H$strong("Eligibility restrictions")),
      .rp_table(if (length(elig)) data.frame(Category = field_words(vapply(elig, function(i) .s(i$category), "")),
                                             Criterion = .rp_esc(vapply(elig, function(i) .s(i$criterion), "")), stringsAsFactors = FALSE)),
      H$h2(sprintf("Precedents, ranked by weight (%d)", nrow(t))),
      .rp_table(prec, ifelse(t$close %in% TRUE, "close", "")),
      H$p(class = "muted", sprintf("Levels from the matcher (%s); ? marks a judgment call; * marks a level the user set. A blue left edge marks a close precedent (same or adjacent on tumour and line), counted in the evidence tier. %s Condition group: %d trials, %d with a closed window and known status.",
                                   m$agents$matcher$model, WEIGHT_NOTE, st$counts$group, st$counts$at_risk)),
      H$h2("Questions answered and overrides"),
      .rp_table(if (!is.null(st$consult_log)) data.frame(Stage = st$consult_log$stage, NCT = st$consult_log$nct, Question = .rp_esc(st$consult_log$question),
                                                         Before = .rp_esc(st$consult_log$before), Answer = .rp_esc(st$consult_log$answer), stringsAsFactors = FALSE)),
      if (!is.null(st$overrides$log)) .rp_table(as.data.frame(lapply(st$overrides$log, .rp_esc), stringsAsFactors = FALSE)),
      H$h2("What-if suggestions"),
      H$p(class = "muted", "The advisor is an LLM with its own skill and a memory of the session. Code calls it only for contrasts between close precedents in which both sides are at least indicative and the precedents that made the change failed to recruit less often; it shows no change the precedents do not favour."),
      if (is.null(adv)) H$p(class = "muted", "The advisor was not run for this dossier.") else
      if (identical(adv$status, "not_called")) H$p("No contrast was at least indicative and in favour of a change, so the advisor was not called.") else htmltools::tagList(
        H$p(.rp_esc(advisor_words(.s(adv$out$summary)))),
        {
          tb <- adv$table
          if (!is.null(tb) && !is.null(tb$signal)) tb <- tb[tb$signal %in% "better", , drop = FALSE]
          if (is.null(tb) || !nrow(tb)) H$p("The advisor proposed no change.") else
          .rp_table(data.frame(Field = field_words(tb$field), Change = .rp_esc(tb$change), Support = .rp_esc(tb$support %||% ""),
                               `Precedents (code)` = if (is.null(tb$signal)) .rp_esc(tb$precedent_evidence) else
                                 paste0(vapply(seq_len(nrow(tb)), function(i) as.character(diff_pill(tb$diff_obs[i], tb$signal[i])), ""),
                                        "<br>", .rp_esc(tb$precedent_evidence)),
                               Guidance = .rp_esc(tb$guidance),
                               Rationale = .rp_esc(tb$rationale), `Cost to weigh` = .rp_esc(tb$cost),
                               `Code checks` = ifelse(tb$checks == "passed", '<span class="pass">passed</span>', paste0('<span class="fail">', .rp_esc(tb$checks), "</span>")),
                               check.names = FALSE, stringsAsFactors = FALSE))
        },
        if (length(adv$out$context_notes)) htmltools::tagList(H$p(H$strong("Context (fixed parts of the plan)")),
          H$ul(lapply(adv$out$context_notes, function(z) H$li(H$strong(paste0(field_words(.s(z$field)), ": ")), advisor_words(.s(z$note)))))),
        if (length(adv$out$questions_for_team)) htmltools::tagList(H$p(H$strong("Questions for the team")),
          H$ul(lapply(adv$out$questions_for_team, function(z) H$li(advisor_words(.s(z))))))),
      if (!is.null(st$advisor_log) && nrow(st$advisor_log)) htmltools::tagList(H$p(H$strong("Advisor runs in this session")),
        .rp_table(data.frame(Time = st$advisor_log$time, Trigger = .rp_esc(st$advisor_log$trigger),
                             Run = .rp_esc(ifelse(st$advisor_log$status == "called", sprintf("called, about $%.3f", st$advisor_log$cost),
                                                  ADVISOR_STATUS_WORDS[st$advisor_log$status])),
                             `Contrasts read` = .rp_esc(field_words(gsub("\\bC_", "", st$advisor_log$contrasts, perl = TRUE))), check.names = FALSE, stringsAsFactors = FALSE))),
      H$h2("Pooled forecast (background)"),
      H$p(sprintf("Probability of recruitment failure for the plan: %s (%.0f%% interval %s to %s). All phase II cancer trials %s (n = %s); condition group %s (n = %s); prior strength m = %.0f; share of the forecast from the precedents %s.",
                  fmt_pct(f$p), 100 * PRECEDENT$interval, fmt_pct(f$lo), fmt_pct(f$hi), fmt_pct(bs$p3), format(bs$n3, big.mark = ","),
                  fmt_pct(bs$p0), format(bs$n1, big.mark = ","), bs$m, fmt_pct(f$lambda))),
      H$p(class = "muted", "The forecast weights every precedent read and shrinks them toward the condition group's rate, so its interval stays narrow when precedents are few; the evidence tier counts the close precedents alone."),
      H$h2("How the dossier was made"),
      H$p(class = "muted", sprintf("Agents: %s. Instructions: %s. Ranking: %s; %d candidates read, %d read%s each. Language models read and explain; code computes every number and checks every quote.",
        paste(vapply(names(m$agents), function(k) sprintf("%s %s (%s)", k, m$agents[[k]]$model, m$agents[[k]]$effort), ""), collapse = "; "),
        paste(names(m$prompts), m$prompts, collapse = ", "), gsub("_", " ", m$ranking), m$n_candidates, m$n_reads, if (m$n_reads == 1) "" else "s")),
      if (!is.null(m$search)) { s <- m$search; out <- s$found - s$in_scope
        H$p(class = "muted", sprintf("Search: ClinicalTrials.gov on %s, condition group %s%s: %s trials%s. Condition words: %s. Filter: %s.",
          substr(s$searched_at, 1, 10), .s(s$term, s$group), if (isTRUE(s$term_itself_only)) " (the term itself, without narrower terms)" else "",
          format(s$in_scope, big.mark = ","), if (out) sprintf(", after %d without a cancer were dropped", out) else "", s$condition, s$filter)) },
      H$p(class = "muted", "Precedents describe what happened to trials like the plan. Differences between precedents are associations in the registry, not effects of a design choice. Registry fields come from the records as they stand today, not as they stood when each trial started."))
  paste0("<!DOCTYPE html>\n<html lang=\"en\">\n<head>\n<meta charset=\"utf-8\">\n<title>Precedent dossier</title>\n<style>",
         DISPLAY_CSS, REPORT_CSS, "</style>\n</head>\n", as.character(body), "\n</html>\n")
}
