# Clicks through the dossier app's server logic in mock mode (no calls of a model, no cost):
# plan -> profile questions -> condition group -> dossier -> questions for the user -> override -> advisor.
# The trials are searched on ClinicalTrials.gov, as in the app. For repeated runs set PRECEDENT_SEARCH_CACHE to a
# folder: the registry's answers are kept there and used again.
# Usage (from the project folder): Rscript scripts/app_test.R
#   --live: live API calls with the default models (Claude Opus 5.5 for every step), 20 candidates, 1 read
#           (about $1.30); scripted answers go to the test consult log; the state is saved to cache/.
#   --cheap: live API calls with every agent on Claude Haiku 5.5 (about $0.02), 6 candidates, 1 read;
#            checks the wiring against real answers, says nothing about quality.
cheap <- "--cheap" %in% commandArgs(TRUE); live <- "--live" %in% commandArgs(TRUE) && !cheap; verbose <- cheap || live
if (cheap) Sys.setenv(PRECEDENT_LLM = "live", PRECEDENT_CHEAP = "1") else if (live) Sys.setenv(PRECEDENT_LLM = "live", PRECEDENT_TEST = "1") else Sys.setenv(PRECEDENT_LLM = "mock")
library(shiny)
source("scripts/load.R")
example_synopsis <- paste(readLines("examples/example_synopsis_onc.txt", warn = FALSE), collapse = " ")
u0 <- if (file.exists("cache/usage_log.csv")) nrow(read.csv("cache/usage_log.csv")) else 0
edited_entries <- function(p) names(p)[vapply(p, function(e) is.list(e) && identical(e$status, "user"), TRUE)]
app <- shinyAppDir(".")
testServer(app, {
  went <- NULL; session$sendInputMessage <- function(inputId, message) if (inputId == "tabs") went <<- message$value   # the page the app opens
  back <- function(s, n = 1) { went <<- NULL; do.call(session$setInputs, setNames(list(n), paste0("back_", s))); went }
  page <- function(o) paste(unlist(o$html), collapse = ""); says <- function(o, ...) all(vapply(c(...), grepl, NA, page(o), fixed = TRUE))   # what a screen shows
  # landing page and start menu: Start opens the plan page; an uploaded text file fills the plan box
  session$setInputs(tabs = "home", start = 1)
  session$setInputs(opt_type = 1)
  stopifnot(rv$plan_src$type == "typed")
  up <- tempfile(fileext = ".txt"); writeLines(c("Synopsis", "", example_synopsis), up)
  session$setInputs(plan_file = data.frame(name = "plan.txt", size = file.size(up), type = "text/plain", datapath = up))
  stopifnot(rv$plan_src$type == "txt", rv$plan_src$words > 100)
  invisible(output$plan_source); invisible(output$plan_words)
  bad <- tempfile(fileext = ".doc"); writeLines("x", bad)
  session$setInputs(plan_file = data.frame(name = "plan.doc", size = 2, type = "application/msword", datapath = bad))
  stopifnot(rv$plan_src$type == "txt")   # a refused file leaves the plan as it was
  cat("landing, start menu and upload: ok\n")
  # the Models window (its buttons fill the lists in the browser, so the lists are set here): the plan is
  # read on Opus 5.6; a live or cheap run stays on its own models
  pick <- function(step, model, n) do.call(session$setInputs, c(setNames(as.list(rep_len(model, length(step))), paste0("md_", step)), list(md_save = n)))
  if (!verbose) {   # the session starts on Opus 5.5; then Opus 5.6 on every step
    stopifnot(identical(rv$agents, PRECEDENT$agents), agents_label(rv$agents) == "Claude Opus 5.5 for every step")
    session$setInputs(synopsis = example_synopsis, models_plan = 1); pick(names(MODEL_STEPS), "claude-opus-5-6", 1)
    stopifnot(agents_label(rv$agents) == "Claude Opus 5.6 for every step", grepl("costs about \\$1\\.[23].*about \\$1\\.0. on the tested models", output$models_cost),
              grepl("Claude Opus 5.6 for every step", paste(unlist(output$models_plan_ui$html), collapse = "")))
  }
  session$setInputs(synopsis = example_synopsis, read = 1)
  stopifnot(!is.null(rv$pr), identical(rv$pr$agents, rv$agents[c("profiler", "verifier")]))
  q <- rv$pr$questions
  cat(sprintf("profile: %d eligibility items after the checker; %d items to confirm: %s\n",
              length(rv$pr$profile$eligibility$items), nrow(q), paste(q$field, collapse = ", ")))
  if (!verbose) stopifnot("infection" %in% profile_elig_categories(rv$pr$profile))   # omission added by the mock checker
  if (verbose) { p <- rv$pr$profile; for (f in c("indication", "line_of_therapy", "biomarker", "statistical_assumptions"))
    cat(sprintf("  %s [%s]: %s\n", f, .s(p[[f]]$status), .s(p[[f]]$value)))
    cat("  eligibility:", paste(profile_elig_categories(p), collapse = ", "), "\n"); if (nrow(q)) cat(paste0("  ask: ", q$question, "\n"), sep = "") }
  invisible(output$profile_ui)
  for (nm in c("PROFILE_SECTIONS", "question_section", "POOL_FIELDS", "DESIGN_FIELDS", "stated")) assign(nm, get(nm, envir = session$env))   # defined in app.R
  # the form as the browser first shows it edits nothing: an unstated entry is an empty box or "Not stated"
  p0 <- rv$pr$profile; ff <- setdiff(c(POOL_FIELDS, DESIGN_FIELDS), "countries")
  shown <- setNames(lapply(ff, function(f) if (f %in% names(VALUE_LABELS)) p0[[f]]$value else c(stated(p0[[f]]$value), "")[1]), paste0("pf_", ff))
  do.call(session$setInputs, c(shown, list(pf_countries = paste(stated(p0$countries$values), collapse = "; "))))
  stopifnot(!length(edited_entries(confirmed_profile())), identical(confirmed_profile()$countries, p0$countries))
  session$setInputs(pf_enrollment = ""); stopifnot(identical(edited_entries(confirmed_profile()), "enrollment"), confirmed_profile()$enrollment$value == "NOT_STATED")
  session$setInputs(pf_enrollment = shown$pf_enrollment, pf_sponsor_name = "SWOG")   # a cooperative group typed as the sponsor is compared as one
  stopifnot(confirmed_profile()$sponsor_class$value == "NIH_NETWORK"); session$setInputs(pf_sponsor_name = shown$pf_sponsor_name)
  stopifnot(!length(edited_entries(confirmed_profile())))
  cat("the untouched form edits nothing; a cleared box is not stated: ok\n")
  if (!verbose) {   # the same plan read again: the reading comes from the cache and the form starts afresh
    pr1 <- rv$pr; session$setInputs(read = 2)
    stopifnot(!identical(rv$pr, pr1), identical(rv$pr$profile, pr1$profile), rv$pstep == "pool", !length(rv$pdone))
  }
  # the condition groups to choose from were looked up when the plan was read, the profiler's term first
  stopifnot(is.null(rv$groups_error), NROW(rv$groups) >= 1, tolower(rv$groups$term[1]) == tolower(.s(rv$pr$profile$mesh_term)))
  n_items <- length(rv$pr$profile$eligibility$items)
  era0 <- c(if (live) PRECEDENT$start_year_from else 2010, 2022)   # a live dossier is kept, so it has the default era
  session$setInputs(mesh = rv$groups$mesh_id[1], n_cand = if (cheap) 6 else if (live) 20 else 12, n_reads = if (verbose) 1 else 2, pf_sites = "8",
                    pf_elig = as.character(seq_len(n_items)), era = era0)
  # the profile is confirmed section by section; no ranking and no run before the last one
  ticks <- function(k) setNames(list(q$id[question_section(q$field) == k]), paste0("pq_", k))
  ranked <- function() !is.null(tryCatch(era_preview(), error = function(e) NULL))
  session$setInputs(run = 1)
  stopifnot(is.null(rv$state), rv$pstep == "pool", !ranked())
  for (k in PROFILE_SECTIONS) {
    ok <- function(n) do.call(session$setInputs, setNames(list(n), paste0("pf_ok_", k)))
    if (length(ticks(k)[[1]])) { ok(1); stopifnot(rv$pstep == k, !k %in% rv$pdone) }   # blocked until its items are ticked
    do.call(session$setInputs, ticks(k)); ok(2)
    stopifnot(k %in% rv$pdone, ranked() == (k == "elig")); invisible(output$pf_side); invisible(output$pf_steps); invisible(output$match_ui)
  }
  stopifnot(rv$pstep == "done", rv$psnap$sites$value == "8")
  side <- paste(unlist(output$pf_side$html), collapse = "")   # the confirmed sections show words, not codes
  stopifnot(grepl("None (open label)", side, fixed = TRUE), grepl("Phase II", side, fixed = TRUE), grepl("Academic or non-profit", side, fixed = TRUE),
            !grepl("NOT_STATED|PHASE2|>NONE<|>OTHER<|no_intervention", side))
  p1 <- rv$psnap; p1$countries <- list(value = "NOT_STATED", values = list("NOT_STATED"), status = "not_stated")   # no country stated: no region
  stopifnot(!length(plan_from_profile(p1, group_reg(), input$mesh)$regions))
  # Edit, here from the match page, reopens one section and closes the match page; the others stay confirmed
  invisible(output$match_side); session$setInputs(mt_edit_elig = 1)
  stopifnot(rv$pstep == "elig", setequal(rv$pdone, c("pool", "design")), !ranked())
  session$setInputs(run = 2); stopifnot(is.null(rv$state))
  # Back, inside the profile, reopens the section before; from the first section it opens the plan
  stopifnot(back("profile", 1) == "profile", rv$pstep == "design", identical(rv$pdone, "pool"))
  stopifnot(back("profile", 2) == "profile", rv$pstep == "pool", !length(rv$pdone))
  stopifnot(back("profile", 3) == "plan", rv$pstep == "pool", !is.null(rv$pr))
  session$setInputs(pf_ok_pool = 4); session$setInputs(pf_ok_design = 4); stopifnot(rv$pstep == "elig", rv$psnap$sites$value == "8")
  session$setInputs(el_cat = "washout", el_text = "No radiotherapy within 2 weeks", el_add = 1)
  session$setInputs(pf_elig = as.character(seq_len(n_items + 1)))
  session$setInputs(pf_ok_elig = 3); do.call(session$setInputs, ticks("match"))
  stopifnot(rv$pstep == "done", length(rv$psnap$eligibility$items) == n_items + 1)
  cat("profile confirmed section by section; trials ranked only afterwards: ok\n")
  stopifnot(confirmed_profile()$sites$value == "8", confirmed_profile()$sites$status == "user",
            length(confirmed_profile()$eligibility$items) == n_items + 1)
  # A live dossier is kept and can become the example, so the edits typed above are taken back before
  # the run: every entry of a kept dossier comes from the plan. The example dossier once showed 8
  # sites and a radiotherapy restriction that its plan does not have.
  if (live) {
    session$setInputs(pf_sites = .s(rv$pr$profile$sites$value), pf_elig = as.character(seq_len(n_items)))
    session$setInputs(pf_edit_design = 1); session$setInputs(pf_ok_design = 3)
    session$setInputs(pf_edit_elig = 2); session$setInputs(pf_ok_elig = 4)
    stopifnot(rv$pstep == "done", !length(edited_entries(rv$psnap)), length(rv$psnap$eligibility$items) == n_items)
  }
  # the era preview: code ranks the group and the slider only filters
  ep <- tryCatch(era_preview(), error = function(e) { cat("era preview:", class(e), conditionMessage(e), "\n"); stop(e) })
  invisible(output$era_ui)
  html <- function(x) paste(unlist(x$html), collapse = "")
  fun <- html(output$match_funnel)   # group, closed window, era, trials to read
  stopifnot(all(vapply(format(c(nrow(ep$tr), sum(ep$cnt$scorable), nrow(ep$rc$cand)), big.mark = ",", trim = TRUE), function(v) grepl(paste0(">", v, "<"), fun, fixed = TRUE), TRUE)),
            !nzchar(html(output$match_note)))
  stopifnot(nrow(ep$rc$cand) == 12 || cheap || live, all(in_start_years(ep$rc$cand$start_date, ep$sy)), ep$sy[["from"]] == era0[1])
  src0 <- rv$plan_src; own <- ep$tr$nct[1]; rv$plan_src <- list(type = "registered trial", nct = own, start = as.Date(NA)); session$flushReact()   # a plan taken from a trial of the group
  stopifnot(!grepl("own record left out", fun), grepl("own record left out", html(output$match_funnel)), nrow(era_preview()$tr) == nrow(ep$tr) - 1, !own %in% era_preview()$tr$nct)
  rv$plan_src <- src0; session$flushReact(); stopifnot(identical(html(output$match_funnel), fun))
  # the condition group: a note gives the search behind it, and another condition can be searched
  s0 <- group_reg()$search; g0 <- rv$groups; note <- html(output$group_note)
  stopifnot(grepl(paste("Searched on", format(Sys.Date(), "%d %B %Y")), note, fixed = TRUE), grepl(format(s0$in_scope, big.mark = ","), note, fixed = TRUE), s0$in_scope == nrow(ep$tr))
  if (!verbose) {
    find <- function(words, n) session$setInputs(mesh_new = words, mesh_find = n)
    find("", 1); find("qxzzv", 2); stopifnot(identical(rv$groups, g0))   # nothing typed, nothing found: the list stays as it was
    find("osteosarcoma", 3); stopifnot(rv$groups$term[1] == "Osteosarcoma", all(g0$mesh_id %in% rv$groups$mesh_id))
    session$setInputs(mesh = rv$groups$mesh_id[1]); stopifnot(group_reg()$search$term == "Osteosarcoma", !identical(html(output$match_funnel), fun))
    # no connection: the page says so and offers to search again, a run is refused, and the search works once the registry answers
    code <- environment(get("search_group", envir = session$env)); base0 <- code$CTGOV_BASE; code$CTGOV_BASE <- "http://127.0.0.1:9/api/v2"
    session$setInputs(mesh = "D006106"); lost <- html(output$match_funnel); session$setInputs(run = 20); find("glioblastoma", 4)
    stopifnot(is.character(group_reg()), grepl("could not be reached", lost), grepl("Search again", lost), is.null(rv$state), rv$groups$term[1] == "Osteosarcoma")
    code$CTGOV_BASE <- base0; session$setInputs(search_again = 1); stopifnot(is.list(group_reg()), !grepl("could not be reached", html(output$match_funnel)))
    rv$groups <- g0; session$setInputs(mesh = g0$mesh_id[1]); stopifnot(identical(html(output$match_funnel), fun))
    cat(sprintf("condition group %s: %d trials found online, %d of cancer; another condition searched; a lost connection reported and recovered: ok\n", s0$term, s0$found, s0$in_scope))
  }
  if (!verbose) pick(c("profiler", "verifier", "matcher"), c("claude-haiku-5-5", "claude-sonnet-5-5", "claude-opus-5-5"), 2)   # chosen after the plan was read
  session$setInputs(run = 3)
  st <- rv$state; stopifnot(!is.null(st))
  if (!verbose) { m <- vapply(st$meta$agents, function(a) a$model, "")   # the dossier names the model that did each step
    stopifnot(m[["matcher"]] == "claude-opus-5-5", all(m[names(m) != "matcher"] == "claude-opus-5-6")); cat("models: each step runs on the chosen model, and the dossier records it: ok\n") }
  stopifnot(identical(unname(st$meta$start_years), as.integer(era0)), all(in_start_years(st$cand$start_date, st$meta$start_years)),
            st$counts$at_risk + st$counts$outside_era == sum(ep$cnt$scorable))
  cat(sprintf("era %d to %d: %d scorable trials in the era, %d outside; preview and run read %d of the same %d trials\n", era0[1], era0[2],
              st$counts$at_risk, st$counts$outside_era, length(intersect(ep$rc$cand$nct, st$cand$nct)), nrow(st$cand)))
  # the match page says when its controls no longer show the trials the open dossier was built from
  n0 <- html(output$match_note); session$setInputs(era = c(2015, 2022)); n1 <- html(output$match_note); session$setInputs(era = era0)
  stopifnot(!nzchar(n0), grepl("built from another selection", n1), !nzchar(html(output$match_note)))
  cat("match page: counts, and a note when the open dossier used another selection: ok\n")
  o <- st$evidence$overall
  cat(sprintf("dossier: %d read, %d close (group %d, at risk %d); tier %s, failure share %s [%s, %s]; ranking %s\n",
              st$evidence$n_read, st$evidence$n_close, st$counts$group, st$counts$at_risk, o$tier, fmt_pct(o$rate), fmt_pct(o$lo), fmt_pct(o$hi), st$meta$ranking))
  cat(sprintf("background forecast %s; labels by workflow: %d\n", fmt_pct(st$result$forecast$p), nrow(st$labels %||% data.frame())))
  if (live) { stopifnot(!length(edited_entries(st$profile))); saveRDS(st, "cache/live_dossier_example.rds") }
  if (verbose) { t <- st$result$trials; print(t[, c("nct", "close", "d_ind", "d_line", "d_bio", "d_elig", "elig_cats", "outcome")], row.names = FALSE)
    r <- st$readings[st$readings$attr != "elig", ]; cat(sprintf("  matcher: %d rows, quotes found %d of %d, judgment calls %d, errors %d\n", nrow(r),
      sum(r$quote_ok %in% TRUE), sum(!is.na(r$quote_ok)), sum(r$settled %in% "judgment_call"), sum(!is.na(r$error))))
    if (!is.null(st$labels)) print(st$labels[, c("nct", "category", "subreason", "source", "rule_flags")], row.names = FALSE) }
  invisible(output$dossier_ui); invisible(output$trials_tbl); invisible(output$status_pill)
  b <- st$evidence$breakdown
  stopifnot(sum(b$trials) == st$evidence$n_close, all(!is.na(b$outcome)), !any(grepl("_", b$outcome)))
  session$setInputs(trial_click = rv$state$result$trials$nct[1])   # a click on a row sends its NCT number and opens the pop-up
  stopifnot(identical(rv$detail_nct, rv$state$result$trials$nct[1]))
  stopifnot(rv$detail_nct == rv$state$result$trials$nct[1]); invisible(output$detail_body)
  session$setInputs(ov_attr = "line", ov_level = "different", ov_reason = "test override", ov_apply = 1)
  stopifnot(nrow(rv$state$overrides$log) == 1)
  # questions for the user
  qs <- rv$state$questions
  cat(sprintf("questions for the user: %d (%s)\n", nrow(qs %||% data.frame()), paste(table(qs$stage), names(table(qs$stage)), collapse = ", ")))
  if (verbose && !is.null(qs)) cat(paste0("  [", qs$stage, "] ", qs$nct, " ", qs$attr, ": ", qs$question, "\n"), sep = "")
  invisible(output$questions_ui); invisible(output$q_tab)
  if (!is.null(qs)) {
    ans <- list()
    for (i in seq_len(nrow(qs))) ans[[paste0("qa_", qs$id[i])]] <- if (qs$stage[i] == "match") "adjacent" else "recruitment|eligible_pool"
    do.call(session$setInputs, c(ans[1], list(qa_save = 1)))   # saving opens What-if; what was not answered stays open
    stopifnot(went == "whatif", nrow(rv$state$consult_log) == 1, nrow(qs) == 1 || NROW(rv$state$questions) > 0)
    if (nrow(qs) > 1) { went <- NULL; do.call(session$setInputs, c(ans, list(qa_save = 2))); stopifnot(went == "whatif") }
    stopifnot(nrow(rv$state$consult_log) == nrow(qs), is.null(rv$state$questions) || !any(rv$state$questions$id %in% qs$id))
    invisible(output$consult_tbl)
    cat(sprintf("answers logged: %d; open questions now: %d\n", nrow(rv$state$consult_log), nrow(rv$state$questions %||% data.frame())))
  }
  # every stage goes back to the one before it, and the dossier stays as it was
  st0 <- rv$state; to <- vapply(c("plan", "profile", "match", "dossier", "questions", "whatif"), back, "", n = 9)
  stopifnot(identical(unname(to), c("home", "plan", "profile", "match", "dossier", "questions")), identical(rv$state, st0), rv$pstep == "done")
  went <- NULL; session$setInputs(to_whatif = 1); stopifnot(went == "whatif")
  cat("saved answers open What-if; every stage goes back to the one before it: ok\n")
  # a label question: the mock labeller never disagrees, so force the case the consult rule
  # names (rule check flagged, adjudicator overruled the labeller) on a shown stopped precedent
  st <- rv$state; t <- st$result$trials
  sn <- intersect(t$nct[t$included & !is.na(t$category)], st$labels$nct)
  if (length(sn)) {
    k <- match(sn[1], st$labels$nct)
    st$labels$rule_flags[k] <- "3"; st$labels$lab_category[k] <- "business_strategic"; st$labels$adj_category[k] <- "recruitment"
    st$answered <- character(0); st <- refresh_dossier(st)
    lq <- st$questions[st$questions$stage == "label", ]
    stopifnot(nrow(lq) == 1)
    y0 <- st$cand$y[st$cand$nct == sn[1]]
    st <- answer_question(st, lq, "recruitment|competition", "test")
    y1 <- st$cand$y[st$cand$nct == sn[1]]
    stopifnot(y1 == 1, st$result$trials$subreason[st$result$trials$nct == sn[1]] == "competition")
    cat(sprintf("label question answered: %s y %s -> %.0f; label source now %s\n", sn[1], format(y0), y1, st$cand$label_source[st$cand$nct == sn[1]]))
    rv$state <- st
  } else cat("no stopped precedent among the shown ones; label path not exercised\n")
  w <- rv$state$result$trials$weight
  cat(sprintf("weights: W %.2f over %d precedents (max %.3f, median %.3f)\n", sum(w), length(w), max(w), median(w)))
  # what-if and advisor
  invisible(output$whatif_ui)
  n_usage <- function() if (file.exists("cache/usage_log.csv")) nrow(read.csv("cache/usage_log.csv")) else 0
  session$setInputs(adv_run = 1)
  stopifnot(!is.null(rv$adv), rv$adv$status %in% c("called", "not_called"), NROW(rv$state$advisor_log) == 1,
            identical(rv$adv$status == "called", !is.null(rv$adv$advisable)),
            all(rv$adv$check$suggestions$contrast_id %in% rv$adv$advisable$id))   # every suggestion cites a green contrast
  # the page says what went into every contrast it shows, and what each suggestion rests on
  stopifnot("elig_quotes" %in% names(rv$state$readings), !NROW(shown_contrasts(dossier_contrasts(rv$state))) || says(output$whatif_ui, "What went in: the trials on each side", "Your plan: "),
            !NROW(rv$adv$table) || says(output$adv_out, "What to do", "What it rests on (numbers from code)", "Not adjusted for"))
  cat(sprintf("advisor: %s; %d green contrast(s) of %d; %d suggestion(s)\n", gsub("_", " ", rv$adv$status), NROW(rv$adv$advisable),
              NROW(rv$adv$contrasts), length(rv$adv$out$suggestions)))
  if (verbose) { cat("  advisor summary:", .s(rv$adv$out$summary), "\n"); s <- rv$adv$check$suggestions
    if (!is.null(s)) print(s[, c("field", "strength", "ok", "flags")], row.names = FALSE) }
  # an override after the advisor has run reruns the advisor on the updated dossier
  ctr0 <- rv$adv$contrasts
  session$setInputs(ov_attr = "ind", ov_level = "different", ov_reason = "test advisor rerun", ov_apply = 2)
  stopifnot(!is.null(rv$adv), identical(rv$adv$contrasts, dossier_contrasts(rv$state)), NROW(rv$state$advisor_log) == 2)
  cat(sprintf("override after the advisor: contrasts %s; advisor %s\n", if (identical(ctr0, rv$adv$contrasts)) "unchanged" else "changed",
              gsub("_", " ", rv$adv$status)))
  # excluding a precedent that is not close leaves the contrasts as they were: the advisor's
  # earlier advice stands, or it stays uncalled, and no request is sent
  far <- rv$state$result$trials$nct[rv$state$result$trials$included & !(rv$state$result$trials$close %in% TRUE)]
  if (length(far)) {
    s0 <- rv$adv$status; u0_ <- n_usage()
    session$setInputs(trial_click = far[1]); session$setInputs(ov_reason = "test gate", ov_exclude = 1)
    stopifnot(rv$adv$status == if (s0 == "not_called") "not_called" else "kept", n_usage() == u0_, NROW(rv$state$advisor_log) == 3)
    invisible(output$adv_out)
    cat(sprintf("exclusion of a precedent that is not close: advisor %s, no request\n", gsub("_", " ", rv$adv$status)))
  }
  js <- export_dossier(rv$state); stopifnot(nchar(js) > 1000)
  html <- dossier_report_html(rv$state, rv$adv); stopifnot(grepl("Evidence tier", html), grepl("What-if suggestions", html))
  cat(sprintf("report: %d characters of HTML\n", nchar(html)))
  if (!verbose) {
    # the example dossier opens with no model calls, and its report renders
    u1 <- n_usage()
    session$setInputs(load_example = 1)
    stopifnot(isTRUE(rv$state$meta$example), !is.null(rv$adv), n_usage() == u1, rv$groups$mesh_id == rv$state$plan$group_id)
    # two close trials stopped for slow or poor accrual inside the window; one was still open at its end and is counted apart
    eb <- rv$state$evidence$breakdown
    stopifnot(eb$trials[eb$outcome == "Failed to recruit: no detail given"] == 2, !any(eb$family == "late"),
              eb$trials[eb$outcome == "Still open after the window"] == 1,
              "purpose" %in% names(rv$state$result$trials))
    invisible(output$dossier_ui); invisible(output$trials_tbl); invisible(output$profile_ui)
    stopifnot(says(output$whatif_ui, "More sites (10 or more)", "Your plan: 6 sites", "trials with 2 to 9 sites", "10 to 179 sites, median 50"),
              says(output$adv_out, "Plan for 10 or more sites instead of 6.", "What to do", "Industry sponsor in 1 of 8 as planned, in 9 of 11 with the change."))
    session$setInputs(trial_click = "NCT05477615"); stopifnot(identical(rv$detail_nct, "NCT05477615")); invisible(output$detail_body)
    ex_html <- dossier_report_html(rv$state, rv$adv); stopifnot(grepl("Example dossier", ex_html))
    stopifnot(rv$adv$status == "called", all(rv$adv$table$signal == "better"), grepl("dpill dpill-better", ex_html), !grepl("dpill dpill-worse", ex_html),
              identical(rv$adv$key, contrast_key(advisable_contrasts(dossier_contrasts(rv$state)))))   # the saved advice matches the dossier as opened
    cat(sprintf("example dossier: %d precedents, tier %s, %d green contrast(s), %d suggestion(s); report %d characters; no API calls\n",
                nrow(rv$state$result$trials), rv$state$evidence$overall$tier, nrow(rv$adv$advisable), nrow(rv$adv$table), nchar(ex_html)))
    # the biomarker rating does not decide which trials are close, so changing one leaves the green contrasts as they
    # were and the advice stands without a call; asked afresh (mock answer), the advisor cites only green contrasts
    out0 <- rv$adv$out; n_log <- NROW(rv$state$advisor_log)
    session$setInputs(trial_click = "NCT05477615"); session$setInputs(ov_attr = "bio", ov_level = "adjacent", ov_reason = "test gate", ov_apply = 3)
    stopifnot(rv$adv$status == "kept", identical(rv$adv$out, out0), n_usage() == u1, NROW(rv$state$advisor_log) == n_log + 1)
    invisible(output$adv_out)
    # the example's advice was written on Opus 5.5: on another model the page offers to ask again, and the dossier
    # then names the model that answered
    again <- function(m) grepl(paste("Ask again on", m), paste(unlist(output$whatif_ui$html), collapse = ""), fixed = TRUE)
    session$setInputs(md_advisor = "claude-opus-5-5", md_save = 10)   # whatever was chosen above
    stopifnot(rv$state$meta$agents$advisor$model == "claude-opus-5-5", !again("Claude"))
    session$setInputs(md_advisor = "claude-sonnet-5-5", md_save = 11); stopifnot(again("Claude Sonnet 5.5"))
    rv$adv <- NULL; invisible(output$whatif_ui); session$setInputs(adv_run = 7)
    stopifnot(rv$adv$status == "called", length(rv$adv$out$suggestions) >= 1, all(rv$adv$check$suggestions$contrast_id %in% rv$adv$advisable$id))
    invisible(output$adv_out)
    stopifnot(rv$state$meta$agents$advisor$model == "claude-sonnet-5-5", !again("Claude")); session$setInputs(md_advisor = "claude-opus-5-6", md_save = 12); stopifnot(again("Claude Opus 5.6"))
    session$setInputs(adv_run = 8); stopifnot(rv$adv$status == "called", rv$state$meta$agents$advisor$model == "claude-opus-5-6", !again("Claude"))
    cat(sprintf("example advisor: kept, no request, after a changed biomarker rating; asked again: %s, %d suggestion(s) on green contrasts\n",
                rv$adv$status, length(rv$adv$out$suggestions)))
    session$setInputs(ex_plan_load = 1); stopifnot(rv$plan_src$type == "example plan")   # the button that puts the example plan in the box
    # two more fictional plans, kept as test fixtures
    ex_files <- file.path("tests", "testthat", "fixtures", c("plan_rare_tumour.txt", "plan_supportive_care.txt"))
    stopifnot(all(file.exists(ex_files)))
    run_example <- function(file, group_term, k, extra = list()) {
      session$setInputs(synopsis = paste(readLines(file, warn = FALSE, encoding = "UTF-8"), collapse = " "), read = 10 + k)
      q <- rv$pr$questions; n_items <- length(rv$pr$profile$eligibility$items)
      session$setInputs(mesh_new = group_term, mesh_find = 10 + k)   # the mock profiler gives every plan the example's tumour
      stopifnot(rv$groups$term[1] == group_term)
      do.call(session$setInputs, c(list(mesh = rv$groups$mesh_id[1], n_cand = 12, n_reads = 1, pf_elig = as.character(seq_len(n_items)),
                                        era = c(PRECEDENT$start_year_from, NA)),
                                   setNames(lapply(c(PROFILE_SECTIONS, "match"), function(s) q$id[question_section(q$field) == s]), paste0("pq_", c(PROFILE_SECTIONS, "match"))), extra))
      stopifnot(rv$pstep == "pool", !length(rv$pdone))   # a new plan starts at the first section
      for (s in PROFILE_SECTIONS) do.call(session$setInputs, setNames(list(10 + k), paste0("pf_ok_", s)))
      stopifnot(rv$pstep == "done")
      session$setInputs(run = 10 + k)
      invisible(output$dossier_ui); invisible(output$trials_tbl)
      rv$state
    }
    # a rare tumour: two registered trials with a closed window, so the tier is too_few whatever the matcher says
    st <- run_example(ex_files[1], "Granulosa Cell Tumor", 1)
    stopifnot(st$counts$at_risk <= 3, st$evidence$overall$tier == "too_few")
    cat(sprintf("rare-tumour plan: group %d trials, %d with a closed window, %d close; tier %s
",
                st$counts$group, st$counts$at_risk, st$evidence$n_close, st$evidence$overall$tier))
    # supportive care: the planner sets the purpose (the mock profiler cannot read it), and the
    # ranking then puts trials of another purpose than treatment first
    st <- run_example(ex_files[2], "Peripheral Nervous System Diseases", 2, list(pf_purpose = "supportive_care"))
    stopifnot(st$profile$purpose$value == "supportive_care")
    g_all <- group_reg()$trials; g_all <- g_all[g_all$at_risk, ]
    share_read <- mean(st$cand$purpose != "TREATMENT", na.rm = TRUE); share_group <- mean(g_all$purpose != "TREATMENT", na.rm = TRUE)
    stopifnot(share_read > share_group)
    cat(sprintf("supportive-care plan: purpose %s; non-treatment trials among the %d read %.0f%%, in the group %.0f%%; tier %s
",
                st$profile$purpose$value, nrow(st$cand), 100 * share_read, 100 * share_group, st$evidence$overall$tier))
  }
  cat("all screens rendered without error\n")
})
if (verbose) { u <- read.csv("cache/usage_log.csv"); u <- u[seq_len(nrow(u)) > u0 & !grepl("_q2", u$agent), ]   # _q2: matcher tests running alongside
  cat(sprintf("API calls this run: %d, cost $%.4f\n", nrow(u), sum(u$cost_usd))); print(aggregate(cost_usd ~ agent + model, u, sum)) }
