# Builds the example dossier that the app opens and the README shows, by using the app as a person
# would: the example plan is read, the three profile sections are confirmed as read, the condition
# group and the era stay as proposed, the matcher reads 20 trials once, and the advisor is asked
# when a contrast is green. Nothing is typed in or overridden, and the questions stay open. The trials
# come from ClinicalTrials.gov as it stands on the day, so a later run can read other trials.
# Live calls on the default models (R/config.R), about $1.30.
# Writes examples/example_dossier.rds and examples/example_dossier_report.html. Run
# scripts/export_skills.R afterwards: the sample requests in skills/ are built from the example.
# Usage (from the project folder): Rscript scripts/build_example.R
library(shiny)
source("scripts/load.R")
if (PRECEDENT$llm_mode != "live" || identical(Sys.getenv("PRECEDENT_CHEAP"), "1")) stop("the example is built with live calls on the default models")
plan_file <- file.path("examples", "example_synopsis_onc.txt")
plan <- paste(readLines(plan_file, warn = FALSE, encoding = "UTF-8"), collapse = " ")
u0 <- if (file.exists("cache/usage_log.csv")) nrow(read.csv("cache/usage_log.csv")) else 0
example <- NULL
testServer(shinyAppDir("."), {
  sections <- get("PROFILE_SECTIONS", envir = session$env); section_of <- get("question_section", envir = session$env)   # defined in app.R
  session$setInputs(tabs = "plan", synopsis = plan, read = 1)
  if (is.null(rv$pr) || !isTRUE(rv$pr$verifier_ok)) stop("the plan was not read and checked")
  q <- rv$pr$questions
  cat(sprintf("profile: %d restrictions; confirmed as read: %s\n", length(rv$pr$profile$eligibility$items), if (nrow(q)) paste(q$field, collapse = ", ") else "nothing to confirm"))
  # the untouched form: every restriction ticked, and each entry to confirm ticked in its section
  session$setInputs(pf_elig = as.character(seq_along(rv$pr$profile$eligibility$items)))
  tick <- function(s) setNames(list(q$id[section_of(q$field) == s]), paste0("pq_", s))
  for (s in sections) do.call(session$setInputs, c(tick(s), setNames(list(1), paste0("pf_ok_", s))))
  if (rv$pstep != "done") stop("the profile was not confirmed")
  if (!NROW(rv$groups)) stop(rv$groups_error %||% "no condition group was found for the plan")
  do.call(session$setInputs, c(list(mesh = rv$groups$mesh_id[1], era = c(PRECEDENT$start_year_from, NA), n_cand = 20, n_reads = 1), tick("match")))
  session$setInputs(run = 1)
  if (is.null(rv$state) || (rv$state$failed_calls %||% 0) > 0) stop("the dossier was not built, or a matcher call failed: run again, the finished readings are kept")
  if (NROW(advisable_contrasts(dossier_contrasts(rv$state)))) session$setInputs(adv_run = 1)
  example <<- list(state = rv$state, adv = rv$adv)
})
st <- example$state
st$meta$example <- TRUE
st$meta$example_note <- sprintf("Built %s by scripts/build_example.R. Models: %s. The profile was confirmed as read; nothing was typed in or overridden.",
                                format(Sys.Date()), agents_label(st$meta$agents))
example$state <- st
saveRDS(example, file.path("examples", "example_dossier.rds"))
writeLines(enc2utf8(strsplit(dossier_report_html(st, example$adv), "\n", fixed = TRUE)[[1]]), file.path("examples", "example_dossier_report.html"), useBytes = TRUE)
u <- read.csv("cache/usage_log.csv"); u <- u[seq_len(nrow(u)) > u0, ]
cat(sprintf("%d trials read, %d close, tier %s; %d question(s) open; advisor: %s\n", nrow(st$cand), st$evidence$n_close, st$evidence$overall$tier,
            NROW(st$questions), if (is.null(example$adv)) "no green contrast" else sprintf("%d suggestion(s)", NROW(example$adv$table))))
cat(sprintf("%d API calls, $%.2f\n", nrow(u), sum(u$cost_usd)))
if (nrow(u)) print(aggregate(cbind(calls, cost_usd) ~ agent + model, transform(u, calls = 1), sum))
