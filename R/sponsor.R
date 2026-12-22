# Sponsor picker (user decision, 2026-12-19): the sponsor named in a synopsis ("MD Anderson",
# "MSKCC", "Genentech") is matched to the lead-sponsor names of the registry, so the dossier
# can show the sponsor's track record and the weights can use its trial count. The online search
# (search_sponsor_names, R/search.R) finds names that share a word with it; code shortlists those that
# look alike (character trigrams, shared words, initials); the model picks
# the names that denote the same organisation and, separately, related ones (a parent company,
# a subsidiary, a joint centre). Related names are shown, never counted. The user can change
# the pick in the app.

.SP_STOP <- c("the", "of", "and", "for", "in", "de", "la", "du", "des", "der", "inc", "ltd", "llc", "co", "corp",
              "corporation", "company", "gmbh", "sa", "ag", "plc", "bv", "srl", "spa", "kk")
.trigrams <- function(s) { s <- paste0("  ", s, " "); n <- nchar(s); if (n < 3) character(0) else unique(substring(s, 1:(n - 2), 3:n)) }
.sp_words <- function(s) { w <- strsplit(s, " ", fixed = TRUE)[[1]]; w[nzchar(w) & !w %in% .SP_STOP] }
.sp_initials <- function(s) paste(substr(.sp_words(s), 1, 1), collapse = "")

# One row per normalised lead-sponsor name: the commonest spelling, class, type and count.
sponsor_directory <- function(reg) {
  tr <- reg$trials[!is.na(reg$trials$sponsor_norm) & nzchar(reg$trials$sponsor_norm), ]
  if (!nrow(tr)) return(data.frame(sponsor_norm = character(), sponsor = character(), sponsor_class = character(), n_trials = integer(),
                                   sponsor_type = character(), initials = character(), stringsAsFactors = FALSE))
  sp <- split(seq_len(nrow(tr)), tr$sponsor_norm)
  top <- function(v) names(sort(table(v), decreasing = TRUE))[1]
  d <- data.frame(sponsor_norm = names(sp),
                  sponsor = vapply(sp, function(i) top(tr$sponsor[i]), ""),
                  sponsor_class = vapply(sp, function(i) top(ifelse(is.na(tr$sponsor_class[i]), "UNKNOWN", tr$sponsor_class[i])), ""),
                  n_trials = lengths(sp), stringsAsFactors = FALSE, row.names = NULL)
  d$sponsor_type <- sponsor_type(d$sponsor_class, d$sponsor)
  d$initials <- vapply(d$sponsor_norm, .sp_initials, "")
  d
}

# Registry names that look like the stated name, best first.
sponsor_shortlist <- function(name, dir, n = 25) {
  q <- norm_sponsor(name); if (!nzchar(q)) return(dir[0, ])
  tq <- .trigrams(q); wq <- .sp_words(q)
  tri <- vapply(dir$sponsor_norm, function(s) { t <- .trigrams(s); length(intersect(tq, t)) / length(union(tq, t)) }, 0)
  wrd <- vapply(dir$sponsor_norm, function(s) if (!length(wq)) 0 else mean(wq %in% .sp_words(s)), 0)
  acr <- as.numeric(dir$initials %in% gsub(" ", "", c(q, wq)) & nchar(dir$initials) >= 2)
  score <- pmax(tri, 0.9 * wrd, acr) + 1e-4 * log1p(dir$n_trials)
  out <- dir[order(-score), ][seq_len(min(n, nrow(dir))), ]
  out$score <- sort(score, decreasing = TRUE)[seq_len(nrow(out))]
  out
}

SPONSOR_PICKER_SYSTEM <- paste(
  "You match the sponsor named in a clinical trial plan to lead-sponsor names in a trial registry.",
  "You see the name as written in the plan and a numbered list of registry names, each with its registry class and its number of phase II cancer trials.",
  "",
  "1. matches: the numbers of every listed name that denotes the same organisation as the stated name: the same company, institution, cooperative group or agency under another spelling, abbreviation or legal form. \"MD Anderson\" and \"M.D. Anderson Cancer Center\" are the same organisation.",
  "2. related: the numbers of listed names of a different but connected organisation: a parent or subsidiary company, a joint centre, or a foundation of the same group. A related name is not a match.",
  "3. An individual's name matches only when the stated name is that individual. A name that merely shares a word, such as a city or a surname, is neither a match nor related.",
  "4. You may use what you know about organisations' names, abbreviations and ownership. When the stated name is an abbreviation or a short form and no listed name matches, give in expanded_name the full name you would expect in the registry; otherwise leave expanded_name empty.",
  "5. In reason, one sentence on the decisive facts. Return only the JSON object the schema defines.",
  sep = "\n")

sponsor_picker_schema <- function() js_obj(list(
  matches = js_arr(list(type = "integer")), related = js_arr(list(type = "integer")),
  expanded_name = js_str(), reason = js_str()))

sponsor_picker_body <- function(name, sl, model = "claude-haiku-5-5", effort = "low") {
  lst <- if (nrow(sl)) sprintf("%d. %s | %s | %d trials", seq_len(nrow(sl)), sl$sponsor, sl$sponsor_class, sl$n_trials) else "(no registry name shares a word with it)"
  claude_body(SPONSOR_PICKER_SYSTEM,
              list(list(text = paste0("Sponsor as written in the plan: ", name, "\n\nRegistry names:\n", paste(lst, collapse = "\n")))),
              sponsor_picker_schema(), max_tokens = output_limit(600, model), model = model, effort = effort)
}

# Returns the matched and related registry names with the model's reason. One call, or two
# when the model expands an abbreviation that the first shortlist missed. `dir`: a table of names, or a
# function that finds the names near a stated one; by default the online search, or the names of a
# registry held in full.
pick_sponsor <- function(name, reg, model = "claude-haiku-5-5", effort = "low", dir = NULL) {
  empty <- list(name = name, matches = character(0), related = character(0), reason = "", shortlist = NULL)
  if (is.null(name) || is.na(name) || !nzchar(trimws(name))) return(empty)
  dir <- dir %||% if (is.null(reg) || !is.null(reg$sponsors)) search_sponsor_names else sponsor_directory(reg)
  ask <- function(nm) {
    sl <- sponsor_shortlist(nm, if (is.function(dir)) dir(nm) else dir)
    mock <- function() { i <- which(sl$sponsor_norm == norm_sponsor(nm) | sl$score >= 0.8)
      list(matches = as.list(head(i, 1)), related = list(), expanded_name = "", reason = "Mock pick by string similarity.") }
    r <- claude_run("sponsor_picker", list(list(body = sponsor_picker_body(nm, sl, model, effort), read = 1L, mock = mock)))[[1]]
    list(sl = sl, r = r)
  }
  a <- ask(name)
  if (!isTRUE(a$r$ok)) return(modifyList(empty, list(reason = paste("picker failed:", a$r$error %||% ""))))
  p <- a$r$parsed
  full <- p$expanded_name %||% ""
  if (!length(p$matches) && nzchar(full) && norm_sponsor(full) != norm_sponsor(name)) {
    b <- ask(full)
    if (isTRUE(b$r$ok)) { a <- b; p <- b$r$parsed; p$reason <- paste0("Read as \"", full, "\". ", p$reason) }
  }
  idx <- function(v) { v <- as.integer(unlist(v)); v[!is.na(v) & v >= 1 & v <= nrow(a$sl)] }
  list(name = name, matches = a$sl$sponsor[idx(p$matches)], related = setdiff(a$sl$sponsor[idx(p$related)], a$sl$sponsor[idx(p$matches)]),
       reason = p$reason %||% "", shortlist = a$sl$sponsor)
}

# Track record of a set of registry names as of a date: trials registered before the date,
# and earlier trials whose window had closed with a known outcome, and their failures.
sponsor_record <- function(names, as_of, reg, h = PRECEDENT$window_years) {
  tr <- sponsor_ref(reg)
  if (!length(names)) return(list(prior_n = NA_real_, closed = NA_real_, failed = NA_real_))
  i <- tr$sponsor %in% names
  wend <- add_years(tr$start_date, h)
  cl <- i & tr$at_risk & !tr$y_missing & !is.na(wend) & wend <= as_of
  list(prior_n = sum(i & !is.na(tr$first_post_date) & tr$first_post_date < as_of), closed = sum(cl), failed = sum(tr$y_recruit[cl]))
}
