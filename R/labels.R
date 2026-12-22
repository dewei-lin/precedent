# Reasons for stopping and the primary outcome.
#
# The keyword rule is the pre-registered rule of the evaluation plan. In the
# app it labels every stopped trial that the labeller has not read yet, so the
# base rates exist before any model call; a labeller label replaces it once cached.

.kw <- list(
  recruitment = paste(
    "accru", "enrol", "recruit", "low participation", "poor participation",
    "lack of (eligible )?(patients|participants|subjects|volunteers)",
    "insufficient (number of )?(eligible )?(patients|participants|subjects)",
    "(slow|poor|low) inclusion", "inclusion rate", "few (eligible )?(patients|participants|subjects)",
    "not enough (patients|participants|subjects)", "unable to (identify|find|enrol|enroll|recruit)",
    "no (patients|participants|subjects) (were )?(enrolled|recruited)", "target sample",
    sep = "|"),
  safety = "safety|adverse|toxicit|side effect|death|harm",
  efficacy_futility = "futil|efficacy|interim analys|lack of (benefit|effect|efficacy)|did not meet|primary endpoint|ineffective|dsmb|data monitoring",
  business_strategic = "sponsor|business|commercial|strategic|fund|financ|portfolio|company|acqui|development program|budget|priorit",
  other = "."
)

.kw_sub <- list(
  eligible_pool = "eligib|criteria|rare|population|prevalence|screen fail|few (eligible )?(patients|participants|subjects)",
  competition = "compet|approv|standard of care|other (trials|studies)|availab|alternative (treatment|therap)",
  site_operational = "site|investigator|covid|pandemic|staff|logist|cent(er|re)|institution|operational"
)

kw_label_one <- function(why) {
  t <- tolower(norm_ws(why %||% ""))
  # Drop negated reasons such as "not due to safety reasons".
  t <- gsub("(not|no|none) (due to|related to|because of|for|based on)( any)? [a-z /-]{0,40}?(safety|efficacy|toxicity|futility)( reasons?| concerns?)?", " ", t, perl = TRUE)
  if (is.na(t) || nchar(gsub("[^a-z]", "", t)) < 3)
    return(c(category = "no_usable_reason", subreason = "not_applicable"))
  for (cat in names(.kw)) {
    if (grepl(.kw[[cat]], t, perl = TRUE)) {
      sub <- "not_applicable"
      if (cat == "recruitment") {
        sub <- "no_detail"
        for (s in names(.kw_sub)) if (grepl(.kw_sub[[s]], t, perl = TRUE)) { sub <- s; break }
      }
      return(c(category = cat, subreason = sub))
    }
  }
  c(category = "no_usable_reason", subreason = "not_applicable")
}

kw_label <- function(why) {
  res <- lapply(why, kw_label_one)
  data.frame(category = vapply(res, `[[`, "", "category"),
             subreason = vapply(res, `[[`, "", "subreason"), stringsAsFactors = FALSE)
}

# Outcome of each trial for a launch forecast (age 0, window h years) at as_of.
#   at_risk : window closed and outcome known, so the trial can enter a reference class
#   y       : 1 recruitment failure in window, 0 otherwise, NA when stopped without a usable reason
# `category`/`subreason` are the best available labels (labeller, else keyword rule).
derive_outcomes <- function(trials, as_of, h = PRECEDENT$window_years, stale_years = PRECEDENT$stale_years) {
  start <- trials$start_date
  closed <- !is.na(start) & add_years(start, h) <= as_of
  open_status <- trials$status %in% c("RECRUITING", "ACTIVE_NOT_RECRUITING", "ENROLLING_BY_INVITATION",
                                      "NOT_YET_RECRUITING", "SUSPENDED")
  stale <- open_status & !is.na(trials$cd_date) & add_years(trials$cd_date, stale_years) < as_of
  known <- trials$status %in% c("COMPLETED", "TERMINATED", "WITHDRAWN") | (open_status & !stale)

  trials$window_closed <- closed
  trials$excluded_stale <- closed & stale
  trials$at_risk <- closed & known
  # Phase II cancer registry: trials with every site in China enter no rate, because
  # most of their records end in unknown status (eval plan, Data).
  if (!is.null(trials$china_only)) trials$at_risk <- trials$at_risk & !trials$china_only
  stop_outcomes(trials, h)
}

# Date of a stop (user decision 2026-12-20): the primary completion date, which for a
# terminated trial marks the end of data collection for the primary outcome and lies
# closest to the stop; else the completion date, which can trail by months of follow-up;
# else the last update. A stop cannot postdate the record that reports it, so the date is
# capped at the last update, which also catches anticipated dates left on withdrawn records.
# NA for trials that did not stop.
stop_date_of <- function(trials) {
  d <- trials$pcd_date
  d[is.na(d)] <- trials$cd_date[is.na(d)]
  d[is.na(d)] <- trials$last_update_date[is.na(d)]
  lu <- trials$last_update_date
  cap <- !is.na(d) & !is.na(lu) & d > lu
  d[cap] <- lu[cap]
  d[!trials$status %in% c("TERMINATED", "WITHDRAWN")] <- NA
  d
}

# Stop date and outcome flags from the dates and the current label. Also applied to the
# candidates of a saved dossier (refresh_dossier), so an older dossier shows the outcomes
# a new run would.
stop_outcomes <- function(trials, h = PRECEDENT$window_years) {
  trials$stop_date <- stop_date_of(trials)
  sw <- !is.na(trials$stop_date) & trials$stop_date <= add_years(trials$start_date, h)
  sw[is.na(sw)] <- FALSE
  trials$stopped_in_window <- sw
  trials$y_recruit <- ifelse(sw & trials$category == "recruitment", 1, 0)
  trials$y_missing <- sw & trials$category == "no_usable_reason"
  trials
}

# Outcome used by the estimators. A stop without a usable reason has a missing outcome
# and enters no rate, reference class or cohort (proposal, Labels); the dossier still
# lists the trial for the statistician.
outcome_y <- function(tr) ifelse(tr$y_missing %in% TRUE, NA_real_, tr$y_recruit)
