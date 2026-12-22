# Precedent: settings shared by the app, the scripts and the tests.
# Every value that changes a forecast is recorded with the forecast.

PRECEDENT <- list(
  version = "0.1.0-draft",
  prompt_version = "p1-2026-12-18",

  # Model of the earlier drafts' functions when they are called without one. The agents of the
  # app are set below (tested_agents, agents).
  model = Sys.getenv("PRECEDENT_MODEL", "claude-haiku-5-5"),
  effort = Sys.getenv("PRECEDENT_EFFORT", "low"),
  # "live" calls the Claude API; "mock" returns synthetic readings at no cost.
  llm_mode = Sys.getenv("PRECEDENT_LLM", "live"),
  api_version = "2026-10-21",
  max_parallel = 8,

  # Forecast question and reporting
  window_years = 4,
  start_year_from = 2008,   # default first start year of the precedent era (user decision 2026-12-20; R/era.R)
  interval = 0.80,
  abstain_W = 2,
  # Evidence tiers for the precedents alone (R/whatif.R): the width of their
  # Jeffreys interval at tier_level. Wider than too_few: the precedents cannot
  # show a rate; at most informative: precise enough to compare designs.
  tier_level = 0.95,
  tier_widths = c(too_few = 0.5, informative = 0.2),
  # Phase II oncology dossier (app.R from 2026-12-19): model and effort of each agent.
  # tested_agents: what the instructions were tested with. agents: what the app starts with, Claude
  # Opus 5.5 for every agent (user decision, 2026-12-22). The Models window offers both, and Claude
  # Opus 5.6 (R/models.R). PRECEDENT_CHEAP=1 starts every agent on Claude Haiku 5.5 at low effort,
  # for checking that the code runs; the answers are then not fit for use.
  tested_agents = lapply(list(
    profiler = c("claude-haiku-5-5", "low"), verifier = c("claude-sonnet-5-5", "medium"),
    matcher = c("claude-opus-5-5", "medium"), labeller = c("claude-sonnet-5-5", "low"),
    adjudicator = c("claude-opus-5-5", "medium"), advisor = c("claude-sonnet-5-5", "medium"),
    sponsor = c("claude-haiku-5-5", "low")), function(x) list(model = x[1], effort = x[2])),
  agents = local({
    x <- if (identical(Sys.getenv("PRECEDENT_CHEAP"), "1")) c("claude-haiku-5-5", "low") else c("claude-opus-5-5", "medium")
    a <- c("profiler", "verifier", "matcher", "labeller", "adjudicator", "advisor", "sponsor")
    setNames(rep(list(list(model = x[1], effort = x[2])), length(a)), a)
  }),
  # Live cost per call of the tested models in USD, from the usage log, for the estimate shown
  # before a run (other models: call_cost(), R/models.R).
  # First live dossier (2026-12-20): matcher draft 4.1 on Opus 0.047 per read (draft 4 was
  # 0.041); labeller 2.4 on Sonnet 0.008 per stop; advisor 3.1 on Sonnet 0.047. Opus
  # adjudication runs on the stops the rule check doubts.
  cost_per_call = c(matcher = 0.047, labeller = 0.008, adjudicator = 0.02,
                    advisor = 0.047, sponsor = 0.0002),
  consult_cap = 8,          # most questions put to the user per dossier (match and label questions together)
  dossier_show = 20,        # precedents shown first in the dossier; consult questions come only from these
  stale_years = 1,          # open trials listed this long after anticipated completion are excluded
  n_candidates = 100,
  n_reads = 5,
  # Prior strength m of the reference-class estimator. NA uses the
  # empirical-Bayes estimate from design cells (the proposal's default).
  m_fixed = suppressWarnings(as.numeric(Sys.getenv("PRECEDENT_M", NA))),

  # Attributes left out of the weights in the draft. Planned enrollment is
  # dropped because the registry API reports actual enrollment for finished
  # trials, which would let the outcome leak into the similarity score.
  drop_attrs = c("N"),

  data_dir = "data",
  cache_dir = "cache",
  db_file = file.path("data", "registry.duckdb"),
  # Phase II cancer registry (scripts/build_registry_onc.R)
  db_file_onc = file.path("data", "registry_onc2.duckdb")
)

# Attribute weights: a full mismatch multiplies a candidate's weight by exp(-theta).
# Values follow the long proposal (Table 1); spsize is a draft judgment.
THETA <- c(
  ind = log(4), line = log(4), bio = log(2), elig = log(2),
  comp = log(2), phase = log(2), compet = log(2), spon = log(2),
  N = log(1.5), sites = log(1.5), geo = log(1.5), era = log(2),
  spsize = log(1.5)
)

LLM_ATTRS <- c("ind", "line", "bio", "elig")

ATTR_LABELS <- c(
  ind = "Indication and population", line = "Line of therapy",
  bio = "Biomarker selection", elig = "Eligibility restrictiveness",
  comp = "Comparator and masking", phase = "Phase",
  compet = "Competing trials at start", spon = "Sponsor class",
  N = "Planned enrollment", sites = "Number of sites", geo = "Regions",
  era = "Era", spsize = "Sponsor size (earlier trials)"
)

LEVELS <- c(same = 0, adjacent = 0.5, different = 1)

SUBREASONS <- c(
  eligible_pool = "Too few eligible patients",
  competition = "Competing trials or treatments",
  site_operational = "Site or operational problems",
  no_detail = "No detail given"
)

# Detail of a stop labelled "other" (labeller draft 2.4, user decision 2026-12-19).
# Shown in the dossier; never split out in the forecast or the outcome breakdown.
OTHER_DETAILS <- c(
  operational = "Supply, staff, logistics, regulatory, insurance or protocol change",
  retention = "Participants withdrew or dropped out after enrolling",
  earlier_phase = "An earlier phase or part of the study did not progress",
  unclear = "Points to a reason without stating it"
)

STOP_CATEGORIES <- c("recruitment", "safety", "efficacy_futility",
                     "business_strategic", "other", "no_usable_reason")

# List prices in USD per million tokens: input, output, cache read. Cache
# writes are charged at 1.25 x input; batches at half price. Used only for the
# cost estimate in the usage log.
PRICES <- list(
  "claude-haiku-5-5" = c(0.10, 0.50, 0.01),
  "claude-sonnet-5-5" = c(2, 10, 0.10),
  "claude-opus-5-5" = c(4, 20, 0.20),
  "claude-opus-5-6" = c(4, 20, 0.20),
  "claude-fable-5-2" = c(8, 40, 0.20),
  "claude-opus-4-6" = c(5, 25, 0.50),
  # only as fallbacks of a declined request (R/claude.R)
  "claude-opus-5" = c(5, 25, 0.50),
  "claude-opus-4-8" = c(5, 25, 0.50)
)
