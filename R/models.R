# Which Claude model runs each step. A session starts with PRECEDENT$agents (R/config.R): Claude
# Opus 5.5 for every step (user decision, 2026-12-22). PRECEDENT$tested_agents is the set the
# instructions were tested with: the matcher and the second reader on Opus 5.5, the other five on
# Haiku 5.5 or Sonnet 5.5. In the app's Models window the user can put a step on Opus 5.5, on
# Opus 5.6 or on its tested model. The choice belongs to the session: every function that calls a
# model takes it as `agents`, and the dossier records it.
# What was measured on the development pairs holds for the tested set only.

MODEL_NAMES <- c(   # least capable first
  "claude-haiku-5-5" = "Claude Haiku 5.5", "claude-sonnet-5-5" = "Claude Sonnet 5.5",
  "claude-opus-5-5" = "Claude Opus 5.5", "claude-opus-5-6" = "Claude Opus 5.6")
model_name <- function(id) { x <- unname(MODEL_NAMES[id]); ifelse(is.na(x), id, x) }

# The models offered for every step, with the effort Anthropic advises starting from. Another model
# is offered once it is added here, with its name above and its prices in R/config.R.
OFFERED_MODELS <- c("claude-opus-5-5" = "medium", "claude-opus-5-6" = "medium")
# Thinking counts toward max_tokens, so a limit set for a smaller model could cut an answer off.
# claude_body() raises the limit of every request to Opus 5.6. On Opus 5.5 the profiler, the checker,
# the sponsor match and the advisor get the higher limit through output_limit(); the matcher, the
# labeller and the second reader keep theirs (8,000 and 2,000 tokens; the longest answers were 2,028
# and 426), so that their saved readings stay valid. Not above 21,000: requests are not streamed.
OPUS_MAX_TOKENS <- 20000
output_limit <- function(n, model) if (model %in% names(OFFERED_MODELS)) max(n, OPUS_MAX_TOKENS) else n

MODEL_STEPS <- list(
  profiler = c("Profiler", "reads the plan"),
  verifier = c("Checker", "checks the profile against the plan"),
  sponsor = c("Sponsor match", "finds the sponsor's names in the registry"),
  matcher = c("Matcher", "compares each trial with the plan"),
  labeller = c("Labeller", "reads why a trial stopped"),
  adjudicator = c("Second reader", "settles doubtful stop reasons"),
  advisor = c("Advisor", "suggests changes to the plan"))

# The models a step can run on: the default first, then the others offered and the tested one.
model_options <- function(step) {
  d <- PRECEDENT$agents[[step]]$model; t <- PRECEDENT$tested_agents[[step]]$model
  m <- unique(c(d, names(OFFERED_MODELS), t))
  tag <- ifelse(m == d & m == t, " (default, tested)", ifelse(m == d, " (default)", ifelse(m == t, " (tested)", "")))
  setNames(m, paste0(model_name(m), tag))
}
# A model of a step with its effort: that of the default or the tested set where the model is
# theirs. NULL for a model the step does not offer.
step_model <- function(step, model) {
  for (set in PRECEDENT[c("agents", "tested_agents")]) if (identical(set[[step]]$model, model)) return(set[[step]])
  if (model %in% names(OFFERED_MODELS)) list(model = model, effort = OFFERED_MODELS[[model]])
}
# `choice`: model by step. A step left out, or given a model it does not offer, keeps the default.
agents_with <- function(choice) {
  out <- PRECEDENT$agents
  for (s in intersect(names(choice), names(out))) { a <- step_model(s, choice[[s]]); if (!is.null(a)) out[[s]] <- a }
  out
}
agents_all <- function(model) agents_with(setNames(rep(list(model), length(MODEL_STEPS)), names(MODEL_STEPS)))
agents_label <- function(agents) {
  m <- vapply(agents, function(a) a$model, "")
  if (length(unique(m)) == 1) paste(model_name(m[[1]]), "for every step")
  else if (identical(m, vapply(PRECEDENT$tested_agents, function(a) a$model, ""))) "the tested models"
  else "your own choice of models"
}

# Live cost of one call of the sponsor match and the later steps; plan_read_cost() (R/plan_input.R)
# covers the profiler and the checker. For a step on its tested model it is the measured mean
# (PRECEDENT$cost_per_call). For another model it is worked out from the tokens of the same step:
# AGENT_TOKENS holds the mean input, cache write, cache read and output tokens per call in the
# usage log (tested models, 2026-12-22; the advisor's are from three runs of draft 3.4 on Claude Opus 5.5).
AGENT_TOKENS <- list(sponsor = c(678, 276, 415, 137), matcher = c(31, 3983, 3390, 1214), labeller = c(33, 3043, 0, 56),
                     adjudicator = c(93, 3043, 0, 74), advisor = c(7113, 5398, 0, 3168))
call_cost <- function(step, agents = PRECEDENT$agents) {
  m <- agents[[step]]$model
  if (identical(m, PRECEDENT$tested_agents[[step]]$model)) return(PRECEDENT$cost_per_call[[step]])
  k <- AGENT_TOKENS[[step]]; p <- PRICES[[m]]
  (k[1] * p[1] + k[2] * 1.25 * p[1] + k[3] * p[3] + k[4] * p[2]) / 1e6
}
# A whole dossier: the plan read and checked, the sponsor matched, the candidates and their stop
# reasons read, and one advisor call.
dossier_total_cost <- function(n_cand, n_reads, agents = PRECEDENT$agents, words = 600)
  plan_read_cost(words, agents) + call_cost("sponsor", agents) + dossier_cost_estimate(n_cand, n_reads, agents = agents) + call_cost("advisor", agents)
