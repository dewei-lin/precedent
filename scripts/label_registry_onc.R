# Labels the stated reason of every stopped trial in the phase II oncology
# registry with the labeller 2.4 workflow (the labeller, the keyword rule and
# the rule check as second coders, the adjudicator wherever they disagree), in
# two Message Batches (half price, results within 24 hours). Identical reasons
# ("Low accrual") are read once. Dry run by default: no API call is made.
#
# Usage (from the project folder):
#   Rscript scripts/label_registry_onc.R                       # counts and cost estimate only
#   Rscript scripts/label_registry_onc.R --live --max-usd 8    # sends both stages live, stops at the cap
#   Rscript scripts/label_registry_onc.R --submit [--limit N]  # submits the next stage as a batch
#   Rscript scripts/label_registry_onc.R --collect <batch_id>  # caches the results of an ended batch
#   Rscript scripts/label_registry_onc.R --save [--db FILE]    # writes the labels once every reading is cached
#
# Stage 1 is the labeller on every reason not yet read. Stage 2 is the
# adjudicator on the reasons that need it, which are known only after stage 1.
# Batch order: --submit, --collect, --submit, --collect, --save. Live order:
# --live, then --save. Both paths fill the same cache, so they can be mixed, and
# --limit N works with every option (the first N trials of the pool).
# --save never sends a request: it stops if any reading is missing from the cache.
# In mock mode (PRECEDENT_LLM=mock) --save runs on mock readings and writes only
# to a file given with --db, never to the registry.
source("scripts/load.R")
args <- commandArgs(trailingOnly = TRUE)
arg_val <- function(flag) { i <- match(flag, args); if (is.na(i) || i == length(args)) NULL else args[i + 1] }

db_file <- arg_val("--db") %||% PRECEDENT$db_file_onc
mock <- PRECEDENT$llm_mode == "mock"
reg <- load_registry(db_file, cancer_only = TRUE)
lab <- PRECEDENT$agents$labeller; adj <- PRECEDENT$agents$adjudicator
ADJ <- DRAFTS$adjudicator   # the second reader's instructions and the name its readings are cached under
VERSION <- "labeller_v2.4"

# The pool: stopped trials that can enter a reference class (window closed,
# outcome known, not China-only), with a stated reason, labelled so far only by
# the keyword rule. A stop with no stated reason has nothing to read.
tr <- reg$trials
pool <- tr[tr$at_risk %in% TRUE & tr$stopped_in_window %in% TRUE & tr$label_source %in% "keyword rule" &
           nzchar(trimws(tr$why_stopped %||% "")) & !is.na(tr$why_stopped), ]
lim <- arg_val("--limit")
if (!is.null(lim)) pool <- head(pool, as.integer(lim))

# Readings the workflow will ask for, keyed as run_label_workflow keys them, so
# the batch results are cache hits when --save runs the workflow.
lab_items <- labeller_items_v2(pool$why_stopped, lab$model, lab$effort)
lab_keys <- vapply(lab_items, function(it) claude_key("labeller_v2", it$body, 1L), "")
cached <- function(agent, keys) vapply(keys, function(k) !is.null(cache_get(agent, k)), TRUE, USE.NAMES = FALSE)
lab_done <- cached("labeller_v2", lab_keys)
flags <- rule_flags(pool$why_stopped)
kw <- kw_label(pool$why_stopped)$category

# Which reasons need the adjudicator: known from the labeller's reading where
# cached; otherwise only the rule check is known in advance.
needs_adj <- function() {
  out <- nzchar(flags)
  if (any(lab_done)) {
    r <- run_labeller_v2(pool$nct[lab_done], pool$why_stopped[lab_done], lab$model, lab$effort)
    out[lab_done] <- is.na(r$category) | r$category != kw[lab_done] | r$quotes_ok %in% FALSE | nzchar(flags[lab_done])
  }
  out
}
adj_items <- function(idx) labeller_items_v2(pool$why_stopped[idx], adj$model, adj$effort, ADJ$system, notes = rule_note(flags[idx]))
adj_keys <- function(idx) vapply(adj_items(idx), function(it) claude_key(ADJ$agent, it$body, 1L), "")

# ---- counts and cost --------------------------------------------------------

u1 <- !duplicated(lab_keys)
na <- needs_adj()
known <- lab_done
akeys <- if (any(na & known)) adj_keys(which(na & known)) else character(0)
adj_todo_known <- sum(!duplicated(akeys) & !cached(ADJ$agent, akeys))
flag_new <- sum(u1 & !lab_done & nzchar(flags))
unflag_new <- sum(u1 & !lab_done & !nzchar(flags))
cat(sprintf("Registry: %s\n", db_file))
cat(sprintf("Pool: %d stopped trials with a stated reason, labelled so far by the keyword rule only (%d start in 2021, the test year)\n",
            nrow(pool), sum(format(pool$start_date, "%Y") == "2021", na.rm = TRUE)))
cat(sprintf("Distinct reasons: %d; labeller readings cached: %d; to send: %d\n",
            sum(u1), sum(u1 & lab_done), sum(u1 & !lab_done)))
cat(sprintf("Adjudicator: %d readings known to be needed and not cached; of the reasons not yet read, %d are flagged by the rule check\n",
            adj_todo_known, flag_new))

# Per-call tokens, from the draft 2.4 tuning runs (cache/usage_log.csv): the
# system prompt is about 2,900 tokens, the reason (and the rule note) 35 to 50,
# the reply about 62 (labeller) and 75 (adjudicator). On the 200 tuning texts,
# 16% of the texts the rule check did not flag still went to the adjudicator
# (18 of 115: a disagreement with the keyword rule or a failed quote); the range
# below uses 10% to 25%.
SYS <- 2900
tok <- list(labeller = c(inp = 35, out = 62), adjudicator = c(inp = 50, out = 75))
per_call <- function(model, t, scenario) {
  p <- PRICES[[model]]
  hit <- t[["inp"]] * p[1] + SYS * p[3] + t[["out"]] * p[2]
  miss <- t[["inp"]] * p[1] + SYS * 1.25 * p[1] + t[["out"]] * p[2]
  switch(scenario, live = hit, batch_hit = hit / 2, batch_miss = miss / 2) / 1e6
}
n_lab <- sum(u1 & !lab_done)
n_adj <- adj_todo_known + flag_new + c(lo = 0.10, mid = 0.16, hi = 0.25) * unflag_new
cost <- function(scenario, h = 1) {
  cl <- h * per_call(lab$model, tok$labeller, if (scenario == "live") "live" else "batch_hit") +
        (1 - h) * per_call(lab$model, tok$labeller, "batch_miss")
  ca <- h * per_call(adj$model, tok$adjudicator, if (scenario == "live") "live" else "batch_hit") +
        (1 - h) * per_call(adj$model, tok$adjudicator, "batch_miss")
  n_lab * cl + n_adj * ca
}
cat(sprintf("Calls: labeller (%s) %d; adjudicator (%s) about %.0f (range %.0f to %.0f)
",
            lab$model, n_lab, adj$model, n_adj[["mid"]], n_adj[["lo"]], n_adj[["hi"]]))
cat("Cost estimate (USD; middle figure, then the range over the adjudicator share):
")
show <- function(label, v) cat(sprintf("  %-46s $%5.2f  ($%.2f to $%.2f)
", label, v[["mid"]], v[["lo"]], v[["hi"]]))
show("live, after one call warms the prompt cache", cost("live"))
show("batch, every request a cache hit", cost("batch", 1))
show("batch, cache hits at 64% (docs: 30% to 98%)", cost("batch", 0.64))
show("batch, cache hits at 30%", cost("batch", 0.30))
cat("Batch and cache discounts stack, but cache hits inside a batch are best-effort, so the batch
",
    "cost is uncertain; the live path is the predictable one (--live with --max-usd as a cap).
", sep = "")

# ---- stages -----------------------------------------------------------------

batch_log <- file.path(PRECEDENT$cache_dir, "batches.csv")
log_batch <- function(b, agent, n) utils::write.table(
  data.frame(time = format(Sys.time()), id = b$id, n = n, model = if (agent == "labeller_v2") lab$model else adj$model,
             agent = agent, registry = basename(db_file)),
  batch_log, sep = ",", row.names = FALSE, col.names = !file.exists(batch_log), append = TRUE)

spent_since <- function(t0) {
  u <- utils::read.csv(file.path(PRECEDENT$cache_dir, "usage_log.csv"))
  u <- u[u$agent %in% c("labeller_v2", ADJ$agent) & as.POSIXct(u$time) >= t0, ]
  sum(u$cost_usd)
}
# Sends one stage live in chunks: the first reading alone, so the rest find the
# system prompt in the cache, then chunks of 200; stops before a chunk once the
# spend since the start passes the cap.
run_live <- function(agent, items, cap, t0) {
  if (!length(items)) return(invisible(TRUE))
  chunks <- c(list(1L), split(seq_along(items)[-1], ceiling(seq_along(items[-1]) / 200)))
  for (k in seq_along(chunks)) {
    s <- spent_since(t0)
    if (s >= cap) { cat(sprintf("Stopped: $%.2f spent, cap $%.2f. Run again to continue from the cache.\n", s, cap)); return(invisible(FALSE)) }
    claude_run(agent, items[chunks[[k]]])
    cat(sprintf("[%s] %d of %d sent; $%.2f spent\n", agent, max(chunks[[k]]), length(items), spent_since(t0)))
  }
  invisible(TRUE)
}

if ("--live" %in% args) {
  if (PRECEDENT$llm_mode != "live") stop("--live needs PRECEDENT_LLM=live")
  if (is.null(arg_val("--max-usd"))) stop("--live needs --max-usd, the most to spend in this run")
  cap <- as.numeric(arg_val("--max-usd"))
  t0 <- as.POSIXct(format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
  todo <- which(u1 & !lab_done)
  ok <- run_live("labeller_v2", lab_items[todo], cap, t0)
  if (ok) {
    lab_done <- cached("labeller_v2", lab_keys)
    na <- needs_adj()
    idx <- which(na)
    keys <- adj_keys(idx)
    todo <- idx[!duplicated(keys) & !cached(ADJ$agent, keys)]
    ok <- run_live(ADJ$agent, adj_items(todo), cap, t0)
  }
  cat(sprintf("Spent in this run: $%.2f\n", spent_since(t0)))
  if (ok) cat("Every reading is cached. Run --save to write the labels.\n")
} else if ("--submit" %in% args) {
  if (PRECEDENT$llm_mode != "live") stop("--submit needs PRECEDENT_LLM=live")
  if (n_lab) {
    todo <- which(u1 & !lab_done)
    b <- claude_batch_submit("labeller_v2", lab_items[todo])
    log_batch(b, "labeller_v2", length(todo))
    cat("Stage 1 submitted: batch", b$id, "with", length(todo), "labeller readings.\n",
        "Collect with: Rscript scripts/label_registry_onc.R --collect", b$id, "\n")
  } else {
    idx <- which(na)
    keys <- adj_keys(idx)
    todo <- idx[!duplicated(keys) & !cached(ADJ$agent, keys)]
    if (!length(todo)) { cat("Every reading is cached. Run --save.\n"); quit(save = "no") }
    b <- claude_batch_submit(ADJ$agent, adj_items(todo))
    log_batch(b, ADJ$agent, length(todo))
    cat("Stage 2 submitted: batch", b$id, "with", length(todo), "adjudicator readings.\n",
        "Collect with: Rscript scripts/label_registry_onc.R --collect", b$id, "\n")
  }
} else if (!is.null(arg_val("--collect"))) {
  id <- arg_val("--collect")
  lg <- if (file.exists(batch_log)) utils::read.csv(batch_log) else NULL
  agent <- if (!is.null(lg) && "agent" %in% names(lg)) lg$agent[match(id, lg$id)] else NA
  if (is.na(agent)) stop("batch ", id, " is not in ", batch_log, " with an agent name")
  b <- claude_batch_status(id)
  cat("status:", b$processing_status, "; counts:",
      paste(names(b$request_counts), unlist(b$request_counts), sep = "=", collapse = ", "), "\n")
  if (identical(b$processing_status, "ended")) cat("results cached:", claude_batch_collect(agent, b), "\n")
} else if ("--save" %in% args) {
  if (mock && is.null(arg_val("--db"))) stop("in mock mode --save writes only to a file given with --db")
  if (!mock) {
    keys <- adj_keys(which(na))
    miss_lab <- sum(!lab_done); miss_adj <- sum(!cached(ADJ$agent, keys))
    if (miss_lab || miss_adj) stop(sprintf("not every reading is cached (labeller %d, adjudicator %d missing); --save sends no request",
                                           miss_lab, miss_adj))
  }
  labels <- run_label_workflow(pool$nct, pool$why_stopped, lab$model, lab$effort, adj$model, adj$effort)
  ok <- !is.na(labels$category)
  rows <- data.frame(nct = labels$nct[ok], why_hash = labels$why_hash[ok], category = labels$category[ok],
                     subreason = labels$subreason[ok], quote = labels$quote[ok], quote_ok = labels$quotes_ok[ok],
                     model = labels$model[ok],
                     prompt_version = ifelse(labels$source[ok] == "adjudicator", paste0("adjudicator_v", ADJ$version), VERSION),
                     labelled_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), stringsAsFactors = FALSE)
  save_llm_labels(rows, db_file)
  cat(sprintf("Saved %d labels to %s (%d unresolved, left on the keyword rule)\n", nrow(rows), db_file, sum(!ok)))
  cat("Source of the saved label:\n"); print(table(labels$source[ok]))
  cat("Keyword rule vs saved label:\n"); print(table(keyword = labels$kw_category[ok], saved = labels$category[ok]))
}
