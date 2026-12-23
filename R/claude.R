# Claude API client (raw HTTP through httr2; R has no official Anthropic SDK).
#
# Every reading is cached on disk by agent, model, effort, prompt version,
# request body and read number, so a forecast can be rebuilt from the cache
# without calling the model again. Mock mode returns synthetic readings at no cost.

ANTHROPIC_URL <- "https://api.anthropic.com/v1"

# JSON-schema helpers. `required` must stay an array, hence as.list().
js_obj <- function(props) list(type = "object", properties = props,
                               required = as.list(names(props)), additionalProperties = FALSE)
js_str <- function(desc = NULL) { s <- list(type = "string"); if (!is.null(desc)) s$description <- desc; s }
js_enum <- function(values, desc = NULL) { s <- list(type = "string", enum = as.list(values)); if (!is.null(desc)) s$description <- desc; s }
js_arr <- function(items) list(type = "array", items = items)

# One request body. `user_blocks` is a list of list(text =, cache =); cached
# blocks get a cache_control marker so a shared prefix is paid for once.
claude_body <- function(system, user_blocks, schema, max_tokens,
                        model = PRECEDENT$model, effort = PRECEDENT$effort) {
  content <- lapply(user_blocks, function(b) {
    blk <- list(type = "text", text = b$text)
    if (isTRUE(b$cache)) blk$cache_control <- list(type = "ephemeral")
    blk
  })
  list(
    model = model,
    max_tokens = if (identical(model, "claude-opus-5-6")) output_limit(max_tokens, model) else max_tokens,   # R/models.R
    system = list(list(type = "text", text = system, cache_control = list(type = "ephemeral"))),
    messages = list(list(role = "user", content = content)),
    output_config = list(effort = effort, format = list(type = "json_schema", schema = schema))
  )
}

claude_key <- function(agent, body, read = 1L) {
  digest::digest(list(agent = agent, prompt_version = PRECEDENT$prompt_version, body = body, read = read),
                 algo = "sha1")
}

.cache_file <- function(agent, key) file.path(PRECEDENT$cache_dir, "llm", agent, paste0(key, ".json"))

cache_get <- function(agent, key) {
  f <- .cache_file(agent, key)
  if (!file.exists(f)) return(NULL)
  jsonlite::read_json(f, simplifyVector = FALSE)
}

cache_put <- function(agent, key, entry) {
  f <- .cache_file(agent, key)
  dir.create(dirname(f), showWarnings = FALSE, recursive = TRUE)
  jsonlite::write_json(entry, f, auto_unbox = TRUE, null = "null", pretty = TRUE, digits = NA)
}

usage_cost <- function(model, u, batch = FALSE) {
  p <- PRICES[[model]] %||% c(NA, NA, NA)
  inp <- u$input_tokens %||% 0; cw <- u$cache_creation_input_tokens %||% 0
  cr <- u$cache_read_input_tokens %||% 0; out <- u$output_tokens %||% 0
  cost <- (inp * p[1] + cw * 1.25 * p[1] + cr * p[3] + out * p[2]) / 1e6
  if (batch) cost <- cost / 2
  cost
}

log_usage <- function(agent, model, u, batch = FALSE) {
  f <- file.path(PRECEDENT$cache_dir, "usage_log.csv")
  dir.create(dirname(f), showWarnings = FALSE, recursive = TRUE)
  row <- data.frame(time = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), agent = agent, model = model,
                    input = u$input_tokens %||% 0, cache_write = u$cache_creation_input_tokens %||% 0,
                    cache_read = u$cache_read_input_tokens %||% 0, output = u$output_tokens %||% 0,
                    cost_usd = round(usage_cost(model, u, batch), 6), batch = batch)
  if (!file.exists(f)) utils::write.table(row[0, ], f, sep = ",", row.names = FALSE)
  utils::write.table(row, f, sep = ",", row.names = FALSE, col.names = FALSE, append = TRUE)
}

usage_summary <- function() {
  f <- file.path(PRECEDENT$cache_dir, "usage_log.csv")
  if (!file.exists(f)) return(data.frame())
  u <- utils::read.csv(f)
  aggregate(cbind(calls = 1, input, cache_write, cache_read, output, cost_usd) ~ agent + model, data = u, FUN = sum)
}

claude_http <- function(path = "messages") {
  key <- Sys.getenv("ANTHROPIC_API_KEY")
  if (!nzchar(key)) stop("No Anthropic API key is set. Close the app and open it again with a key: Rscript start.R asks for one; in R, run Sys.setenv(ANTHROPIC_API_KEY = \"your key\") first. The example dossier needs no key.", call. = FALSE)
  httr2::request(ANTHROPIC_URL) |>
    httr2::req_url_path_append(path) |>
    httr2::req_headers(`x-api-key` = key, `anthropic-version` = PRECEDENT$api_version, .redact = "x-api-key") |>
    httr2::req_retry(max_tries = 4,
                     is_transient = function(r) httr2::resp_status(r) %in% c(429, 500, 502, 503, 529)) |>
    httr2::req_error(is_error = function(r) FALSE) |>
    httr2::req_timeout(600)
}

# The request for one body. A safety classifier can decline a request, and benign life-science text
# can set it off; `fallbacks` then has the server run the request again on the model Anthropic
# recommends for that kind of refusal. It is sent with the two Opus models the app offers, and added
# here rather than in claude_body() so that it is not part of the cache key: saved readings stay valid.
FALLBACK_BETA <- "server-side-fallback-2026-07-01"
claude_post <- function(body) {
  r <- claude_http()
  if (body$model %in% names(OFFERED_MODELS)) {
    body$fallbacks <- "default"
    r <- httr2::req_headers(r, `anthropic-beta` = FALLBACK_BETA)
  }
  httr2::req_body_json(r, body, auto_unbox = TRUE, digits = NA)
}

# Input tokens of a request body from the free token-counting endpoint (for cost
# estimates before a paid run). The output schema is left out, so the count is a
# little low.
claude_count_tokens <- function(body) {
  b <- body[c("model", "system", "messages")]
  r <- claude_http("messages/count_tokens") |> httr2::req_body_json(b, auto_unbox = TRUE, digits = NA) |> httr2::req_perform()
  x <- httr2::resp_body_json(r, simplifyVector = FALSE)
  if (httr2::resp_status(r) != 200) stop("count_tokens failed: ", x$error$message %||% httr2::resp_status(r))
  x$input_tokens
}

# Reads the JSON answer out of a Messages API response.
parse_message <- function(msg) {
  stop_reason <- msg$stop_reason %||% NA_character_
  if (identical(stop_reason, "refusal")) return(list(ok = FALSE, error = "refusal"))
  if (identical(stop_reason, "max_tokens")) return(list(ok = FALSE, error = "max_tokens reached"))
  # Opus 5.6: the output never matched the schema. It must be discarded, even if it parses.
  if (identical(stop_reason, "schema_enforcement_failed")) return(list(ok = FALSE, error = "schema_enforcement_failed"))
  texts <- Filter(function(b) identical(b$type, "text"), msg$content %||% list())
  if (!length(texts)) return(list(ok = FALSE, error = "no text block"))
  parsed <- tryCatch(jsonlite::fromJSON(texts[[length(texts)]]$text, simplifyVector = FALSE),   # after a fallback, the last block
                     error = function(e) NULL)
  if (is.null(parsed)) return(list(ok = FALSE, error = "invalid JSON"))
  list(ok = TRUE, parsed = parsed, stop_reason = stop_reason)
}

# Runs many requests, reusing cached readings and sending the rest in parallel.
# `items`: list of list(body =, read =, mock = function() parsed).
# Returns one list(ok, parsed, cached, error, key) per item, in order.
claude_run <- function(agent, items, progress = NULL) {
  if (!length(items)) return(list())
  if (PRECEDENT$llm_mode == "mock") {
    return(lapply(items, function(it) list(ok = TRUE, parsed = it$mock(), cached = FALSE, key = NA, mock = TRUE)))
  }
  keys <- vapply(items, function(it) claude_key(agent, it$body, it$read %||% 1L), character(1))
  out <- vector("list", length(items))
  todo <- integer(0)
  for (i in seq_along(items)) {
    hit <- cache_get(agent, keys[i])
    if (!is.null(hit)) out[[i]] <- list(ok = TRUE, parsed = hit$parsed, cached = TRUE, key = keys[i])
    else todo <- c(todo, i)
  }
  # PRECEDENT_LLM=cache: reuse cached readings only and never call the API (free reanalysis).
  if (PRECEDENT$llm_mode == "cache") {
    for (i in todo) out[[i]] <- list(ok = FALSE, error = "not cached", cached = FALSE, key = keys[i])
    return(out)
  }
  # A second round resends only the requests whose output did not match the schema; a resend can succeed.
  for (round in 1:2) {
    if (!length(todo)) break
    again <- integer(0)
    reqs <- lapply(todo, function(i) claude_post(items[[i]]$body))
    resps <- httr2::req_perform_parallel(reqs, on_error = "continue", progress = FALSE,
                                         max_active = PRECEDENT$max_parallel)
    for (j in seq_along(todo)) {
      i <- todo[j]; r <- resps[[j]]
      if (inherits(r, "error")) { out[[i]] <- list(ok = FALSE, error = conditionMessage(r), key = keys[i]); next }
      body <- httr2::resp_body_json(r, simplifyVector = FALSE)
      if (httr2::resp_status(r) != 200) {
        out[[i]] <- list(ok = FALSE, error = paste0("HTTP ", httr2::resp_status(r), ": ", body$error$message %||% ""), key = keys[i])
        next
      }
      log_usage(agent, body$model %||% items[[i]]$body$model, body$usage)
      pm <- parse_message(body)
      if (pm$ok) {
        cache_put(agent, keys[i], list(agent = agent, key = keys[i], model = body$model,
                                       prompt_version = PRECEDENT$prompt_version, read = items[[i]]$read %||% 1L,
                                       created = format(Sys.time(), "%Y-%m-%dT%H:%M:%S"),
                                       usage = body$usage, parsed = pm$parsed))
      }
      out[[i]] <- c(pm, list(cached = FALSE, key = keys[i]))
      if (identical(pm$error, "schema_enforcement_failed")) again <- c(again, i)
    }
    todo <- again
  }
  if (!is.null(progress)) progress(length(items))
  out
}

# ---- Message Batches (half price, not real-time) ---------------------------

claude_batch_submit <- function(agent, items) {
  keys <- vapply(items, function(it) claude_key(agent, it$body, it$read %||% 1L), character(1))
  keep <- !duplicated(keys) & vapply(keys, function(k) is.null(cache_get(agent, k)), logical(1))
  if (!any(keep)) return(NULL)
  reqs <- unname(lapply(unname(which(keep)), function(i) list(custom_id = keys[[i]], params = items[[i]]$body)))
  r <- claude_http("messages/batches") |>
    httr2::req_body_json(list(requests = reqs), auto_unbox = TRUE, digits = NA) |>
    httr2::req_perform()
  b <- httr2::resp_body_json(r, simplifyVector = FALSE)
  if (httr2::resp_status(r) != 200) stop("Batch submit failed: ", b$error$message %||% httr2::resp_status(r))
  b
}

claude_batch_status <- function(batch_id) {
  r <- claude_http(file.path("messages/batches", batch_id)) |> httr2::req_perform()
  httr2::resp_body_json(r, simplifyVector = FALSE)
}

# Sends the uncached items as one batch, waits for it to end, writes the results
# to the cache, then returns claude_run() on the same items (now cache hits; an
# item the batch did not return is sent live).
claude_run_batch <- function(agent, items, poll = 60, max_wait_h = 24) {
  if (PRECEDENT$llm_mode != "live") return(claude_run(agent, items))
  b <- claude_batch_submit(agent, items)
  if (!is.null(b)) {
    message(sprintf("[%s] batch %s submitted (%d requests)", agent, b$id, sum(unlist(b$request_counts))))
    t_end <- Sys.time() + max_wait_h * 3600
    repeat {
      s <- claude_batch_status(b$id)
      if (identical(s$processing_status, "ended")) break
      if (Sys.time() > t_end) stop("batch ", b$id, " still running after ", max_wait_h, " hours")
      Sys.sleep(poll)
    }
    n_ok <- claude_batch_collect(agent, s)
    message(sprintf("[%s] batch ended: %d results cached; counts %s", agent, n_ok,
                    paste(names(s$request_counts), unlist(s$request_counts), sep = "=", collapse = ", ")))
  }
  claude_run(agent, items)
}

# Writes each succeeded batch result into the same cache the live calls use.
claude_batch_collect <- function(agent, batch) {
  r <- claude_http() |> httr2::req_url(batch$results_url) |> httr2::req_perform()
  lines <- strsplit(httr2::resp_body_string(r), "\n", fixed = TRUE)[[1]]
  lines <- lines[nzchar(lines)]
  n_ok <- 0
  for (ln in lines) {
    x <- jsonlite::fromJSON(ln, simplifyVector = FALSE)
    if (!identical(x$result$type, "succeeded")) next
    msg <- x$result$message
    log_usage(agent, msg$model, msg$usage, batch = TRUE)
    pm <- parse_message(msg)
    if (!pm$ok) next
    cache_put(agent, x$custom_id, list(agent = agent, key = x$custom_id, model = msg$model,
                                       prompt_version = PRECEDENT$prompt_version, read = 1L,
                                       created = format(Sys.time(), "%Y-%m-%dT%H:%M:%S"),
                                       usage = msg$usage, parsed = pm$parsed, batch = TRUE))
    n_ok <- n_ok + 1
  }
  n_ok
}
