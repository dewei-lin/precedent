# The model of each step (R/models.R): the default, the choice offered, and what changes in a request.

test_that("every agent starts on Opus 5.5, and each step also offers Opus 5.6 and its tested model", {
  d <- PRECEDENT$agents; tested <- PRECEDENT$tested_agents
  expect_setequal(names(MODEL_STEPS), names(d)); expect_identical(names(d), names(tested))
  expect_true(all(vapply(d, function(a) a$model == "claude-opus-5-5" && a$effort == "medium", TRUE)))
  for (s in names(d)) {
    o <- model_options(s)
    expect_equal(unname(o), unique(c("claude-opus-5-5", "claude-opus-5-6", tested[[s]]$model)))
    expect_match(names(o)[1], "(default", fixed = TRUE)
    expect_equal(unname(o)[grepl("tested)", names(o), fixed = TRUE)], tested[[s]]$model)   # one model carries the label
  }
  expect_equal(names(model_options("matcher")), c("Claude Opus 5.5 (default, tested)", "Claude Opus 5.6"))
  expect_equal(names(model_options("profiler")), c("Claude Opus 5.5 (default)", "Claude Opus 5.6", "Claude Haiku 5.5 (tested)"))
})

test_that("a choice of models takes effect only where the step offers it, and keeps the tested effort", {
  d <- PRECEDENT$agents; tested <- PRECEDENT$tested_agents
  newer <- agents_all("claude-opus-5-6")
  expect_true(all(vapply(newer, function(a) a$model == "claude-opus-5-6" && a$effort == "medium", TRUE)))
  expect_identical(agents_all("claude-opus-5-5"), d)
  one <- agents_with(list(profiler = "claude-opus-5-6"))
  expect_equal(one$profiler$model, "claude-opus-5-6"); expect_identical(one[-1], d[-1])
  expect_identical(agents_with(list(matcher = "claude-haiku-5-5", advisor = "no-such-model")), d)   # not offered: ignored
  expect_identical(agents_with(lapply(tested, function(a) a$model)), tested)                        # Haiku and Sonnet at their tested effort
  expect_equal(c(agents_label(d), agents_label(newer), agents_label(tested), agents_label(one)),
               c("Claude Opus 5.5 for every step", "Claude Opus 5.6 for every step", "the tested models", "your own choice of models"))
})

test_that("Opus requests get room to think; what was already run on Opus 5.5 keeps its request", {
  b <- function(m) claude_body("s", list(list(text = "t")), js_obj(list(a = js_str())), 4000, m, "medium")
  expect_equal(vapply(c("claude-haiku-5-5", "claude-opus-5-5", "claude-opus-5-6"), function(m) b(m)$max_tokens, 0, USE.NAMES = FALSE), c(4000, 4000, 20000))
  reg <- data.frame(sponsor = "A", sponsor_class = "INDUSTRY", n_trials = 1)
  lim <- function(m) c(profiler = profiler_body_v33("x", m, "medium")$max_tokens, sponsor = sponsor_picker_body("A", reg, m, "medium")$max_tokens,
                       matcher = matcher_body_v4("x", "NCT00000001", "y", m, "medium")$max_tokens, labeller = labeller_items_v2("z", m, "medium")[[1]]$body$max_tokens)
  expect_equal(lim("claude-opus-5-5"), c(profiler = 20000, sponsor = 20000, matcher = 8000, labeller = 2000))
  expect_equal(lim("claude-haiku-5-5"), c(profiler = 16000, sponsor = 600, matcher = 8000, labeller = 2000))   # the tested models' requests as before
  expect_true(all(lim("claude-opus-5-6") == 20000))
  # the fallback of a declined request goes with both Opus models and stays outside the cache key
  key <- Sys.getenv("ANTHROPIC_API_KEY", NA); Sys.setenv(ANTHROPIC_API_KEY = "test")
  on.exit(if (is.na(key)) Sys.unsetenv("ANTHROPIC_API_KEY") else Sys.setenv(ANTHROPIC_API_KEY = key))
  r0 <- claude_post(b("claude-sonnet-5-5")); expect_identical(r0$body$data, b("claude-sonnet-5-5")); expect_null(r0$headers$`anthropic-beta`)
  for (m in c("claude-opus-5-5", "claude-opus-5-6")) { r <- claude_post(b(m)); expect_null(b(m)$fallbacks)
    expect_equal(r$body$data$fallbacks, "default"); expect_equal(r$headers$`anthropic-beta`, FALLBACK_BETA) }
})

test_that("output that failed its schema is discarded and sent once more; the last text block is read", {
  msg <- function(stop, ...) list(model = "claude-opus-5-6", stop_reason = stop, usage = list(input_tokens = 1, output_tokens = 1), content = lapply(c(...), function(t) list(type = "text", text = t)))
  expect_equal(parse_message(msg("schema_enforcement_failed", '{"a":"x"}'))$error, "schema_enforcement_failed")
  expect_equal(parse_message(msg("end_turn", '{"a":"cut"}', '{"a":"kept"}'))$parsed$a, "kept")
  # the client against a stand-in for the API: fails its schema once, then answers; the second item always fails
  sent <- character()
  reply <- function(req) { t <- req$body$data$messages[[1]]$content[[1]]$text; sent <<- c(sent, t)
    m <- if (t == "bad" || sum(sent == t) == 1) msg("schema_enforcement_failed", '{"a":"half') else msg("end_turn", '{"a":"done"}')
    httr2::response(200, headers = list(`content-type` = "application/json"), body = charToRaw(as.character(jsonlite::toJSON(m, auto_unbox = TRUE)))) }
  dir <- tempfile("cache"); mode <- PRECEDENT$llm_mode; cache <- PRECEDENT$cache_dir; key <- Sys.getenv("ANTHROPIC_API_KEY", NA)
  PRECEDENT$llm_mode <<- "live"; PRECEDENT$cache_dir <<- dir; Sys.setenv(ANTHROPIC_API_KEY = "test"); old <- options(httr2_mock = reply)
  on.exit({ options(old); PRECEDENT$llm_mode <<- mode; PRECEDENT$cache_dir <<- cache; if (is.na(key)) Sys.unsetenv("ANTHROPIC_API_KEY") else Sys.setenv(ANTHROPIC_API_KEY = key); unlink(dir, recursive = TRUE) })
  it <- function(t) list(body = claude_body("s", list(list(text = t)), js_obj(list(a = js_str())), 4000, "claude-opus-5-6", "medium"), read = 1L)
  out <- claude_run("test", list(it("good"), it("bad")))
  expect_true(out[[1]]$ok); expect_equal(out[[1]]$parsed$a, "done")
  expect_false(out[[2]]$ok); expect_equal(out[[2]]$error, "schema_enforcement_failed")
  expect_equal(as.vector(table(sent)[c("good", "bad")]), c(2, 2))   # one resend each, no more
  expect_length(list.files(dir, pattern = "json$", recursive = TRUE), 1)   # a failed answer is not cached
})

test_that("cost estimates follow the measured calls", {
  tested <- PRECEDENT$tested_agents; newer <- agents_all("claude-opus-5-6")
  # read live on 2026-12-22 with draft 3.4: NCT08000330 (2,374 words) for $0.0580 on the tested models and $0.3136 on
  # Opus 5.6; the example plan (142 words) for $0.1220 on Opus 5.5, and its whole dossier for $1.244
  expect_equal(plan_read_cost(2374, tested), 0.0580, tolerance = 0.1); expect_equal(plan_read_cost(2374, newer), 0.3136, tolerance = 0.1)
  expect_equal(plan_read_cost(142), 0.1220, tolerance = 0.15); expect_equal(dossier_total_cost(20, 1, words = 142), 1.244, tolerance = 0.03)
  expect_equal(dossier_total_cost(20, 1, tested, 142), 1.05, tolerance = 0.05)
  expect_gt(dossier_total_cost(20, 1), dossier_total_cost(20, 1, tested))
  # a step on its tested model costs its measured mean, whatever the rest of the choice; another model is worked out from its prices
  expect_equal(call_cost("matcher"), PRECEDENT$cost_per_call[["matcher"]])
  expect_gt(call_cost("advisor"), PRECEDENT$cost_per_call[["advisor"]]); expect_equal(call_cost("advisor", tested), PRECEDENT$cost_per_call[["advisor"]])
})
