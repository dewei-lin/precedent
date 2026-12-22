# The online search (R/search.R), tested without a connection: `ctgov_perform` is replaced by a small registry
# held in memory that reads the queries the code builds and answers them as ClinicalTrials.gov does.
study <- function(nct, cond, id, title = paste("A drug in", cond), anc = "D009369", status = "COMPLETED", why = NULL, start = "2015-03",
                  pcd = "2017-05-10", posted = "2015-02-10", sponsor = "Acme Oncology", class = "INDUSTRY", places = "United States", arms = "EXPERIMENTAL")
  list(protocolSection = list(
         identificationModule = list(nctId = nct, briefTitle = title, officialTitle = paste("A phase II study:", title)),
         statusModule = list(overallStatus = status, whyStopped = why, startDateStruct = list(date = start), primaryCompletionDateStruct = list(date = pcd),
                             completionDateStruct = list(date = "2018-01"), studyFirstPostDateStruct = list(date = posted), lastUpdatePostDateStruct = list(date = "2019-02-03")),
         sponsorCollaboratorsModule = list(leadSponsor = list(name = sponsor, class = class)),
         conditionsModule = list(conditions = as.list(cond)),
         designModule = list(phases = list("PHASE2"), designInfo = list(primaryPurpose = "TREATMENT", maskingInfo = list(masking = "NONE")), enrollmentInfo = list(count = 40L, type = "ACTUAL")),
         armsInterventionsModule = list(armGroups = lapply(arms, function(a) list(type = a))),
         eligibilityModule = list(minimumAge = "18 Years"),
         contactsLocationsModule = list(locations = lapply(places, function(p) list(country = p)))),
       derivedSection = list(conditionBrowseModule = list(meshes = list(list(id = id, term = cond)), ancestors = lapply(anc, function(a) list(id = a, term = if (a == "D009369") "Neoplasms" else "Sarcoma")))))
BONE <- c("D009369", "D012509")
REGISTRY <- list(
  study("NCT00000001", "Osteosarcoma", "D012516", anc = BONE, sponsor = "M.D. Anderson Cancer Center", class = "OTHER", places = c("United States", "Canada", "United States")),
  study("NCT00000002", "Osteosarcoma", "D012516", anc = BONE, status = "TERMINATED", why = "Slow accrual", start = "2016-01", pcd = "2017-01", posted = "2016-01-05", sponsor = "M.D. Anderson Cancer Center", class = "OTHER"),
  study("NCT00000003", "Osteosarcoma", "D012516", anc = BONE, places = "China", arms = c("EXPERIMENTAL", "ACTIVE_COMPARATOR"), posted = "2014-06-01"),
  study("NCT00000004", "Osteosarcoma", "D012516", anc = BONE, start = "2020-06", posted = "2020-05-01", sponsor = "Children's Study Group for Rare Bone Tumours North"),
  study("NCT00000005", "Leiomyoma", "D007889", title = "A drug for uterine fibroids"),
  study("NCT00000006", "Breast Neoplasms", "D001943", posted = "2011-03-09", start = "2011-04", pcd = "2013-01"),
  study("NCT00000007", "Breast Neoplasms", "D001943", sponsor = "Children's Study Group for Rare Bone Tumours South"),
  study("NCT00000008", "Sarcoma", "D012509", sponsor = "MD Anderson"))
.all <- function(s, f) vapply(REGISTRY, f, TRUE, s)
calls <- character(0)
answer <- function(reqs) lapply(reqs, function(r) {
  calls <<- c(calls, r$url)
  if (grepl("/version", r$url)) return(list(dataTimestamp = "2026-12-21T09:00:05"))
  q <- httr2::url_parse(r$url)$query; keep <- rep(TRUE, length(REGISTRY)); flt <- .s(q$filter.advanced)
  b <- function(s) s$derivedSection$conditionBrowseModule; ids <- function(x) vapply(x, `[[`, "", "id")
  grab <- function(rx, x) regmatches(x, gregexpr(rx, x, perl = TRUE))[[1]]
  id <- grab("(?<=AREA\\[ConditionMeshId\\])D[0-9]+", flt)
  if (length(id)) keep <- keep & vapply(REGISTRY, function(s) id %in% ids(b(s)$meshes) || (grepl("ConditionAncestorId", flt) && id %in% ids(b(s)$ancestors)), TRUE)
  sponsor <- tolower(vapply(REGISTRY, function(s) s$protocolSection$sponsorCollaboratorsModule$leadSponsor$name, ""))
  sp <- tolower(grab("(?<=AREA\\[LeadSponsorName\\]\")[^\"]+", flt))
  if (length(sp)) keep <- keep & vapply(sponsor, function(x) any(vapply(sp, grepl, TRUE, x = x, fixed = TRUE)), TRUE)
  if (!is.null(q$query.lead)) keep <- keep & vapply(sponsor, function(x) any(vapply(tolower(grab("(?<=\")[^\" ]+(?=\")", q$query.lead)), grepl, TRUE, x = x, fixed = TRUE)), TRUE)
  phrase <- grab("(?<=^\")[^\"]+", .s(q$query.cond)); words <- sub("^\\(([^)]*)\\) AND .*$", "\\1", .s(q$query.cond))
  text <- vapply(REGISTRY, function(s) tolower(paste(b(s)$meshes[[1]]$term, s$protocolSection$identificationModule$briefTitle)), "")
  if (length(phrase)) keep <- keep & grepl(tolower(phrase), text, fixed = TRUE)
  else if (!identical(words, .s(q$query.cond))) keep <- keep & vapply(text, function(x) all(vapply(strsplit(tolower(words), " +")[[1]], grepl, TRUE, x = x, fixed = TRUE)), TRUE)
  if (!is.null(q$filter.ids)) keep <- vapply(REGISTRY, function(s) s$protocolSection$identificationModule$nctId, "") %in% strsplit(q$filter.ids, ",")[[1]]
  list(studies = utils::head(REGISTRY[keep], as.integer(q$pageSize)), totalCount = sum(keep))
})
# Runs `code` with the registry above in place of ClinicalTrials.gov, or with a function that fails, and an empty memory.
with_registry <- function(code, perform = answer) {
  forget <- function() rm(list = ls(.SEARCH), envir = .SEARCH)
  real <- ctgov_perform; forget(); calls <<- character(0)
  on.exit({ assign("ctgov_perform", real, envir = globalenv()); forget() })
  assign("ctgov_perform", perform, envir = globalenv())
  force(code)
}
no_connection <- function(reqs) stop(ctgov_problem(simpleError("Failed to perform HTTP request")), call. = FALSE)

test_that("a search result reads as the record parser reads it, and trials without a cancer are left out", {
  tb <- trial_table(REGISTRY); tr <- tb$trials
  expect_identical(tr$nct, sprintf("NCT%08d", c(1:4, 6:8)))   # uterine fibroids are no cancer
  full <- do.call(rbind, lapply(REGISTRY, function(s) parse_struct_study(s)$row)); full <- full[match(tr$nct, full$nct), ]
  for (k in setdiff(intersect(names(tr), names(full)), "sponsor_prior_n")) expect_identical(tr[[k]], full[[k]], info = k)
  expect_identical(tr$comparator[3], "active"); expect_identical(tr$china_only, tr$nct == "NCT00000003")
  expect_identical(tr$kw_category[2], "recruitment"); expect_setequal(tb$mesh$nct, tr$nct)
})

test_that("a search that finds nothing gives an empty table with the same columns", {
  none <- trial_table(list())
  expect_equal(nrow(none$trials), 0); expect_identical(names(none$trials), names(trial_table(REGISTRY)$trials)); expect_equal(nrow(none$mesh), 0)
  expect_length(sponsor_type(character(0), character(0)), 0)
  with_registry(expect_identical(names(search_sponsors(NA)), names(search_sponsors("MD Anderson"))))
})

test_that("every search names the phase, and a group search its group", {
  for (d in c(FALSE, TRUE)) { f <- group_filter("D012516", d); expect_length(f, 1); expect_match(f, "AREA[Phase]PHASE2", fixed = TRUE); expect_match(f, "AREA[ConditionMeshId]D012516", fixed = TRUE)
    expect_identical(grepl("ConditionAncestorId", f), !d) }
  expect_match(SEARCH_PHASE2, "NOT AREA[Phase](PHASE1 OR PHASE3)", fixed = TRUE)
})

test_that("condition groups: the closest term first, broader terms after it, and none for a word the registry does not have", {
  with_registry({
    g <- find_groups(c("osteosarcoma", "Sarcoma"))
    expect_identical(g$term[1], "Osteosarcoma"); expect_equal(g$n_trials[1], 4); expect_true("D012509" %in% g$mesh_id)
    expect_equal(g$n_trials[g$mesh_id == "D012509"], 5)   # with the trials of narrower terms
    expect_equal(nrow(find_groups("qxzzv")), 0); expect_equal(nrow(find_groups(c("NOT_STATED", NA, ""))), 0)
    expect_identical(names(find_groups("qxzzv")), names(g))
  })
  expect_error(with_registry(find_groups("osteosarcoma"), no_connection), "could not be reached")
})

test_that("a likeness of names is not enough: the trials found must carry the term", {
  held <- REGISTRY; on.exit(REGISTRY <<- held)
  stromal <- function(i, t, id) study(sprintf("NCT1%07d", i), t, id, title = "A drug in GIST, a stromal tumour of the bowel")
  REGISTRY <<- c(lapply(1:19, stromal, "Gastrointestinal Stromal Tumors", "D046152"), list(stromal(20, "Stromal Tumor Bowell", "D000001")))
  with_registry({
    expect_identical(find_groups("GIST")$term[1], "Gastrointestinal Stromal Tumors")   # an abbreviation: the commonest term of the trials found
    expect_identical(find_groups("stromal tumour of the bowel")$term[1], "Gastrointestinal Stromal Tumors")   # one trial in twenty carries the likelier name
    expect_identical(find_groups("stromal tumor bowell")$term[1], "Stromal Tumor Bowell")   # the exact name needs no support
  })
})

test_that("words for any cancer mean Neoplasms", {
  for (w in c("Solid tumors", "advanced solid tumor", "locally advanced or metastatic cancer", "malignancies", "Neoplasms")) expect_match(w, ANY_CANCER_RX, ignore.case = TRUE)
  for (w in c("breast cancer", "solid pseudopapillary tumor", "Carcinoid Tumor")) expect_no_match(w, ANY_CANCER_RX, ignore.case = TRUE)
  with_registry(expect_identical(find_groups(c("Solid tumours", "Neoplasms"))$term[1], "Neoplasms"))
})

test_that("a very broad term is searched under the term itself", {
  max0 <- SEARCH_MAX; on.exit(assign("SEARCH_MAX", max0, envir = globalenv())); assign("SEARCH_MAX", 4, envir = globalenv())
  with_registry({
    g <- find_groups("Sarcoma"); s <- g[g$mesh_id == "D012509", ]
    expect_true(s$direct); expect_equal(s$n_trials, 1)
    reg <- search_group("D012509"); expect_true(reg$search$term_itself_only); expect_identical(reg$trials$nct, "NCT00000008")
  })
})

test_that("a group is fetched once, with outcomes, word weights and the search behind it", {
  with_registry({
    find_groups("osteosarcoma"); reg <- search_group("D012516"); n <- length(calls)
    expect_setequal(group_ncts(reg, "D012516"), sprintf("NCT%08d", 1:4)); expect_equal(reg$as_of, as.Date("2026-12-21"))
    expect_identical(reg$search[c("term", "found", "in_scope", "term_itself_only")], list(term = "Osteosarcoma", found = 4L, in_scope = 4L, term_itself_only = FALSE))
    expect_equal(reg$trials$y[1:2], c(0, 1)); expect_true(all(is.finite(reg$idf))); expect_true("osteosarcoma" %in% names(reg$idf))
    expect_equal(nrow(sponsor_ref(reg)), 0)   # sponsors are looked up later
    expect_identical(search_group("D012516"), reg); expect_length(calls, n)
    .SEARCH$since <- Sys.time() - 13 * 3600; search_group("D012516"); expect_gt(length(calls), n)   # after 12 hours it is fetched again
    expect_error(search_group("D999999"), "no phase II cancer trial")
  })
})

test_that("rare words weigh more, and the sample stands in for the rest of the registry", {
  w <- word_rarity(list(c("bone", "drug"), c("bone", "drug"), "drug"), list("drug", "skin", "skin"), n_all = 30)
  expect_true(w[["bone"]] > w[["drug"]]); expect_true(w[["drug"]] > 0)
  held <- rank_idf(data.frame(conditions = c("bone", "bone skin"), title = "", official_title = ""))   # a registry held in full needs no sample
  k <- c("bone", "skin"); expect_equal(as.numeric(word_rarity(list("bone", c("bone", "skin")))[k]), as.numeric(held[k])); expect_true(held[["skin"]] > held[["bone"]])
})

test_that("sponsor names are found word by word, and trials are counted for the exact name", {
  with_registry({
    d <- search_sponsor_names("MD Anderson"); expect_true(all(c("M.D. Anderson Cancer Center", "MD Anderson") %in% d$sponsor))
    expect_equal(nrow(search_sponsor_names("University Hospital")), 0); expect_equal(nrow(search_sponsor_names("")), 0)
    n <- length(calls); expect_length(pick_sponsor(NA, NULL)$matches, 0); expect_length(calls, n)   # no sponsor named: no search
    s <- search_sponsors(c("M.D. Anderson Cancer Center", "Example University Cancer Center"))
    expect_setequal(s$nct, c("NCT00000001", "NCT00000002")); expect_false(any(s$y_missing))
    north <- search_sponsors("Children's Study Group for Rare Bone Tumours North")   # the search sends six words, which South shares
    expect_identical(north$nct, "NCT00000004"); expect_false(any(grepl("Tumours", utils::tail(calls, 1))))
    expect_equal(nrow(search_sponsors("Example University Cancer Center")), 0)
  })
  expect_match(sponsor_picker_body("MSKCC", sponsor_shortlist("MSKCC", search_sponsor_names("")))$messages[[1]]$content[[1]]$text, "no registry name shares a word with it")
})

test_that("an abbreviation that the registry does not have is expanded by the model and searched again", {
  real <- claude_run; on.exit(assign("claude_run", real, envir = globalenv()))
  assign("claude_run", function(agent, items, ...) list(list(ok = TRUE, parsed = if (grepl("plan: MDACC", items[[1]]$body$messages[[1]]$content[[1]]$text))
    list(matches = list(), related = list(), expanded_name = "M.D. Anderson Cancer Center", reason = "An abbreviation.") else
    list(matches = list(1L), related = list(), expanded_name = "", reason = "The same centre."))), envir = globalenv())
  with_registry({ p <- pick_sponsor("MDACC", NULL)
    expect_identical(p$matches, "M.D. Anderson Cancer Center"); expect_identical(p$reason, "Read as \"M.D. Anderson Cancer Center\". The same centre.") })
})

test_that("the trials read get every dossier field and their sponsors' earlier trials; a failed look-up leaves the counts missing", {
  prof <- list(indication = list(value = "Osteosarcoma"), sponsor_name = list(value = "NOT_STATED"), mesh_term = "Osteosarcoma")
  for (f in setdiff(ENTRY_FIELDS_V3, names(prof))) prof[[f]] <- list(value = "NOT_STATED", status = "not_stated")
  prof$countries$values <- list("NOT_STATED"); prof$eligibility <- list(items = list())
  with_registry({
    reg <- search_group("D012516"); plan <- plan_from_profile(prof, reg, "D012516"); rc0 <- retrieve_candidates(reg, plan, 10, prof); rc <- complete_candidates(rc0, plan, reg)
    expect_identical(rc$cand$nct, rc0$cand$nct); expect_true(all(c("min_age", "n_arms", "collaborators") %in% names(rc$cand))); expect_true(all(rc$cand$min_age == 18))
    k <- match(c("NCT00000001", "NCT00000002"), rc$cand$nct)
    expect_equal(rc$cand$sponsor_prior_n[k], c(1, 1)); expect_equal(rc$cand$sponsor_prior_closed[k], c(0, 0)); expect_equal(nrow(rc$D), nrow(rc$cand))
    held <- reg; held$sponsors <- NULL; expect_identical(complete_candidates(rc0, plan, held), rc0)   # a registry held in full has the fields already
    .SEARCH$sponsors <- list()
    assign("ctgov_perform", function(reqs) if (grepl("LeadSponsorName%5D", reqs[[1]]$url)) no_connection() else answer(reqs), envir = globalenv())
    lost <- complete_candidates(rc0, plan, reg); expect_true(all(is.na(lost$cand$sponsor_prior_n) & is.na(lost$cand$sponsor_prior_closed))); expect_true(all(lost$cand$min_age == 18))
  })
})

test_that("a sponsor outside the trials looked up has no record, not an empty one", {
  ref <- apply_labels(c(trial_table(REGISTRY), list(meta = c(data_timestamp = "2026-12-21"))), NULL)$trials
  tk <- sponsor_track(c("m d anderson cancer center", "nobody", NA), as.Date(rep("2026-01-01", 3)), ref)
  expect_equal(tk$closed, c(2, NA, NA)); expect_equal(tk$failed, c(1, NA, NA))
})

test_that("a failed search is told in plain words", {
  http <- function(code) structure(class = c(paste0("httr2_http_", code), "httr2_http", "error", "condition"), list(message = "", call = NULL, status = code))
  expect_match(ctgov_problem(http(429)), "Wait a minute"); expect_match(ctgov_problem(http(503)), "HTTP 503"); expect_match(ctgov_problem(simpleError("x")), "internet connection")
})

test_that("the background rates cover the start years, and a group's rate is shrunk toward them", {
  b <- BACKGROUND; expect_length(b$n, length(b$year)); expect_length(b$f, length(b$year)); expect_true(all(b$f <= b$n)); expect_equal(sum(unlist(b$SH)), 1, tolerance = 1e-9)
  expect_setequal(names(b$SH), names(SUBREASONS))
  reg <- apply_labels(c(trial_table(REGISTRY[1:4]), list(meta = c(data_timestamp = "2026-12-21"))), NULL)
  reg$mesh <- rbind(reg$mesh, transform(reg$mesh, mesh_id = "G", kind = "group"))
  all <- base_rates(reg, "G"); era <- base_rates(reg, "G", c(from = 2016L, to = 2022L)); i <- b$year >= 2016
  expect_equal(all$p3, sum(b$f) / sum(b$n)); expect_equal(era$p3, sum(b$f[i]) / sum(b$n[i]))
  expect_equal(c(all$n1, all$f1), c(3, 1)); expect_equal(era$n1, 2)   # the trial with every site in China enters no rate
  expect_true(all$p0 > all$p3 && all$p0 < 1 / 3); expect_identical(all$SH, b$SH)   # under three failures: the background's shares
  expect_equal(base_rates(reg, "G", c(from = 2023L, to = 2024L))$p3, b$f[33] / b$n[33])
})
