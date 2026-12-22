# The walkthrough's invented example (proposal/workflow_demo/index.html):
# eight shown candidates plus the rest of the class (W = 2.8, S = 0.5),
# m = 6, p0 = 0.17, 80% interval. The walkthrough reports 22.4%, 8% to 40%.
S5 <- function(a) rep(a, 5)
cands <- list(
  list(id = "C-03", r = list(ind = S5("same"), line = S5("same"), bio = S5("same"), elig = S5("same")), comp = "masked", ph = "PHASE3", c = 8, sp = "industry", N = 450, k = 150, reg = c("NA", "EU", "EA", "LA"), st = 2019, y = 0),
  list(id = "C-07", r = list(ind = S5("same"), line = S5("same"), bio = S5("same"), elig = c("adjacent", "adjacent", "same", "adjacent", "different")), comp = "open", ph = "PHASE3", c = 10, sp = "industry", N = 380, k = 64, reg = c("NA", "EU", "EA"), st = 2020, y = 1, reason = "eligible_pool"),
  list(id = "C-12", r = list(ind = S5("same"), line = c("adjacent", "adjacent", "adjacent", "adjacent", "same"), bio = S5("same"), elig = S5("same")), comp = "open", ph = "PHASE3", c = 12, sp = "industry", N = 600, k = 210, reg = c("NA", "EU", "EA", "OC"), st = 2018, y = 0),
  list(id = "C-18", r = list(ind = S5("same"), line = S5("same"), bio = S5("adjacent"), elig = S5("adjacent")), comp = "open", ph = "PHASE3", c = 6, sp = "industry", N = 300, k = 45, reg = c("EA"), st = 2021, y = 1, reason = "eligible_pool"),
  list(id = "C-21", r = list(ind = S5("same"), line = S5("same"), bio = S5("same"), elig = c("same", "same", "adjacent", "same", "same")), comp = "open", ph = "PHASE2|PHASE3", c = 15, sp = "other", N = 250, k = 30, reg = c("EU"), st = 2017, y = 1, reason = "site_operational"),
  list(id = "C-26", r = list(ind = S5("adjacent"), line = S5("same"), bio = S5("same"), elig = S5("adjacent")), comp = "open", ph = "PHASE3", c = 9, sp = "industry", N = 520, k = 180, reg = c("NA", "EU", "EA"), st = 2016, y = 0),
  list(id = "C-29", r = list(ind = S5("same"), line = S5("same"), bio = S5("same"), elig = S5("adjacent")), comp = "open", ph = "PHASE3", c = 11, sp = "industry", N = 400, k = 90, reg = c("NA", "EU", "EA"), st = 2020, y = 0),
  list(id = "C-34", r = list(ind = S5("same"), line = S5("adjacent"), bio = S5("different"), elig = S5("same")), comp = "masked", ph = "PHASE3", c = 5, sp = "industry", N = 700, k = 250, reg = c("NA", "EU", "EA", "LA"), st = 2015, y = 0),
  list(id = "C-41", r = list(ind = S5("same"), line = S5("same"), bio = S5("same"), elig = c("different", "different", "different", "different", "adjacent")), comp = "open", ph = "PHASE3", c = 13, sp = "industry", N = 350, k = 55, reg = c("NA"), st = 2022, y = 1, reason = "no_detail")
)
plan <- list(comp = "open", ph = "PHASE3", c = 14, sp = "industry", N = 420, k = 70, reg = c("NA", "EU", "EA"), st = 2027)
theta_wt <- THETA[c("ind", "line", "bio", "elig", "comp", "phase", "compet", "spon", "N", "sites", "geo", "era")]

walk_D <- function(read = NULL) {
  do.call(rbind, lapply(cands, function(c) {
    lv <- function(a) if (is.null(read)) stats::median(LEVELS[c$r[[a]]]) else unname(LEVELS[c$r[[a]][read]])
    data.frame(ind = lv("ind"), line = lv("line"), bio = lv("bio"), elig = lv("elig"),
               comp = comp_dist("x", c$comp == "masked", "x", plan$comp == "masked"),
               phase = phase_dist(c$ph, plan$ph),
               compet = log_dist(1 + c$c, 1 + plan$c),
               spon = as.numeric(c$sp != plan$sp),
               N = log_dist(c$N, plan$N), sites = log_dist(1 + c$k, 1 + plan$k),
               geo = geo_dist(list(c$reg), plan$reg),
               era = min(abs(c$st - plan$st) / 10, 1))
  }))
}
y <- vapply(cands, `[[`, 0, "y")

test_that("pooling reproduces the walkthrough forecast and interval", {
  w <- candidate_weights(walk_D(), theta_wt, drop = character(0))
  f <- pool_forecast(c(w, 2.8), c(y, 0.5 / 2.8), p0 = 0.17, m = 6)
  expect_equal(round(f$p, 3), 0.224)
  expect_equal(round(f$lo, 2), 0.08)
  expect_equal(round(f$hi, 2), 0.40)
  expect_equal(f$W, sum(w) + 2.8)
  expect_true(f$lambda > 0 && f$lambda < 1)
})

test_that("the split by reason adds up to the forecast", {
  w <- candidate_weights(walk_D(), theta_wt, drop = character(0))
  sub <- vapply(cands, function(c) c$reason %||% "none", "")
  SH <- list(eligible_pool = 0.40, competition = 0.15, site_operational = 0.25, no_detail = 0.20)
  # The rest of the class has W = 2.8 and S = 0.5, split 0.2/0.1/0.1/0.1.
  rest_w <- c(0.2, 0.1, 0.1, 0.1) / (0.5 / 2.8)
  ww <- c(w, rest_w); yy <- c(y, rep(0.5 / 2.8, 4)); ss <- c(sub, names(SUBREASONS))
  parts <- split_by_reason(ww, yy, ss, p0 = 0.17, m = 6, SH = SH)
  f <- pool_forecast(ww, yy, p0 = 0.17, m = 6)
  expect_equal(sum(parts), f$p, tolerance = 1e-12)
})

test_that("estimator reduces to the base rate with no similar trials", {
  f <- pool_forecast(numeric(0), numeric(0), p0 = 0.2, m = 10)
  expect_equal(f$p, 0.2)
  expect_true(f$abstain)
})

test_that("weights: exact match counts as one trial and a cluster is down-weighted", {
  D <- data.frame(ind = c(0, 0, 0), line = c(0, 0, 1))
  w <- candidate_weights(D, c(ind = log(4), line = log(4)), cluster = c("a", "a", NA), drop = character(0))
  expect_equal(w, c(1 / sqrt(2), 1 / sqrt(2), 0.25))
  w2 <- candidate_weights(data.frame(ind = NA_real_), c(ind = log(4)), drop = character(0))
  expect_equal(w2, exp(-0.5 * log(4)))
})

test_that("empirical-Bayes strength is large when groups differ only by noise", {
  set.seed(1)
  n <- rep(200, 40); f <- rbinom(40, n, 0.2)
  fit <- eb_strength(f, n, 0.2)
  expect_true(fit$m > 200)
  f2 <- rbinom(40, n, rbeta(40, 2, 8))
  fit2 <- eb_strength(f2, n, 0.2)
  expect_true(fit2$m < 30)
})

test_that("quote check is verbatim up to spacing and case", {
  src <- "Patients with untreated  brain metastases are excluded."
  expect_true(quote_in_source("untreated brain metastases", src))
  expect_true(quote_in_source("Untreated Brain Metastases", src))
  expect_false(quote_in_source("untreated metastases", src))
  expect_false(quote_in_source("", src))
})

test_that("keyword rule labels common stop reasons", {
  k <- kw_label(c("Low accrual", "Strategic decision by Sponsor; not due to safety reasons", NA,
                  "Insufficient number of eligible patients", "Futility at interim analysis"))
  expect_equal(k$category, c("recruitment", "business_strategic", "no_usable_reason", "recruitment", "efficacy_futility"))
  expect_equal(k$subreason[4], "eligible_pool")
})

test_that("a stop is dated by its primary completion date, capped at the last update", {
  d <- function(x) as.Date(x)
  tr <- data.frame(nct = paste0("T", 1:5), status = c("TERMINATED", "TERMINATED", "WITHDRAWN", "COMPLETED", "TERMINATED"),
                   start_date = d(rep("2017-03-09", 5)),
                   pcd_date = d(c("2020-10-08", NA, "2023-03-01", "2019-01-01", NA)),
                   cd_date = d(c("2021-04-01", "2020-06-01", "2028-03-01", "2019-06-01", NA)),
                   last_update_date = d(c("2021-05-01", "2020-07-01", "2022-01-10", "2019-07-01", "2020-02-01")),
                   category = c("recruitment", "recruitment", "recruitment", NA, "no_usable_reason"), stringsAsFactors = FALSE)
  s <- stop_date_of(tr)
  expect_equal(s, d(c("2020-10-08", "2020-06-01", "2022-01-10", NA, "2020-02-01")))   # pcd; cd; capped; not stopped; last update
  o <- stop_outcomes(tr, h = 4)
  expect_equal(o$stopped_in_window, c(TRUE, TRUE, FALSE, FALSE, TRUE))   # T3 stops in 2022, after the window end of 2021-03-09
  expect_equal(o$y_recruit, c(1, 1, 0, 0, 0))
  expect_equal(o$y_missing, c(FALSE, FALSE, FALSE, FALSE, TRUE))
})
