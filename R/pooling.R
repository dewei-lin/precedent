# Pooling similar trials. No model is fitted to outcomes: the attribute
# weights are fixed and the prior strengths come from registry counts.

log_dist <- function(a, b) {
  out <- pmin(abs(log(a / b)) / log(4), 1)
  out[is.na(out) | !is.finite(out)] <- NA
  out
}

# Comparator and masking: 0 same; 1 open against masked; 0.5 same masking, other comparator.
comp_dist <- function(comp_a, masked_a, comp_b, masked_b) {
  ifelse(is.na(comp_a) | is.na(comp_b) | is.na(masked_a) | is.na(masked_b), NA,
         ifelse(masked_a != masked_b, 1, ifelse(comp_a == comp_b, 0, 0.5)))
}

# Phase on a half-step scale: I/II 1.5, II 2, II/III 2.5, III 3; distance capped at 1.
phase_dist <- function(a, b) {
  ph <- function(x) { x <- gsub("_", "|", x)
    ifelse(x == "PHASE3", 3, ifelse(x == "PHASE2|PHASE3", 2.5, ifelse(x == "PHASE2", 2, ifelse(x == "PHASE1|PHASE2", 1.5, NA)))) }
  pmin(abs(ph(a) - ph(b)), 1)
}

geo_dist <- function(regs, plan_regs) {
  vapply(regs, function(r) {
    if (!length(r) || !length(plan_regs)) return(NA_real_)
    1 - length(intersect(r, plan_regs)) / length(union(r, plan_regs))
  }, numeric(1))
}

era_dist <- function(start, plan_start) pmin(abs(years_between(start, plan_start)) / 10, 1)

# Distances on the attributes code computes. `cand` holds registry rows plus
# `compet` (trials of the plan's condition group open at the candidate's start);
# `plan` is the structured plan.
code_distances <- function(cand, plan) {
  d <- data.frame(
    comp = comp_dist(cand$comparator, cand$masked, plan$comparator, plan$masked),
    phase = phase_dist(cand$phase, plan$phase),
    compet = log_dist(1 + cand$compet, 1 + plan$compet),
    spon = { pt <- plan$sponsor_type %||% sponsor_type(plan$sponsor_class, plan$sponsor_name)
             ct <- cand$sponsor_type %||% sponsor_type(cand$sponsor_class, cand$sponsor)
             if (is.na(pt)) NA else as.numeric(!(ct %in% pt)) },
    N = log_dist(ifelse(cand$enroll_type %in% "ESTIMATED", cand$enroll_n, NA), plan$enrollment),
    sites = log_dist(1 + cand$n_sites, 1 + plan$sites),
    geo = geo_dist(lapply(cand$regions, split_bar), plan$regions),
    era = era_dist(cand$start_date, plan$start),
    spsize = log_dist(1 + cand$sponsor_prior_n, 1 + plan$sponsor_prior_n)
  )
  d
}

# Weight of each candidate: w_i = kappa_i * exp(-sum_k theta_k d_ik), with
# kappa_i = n_g^(-1/2) for candidates of the same sponsor and intervention.
# Missing distances take the midpoint 0.5; attributes in `drop` are left out.
candidate_weights <- function(D, theta = THETA, cluster = NULL, drop = PRECEDENT$drop_attrs) {
  attrs <- setdiff(intersect(names(theta), names(D)), drop)
  M <- as.matrix(D[, attrs, drop = FALSE])
  M[is.na(M)] <- 0.5
  s <- as.vector(M %*% theta[attrs])
  kappa <- if (is.null(cluster)) 1 else {
    cl <- ifelse(is.na(cluster), paste0("solo", seq_along(cluster)), cluster)
    1 / sqrt(as.numeric(table(cl)[cl]))
  }
  kappa * exp(-s)
}

# Reference-class estimator: beta prior (mean p0, strength m) and each
# candidate's Bernoulli likelihood raised to the power w_i.
pool_forecast <- function(w, y, p0, m, interval = PRECEDENT$interval, abstain_W = PRECEDENT$abstain_W) {
  W <- sum(w); S <- sum(w * y)
  a <- m * p0 + S; b <- m * (1 - p0) + W - S
  tail <- (1 - interval) / 2
  list(p = a / (a + b), lo = stats::qbeta(tail, a, b), hi = stats::qbeta(1 - tail, a, b),
       a = a, b = b, W = W, S = S,
       n_eff = if (W > 0) W^2 / sum(w^2) else 0,
       lambda = W / (m + W), ybar_w = if (W > 0) S / W else NA_real_,
       p0 = p0, m = m, abstain = W < abstain_W)
}

# Split of the forecast by reason. The prior part is split by the sub-reason
# shares SH of the base-rate group, the similar-trial part by each failed
# trial's own sub-reason; the parts add up to the forecast.
split_by_reason <- function(w, y, subreason, p0, m, SH) {
  W <- sum(w)
  Sr <- vapply(names(SUBREASONS), function(r) sum((w * y)[subreason %in% r]), numeric(1))
  vapply(names(SUBREASONS), function(r) (m * p0 * SH[[r]] + Sr[[r]]) / (m + W), numeric(1))
}

# ---- base-rate hierarchy and prior strengths --------------------------------

# Beta-binomial marginal log likelihood of group counts with common mean p and
# strength m (the binomial coefficients do not depend on m and are left out).
bb_loglik <- function(m, f, n, p) {
  a <- m * p; b <- m * (1 - p)
  sum(lbeta(f + a, n - f + b) - lbeta(a, b))
}

# Empirical-Bayes prior strength over groups; capped where the groups vary no
# more than binomial noise. `p` may be one mean or one mean per group.
eb_strength <- function(f, n, p, lower = 0.5, upper = 5000) {
  ok <- n > 0
  f <- f[ok]; n <- n[ok]; p <- if (length(p) > 1) p[ok] else p
  # A mean of exactly 0 or 1 makes the beta-binomial undefined.
  p <- pmin(pmax(p, 1e-6), 1 - 1e-6)
  if (length(f) < 3) return(list(m = NA_real_, at_bound = NA, groups = length(f)))
  ll <- function(lm) { v <- bb_loglik(exp(lm), f, n, p); if (is.finite(v)) v else -1e300 }
  opt <- stats::optimize(ll, c(log(lower), log(upper)), maximum = TRUE)
  m <- exp(opt$maximum)
  # Values of m whose log likelihood is within 2 of the maximum.
  grid <- exp(seq(log(lower), log(upper), length.out = 200))
  llg <- vapply(log(grid), ll, numeric(1))
  sup <- range(grid[llg >= max(llg, opt$objective) - 2])
  list(m = m, support = sup, at_bound = m > 0.95 * upper || m < 1.05 * lower, groups = length(f))
}

# Background of the pooled forecast: recruitment failures among all phase II cancer trials of ClinicalTrials.gov
# by start year (trials with a closed four-year window and a known outcome, keyword labels), the prior
# strengths, and the shares of the stated reasons. A run searches its own condition group only, so these are
# constants, counted from all 30,818 trials in scope on 18 December 2026; scripts/background_rates.R counts
# them again online. The forecast is shown in the report as background and decides nothing on the dossier.
#   m1  strength with which the condition group's rate is shrunk toward the background rate: beta-binomial fit
#       over the condition groups, start years 2008 to 2022
#   m   strength of the reference-class prior: the same fit over design cells within condition groups
BACKGROUND <- list(as_of = "2026-12-18", year = 1990:2022,
  n = c(8, 11, 9, 25, 32, 53, 109, 127, 231, 284, 356, 383, 475, 584, 724, 786, 898, 895, 850, 816, 776, 816,
        746, 710, 681, 768, 732, 884, 874, 800, 811, 886, 697),
  f = c(0, 0, 0, 0, 1, 0, 12, 3, 8, 6, 11, 9, 10, 11, 30, 47, 53, 75, 88, 81, 63, 82, 76, 78, 58, 83, 68, 89,
        78, 79, 93, 79, 78),
  m1 = 436, m = 208,
  SH = list(eligible_pool = 0.023, competition = 0.032, site_operational = 0.034, no_detail = 0.911))

# Base rate of the plan's condition group, shrunk toward the rate of all phase II cancer trials, both among
# trials that started in the precedent era. Stops without a usable reason have a missing outcome and are left out.
base_rates <- function(reg, group_id, start_years = NULL) {
  b <- BACKGROUND
  k <- if (is.null(start_years)) rep(TRUE, length(b$year)) else b$year >= start_years[["from"]] & b$year <= start_years[["to"]]
  if (!any(k)) k <- b$year == max(b$year)   # an era after the counted years
  n3 <- sum(b$n[k]); f3 <- sum(b$f[k]); p3 <- f3 / n3
  tr <- reg$trials[reg$trials$at_risk & !is.na(reg$trials$y) & in_start_years(reg$trials$start_date, start_years) &
                   reg$trials$nct %in% group_ncts(reg, group_id), ]
  n1 <- nrow(tr); f1 <- sum(tr$y)
  list(p3 = p3, n3 = n3, f3 = f3, p0 = (f1 + b$m1 * p3) / (n1 + b$m1), n1 = n1, f1 = f1, m1 = b$m1,
       m = if (is.na(PRECEDENT$m_fixed)) b$m else PRECEDENT$m_fixed,
       SH = if (f1 < 3) b$SH else subreason_shares(tr[tr$y > 0, ]), group_id = group_id, background_as_of = b$as_of)
}

# The same from a registry held in full, with the therapeutic area between the group and all trials and every
# strength estimated from the registry itself: the first draft's forecast (run_forecast, R/forecast.R).
registry_base_rates <- function(reg, group_id, area, start_years = NULL) {
  # Stops without a usable reason have a missing outcome and are left out. Every level (registry,
  # area, group) uses the precedent era, so the rates the precedents shrink toward are of the same years.
  tr <- reg$trials[reg$trials$at_risk & !is.na(reg$trials$y) & in_start_years(reg$trials$start_date, start_years), ]
  in_group <- tr$nct %in% group_ncts(reg, group_id)

  n3 <- nrow(tr); f3 <- sum(tr$y); p3 <- f3 / n3

  by_area <- aggregate(y ~ area, data = tr, FUN = function(v) c(f = sum(v), n = length(v)))
  af <- by_area$y[, "f"]; an <- by_area$y[, "n"]
  m2 <- eb_strength(af, an, p3)
  ia <- match(area, by_area$area)
  f2 <- if (is.na(ia)) 0 else af[ia]; n2 <- if (is.na(ia)) 0 else an[ia]
  m2v <- if (is.na(m2$m)) 20 else m2$m
  p2 <- (f2 + m2v * p3) / (n2 + m2v)

  # Condition groups within the area: each trial's first MeSH descriptor.
  first_mesh <- reg$mesh[reg$mesh$kind == "mesh", ]
  first_mesh <- first_mesh[!duplicated(first_mesh$nct), ]
  ta <- tr[tr$area == area, ]
  ta$g <- first_mesh$mesh_id[match(ta$nct, first_mesh$nct)]
  ta <- ta[!is.na(ta$g), ]
  if (nrow(ta)) {
    bg <- aggregate(y ~ g, data = ta, FUN = function(v) c(f = sum(v), n = length(v)))
    keep <- bg$y[, "n"] >= 5
    m1 <- eb_strength(bg$y[keep, "f"], bg$y[keep, "n"], p2)
  } else m1 <- list(m = NA_real_, at_bound = NA, groups = 0)
  m1v <- if (is.na(m1$m)) 20 else m1$m
  f1 <- sum(tr$y[in_group]); n1 <- sum(in_group)
  p0 <- (f1 + m1v * p2) / (n1 + m1v)

  # Reference-class strength m: design cells within condition groups, each
  # cell centred on its group's rate.
  mc <- design_cell_strength(tr, first_mesh)
  if (!is.na(PRECEDENT$m_fixed)) mc$m <- PRECEDENT$m_fixed

  # Sub-reason shares among recruitment failures of the group (area if the group has none).
  sh_src <- tr[in_group & tr$y > 0, ]
  if (sum(sh_src$y) < 3) sh_src <- tr[tr$area == area & tr$y > 0, ]
  SH <- subreason_shares(sh_src)

  list(p3 = p3, n3 = n3, f3 = f3, p2 = p2, n2 = n2, f2 = f2, p0 = p0, n1 = n1, f1 = f1,
       m2 = m2v, m2_fit = m2, m1 = m1v, m1_fit = m1, m = mc$m, m_fit = mc, SH = SH,
       area = area, group_id = group_id)
}

subreason_shares <- function(tr_failed) {
  r <- ifelse(tr_failed$y_missing, "no_detail", tr_failed$subreason)
  r[!r %in% names(SUBREASONS)] <- "no_detail"
  tot <- sum(tr_failed$y)
  if (tot <= 0) return(setNames(as.list(rep(0.25, 4)), names(SUBREASONS)))
  setNames(lapply(names(SUBREASONS), function(s) sum(tr_failed$y[r == s]) / tot), names(SUBREASONS))
}

design_cell_strength <- function(tr, first_mesh, min_group = 30) {
  tr$g <- first_mesh$mesh_id[match(tr$nct, first_mesh$nct)]
  tr <- tr[!is.na(tr$g), ]
  gn <- table(tr$g)
  tr <- tr[tr$g %in% names(gn)[gn >= min_group], ]
  if (!nrow(tr)) return(list(m = 20, at_bound = NA, groups = 0, note = "default"))
  tr$cell <- paste(tr$g, tr$comparator, tr$masked, tr$phase,
                   tr$sponsor_type %||% sponsor_type(tr$sponsor_class, tr$sponsor), grepl("|", tr$regions, fixed = TRUE))
  # Each cell is centred on its group's base rate, shrunk toward the overall
  # rate so that a group with no failures does not get a rate of zero.
  p_all <- mean(tr$y)
  fg <- tapply(tr$y, tr$g, sum); ng <- tapply(tr$y, tr$g, length)
  mg <- eb_strength(fg, ng, p_all)$m
  if (is.na(mg)) mg <- 20
  pg <- (fg + mg * p_all) / (ng + mg)
  cells <- aggregate(y ~ cell + g, data = tr, FUN = function(v) c(f = sum(v), n = length(v)))
  fit <- eb_strength(cells$y[, "f"], cells$y[, "n"], unname(pg[cells$g]))
  fit$m <- if (is.na(fit$m)) 20 else fit$m
  fit
}
