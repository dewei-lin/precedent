# Counts the background of the pooled forecast (BACKGROUND, R/pooling.R) again, from every phase II cancer
# trial on ClinicalTrials.gov today. A run of the app searches its own condition group only, so three things
# are constants in the code: the recruitment failures of all phase II cancer trials by start year, the prior
# strengths, and the shares of the stated reasons. The script fetches about 31,000 trials into memory, writes
# nothing and calls no model. It prints the constants in use beside today's; to update them, copy today's.
# Usage (from the project folder): Rscript scripts/background_rates.R
source("scripts/load.R")

st <- ctgov_fetch_many(lapply(paste(SEARCH_PHASE2, "AND", POSTED_RANGES), .query), SEARCH_FIELDS)
reg <- apply_labels(c(trial_table(do.call(c, st$studies)), list(meta = c(data_timestamp = registry_timestamp()))), NULL)
cat(sprintf("%s trials found, %s in the cancer scope; registry of %s\n", format(sum(st$total), big.mark = ","), format(nrow(reg$trials), big.mark = ","), reg$as_of))

# Trials with a closed four-year window, a known status and, if stopped, a usable reason (keyword labels).
tr <- reg$trials[reg$trials$at_risk & !is.na(reg$trials$y), ]
started <- as.integer(format(tr$start_date, "%Y"))
years <- min(BACKGROUND$year):latest_start_year(reg$as_of)
ERA <- c(from = PRECEDENT$start_year_from, to = max(years))   # the default era: start years behind the prior strengths and the reason shares
count <- function(v) as.vector(tapply(v, factor(started, years), sum, default = 0))
n <- count(rep(1, nrow(tr))); f <- count(tr$y)

e <- tr[in_start_years(tr$start_date, ERA), ]
first <- reg$mesh[!duplicated(reg$mesh$nct), ]   # each trial's first MeSH term is its condition group
g <- first$mesh_id[match(e$nct, first$nct)]
gn <- tapply(e$y, g, length); gf <- tapply(e$y, g, sum); k <- gn >= 5
m1 <- eb_strength(gf[k], gn[k], mean(e$y)); m <- design_cell_strength(e, first)
SH <- subreason_shares(e[e$y > 0, ])

b <- BACKGROUND
cat(sprintf("\nIn use, counted on %s, and today:\n", b$as_of))
print(data.frame(year = years, n = b$n[match(years, b$year)], failed = b$f[match(years, b$year)], n_today = n, failed_today = f), row.names = FALSE)
i <- b$year >= ERA[["from"]] & b$year <= ERA[["to"]]; j <- years >= ERA[["from"]] & years <= ERA[["to"]]
cat(sprintf("\nStarts %d to %d: %.2f%% failed to recruit (%s of %s); today %.2f%% (%s of %s)\n", ERA[["from"]], ERA[["to"]],
            100 * sum(b$f[i]) / sum(b$n[i]), format(sum(b$f[i]), big.mark = ","), format(sum(b$n[i]), big.mark = ","),
            100 * sum(f[j]) / sum(n[j]), format(sum(f[j]), big.mark = ","), format(sum(n[j]), big.mark = ",")))
cat(sprintf("m1 %.0f; today %.0f (values within two units of log likelihood: %.0f to %.0f)\n", b$m1, m1$m, m1$support[1], m1$support[2]))
cat(sprintf("m  %.0f; today %.0f (%.0f to %.0f)\n", b$m, m$m, m$support[1], m$support[2]))
cat("reason shares:", paste(names(b$SH), sprintf("%.3f", unlist(b$SH)), collapse = ", "), "; today", paste(sprintf("%.3f", unlist(SH)), collapse = ", "), "\n")
wrap <- function(v) paste(strwrap(paste0("c(", paste(v, collapse = ", "), ")"), 108, exdent = 8), collapse = "\n")
cat(sprintf("\nBACKGROUND <- list(as_of = \"%s\", year = %d:%d,\n  n = %s,\n  f = %s,\n  m1 = %.0f, m = %.0f,\n  SH = list(%s))\n", reg$as_of, min(years), max(years),
            wrap(n), wrap(f), m1$m, m$m, paste(sprintf("%s = %.3f", names(SH), unlist(SH)), collapse = ", ")))
