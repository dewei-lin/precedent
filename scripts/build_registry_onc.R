# Downloads every interventional phase II trial with a cancer condition term from the
# ClinicalTrials.gov API v2 into data/registry_onc2.duckdb (phase II only, not I/II or
# II/III). Adds china_only: every listed site is in China; such trials enter no rate.
# No model calls.  Usage (from the project folder): Rscript scripts/build_registry_onc.R
source("scripts/load.R")
COND <- "cancer OR neoplasm OR tumor OR carcinoma OR lymphoma OR leukemia OR myeloma OR sarcoma OR melanoma"
t0 <- Sys.time()
res <- build_registry(db_file = PRECEDENT$db_file_onc,
  query = list(query.cond = COND, `filter.advanced` = "AREA[Phase]PHASE2 AND AREA[StudyType]INTERVENTIONAL"),
  keep = function(tr) tr$phase == "PHASE2",
  post = function(tr) { tr$china_only <- tr$countries %in% "China"; tr })
message(sprintf("Saved %d phase II cancer trials (registry data of %s) in %.1f minutes.",
                res$n, res$timestamp, as.numeric(difftime(Sys.time(), t0, units = "mins"))))
