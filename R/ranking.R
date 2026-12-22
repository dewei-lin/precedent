# First-pass ranking by key attributes (2026-12-19). Decides which trials of the
# condition group the matcher reads; never enters the weights.
#
# The Q1 and Q2 matcher tests showed that the earlier ranking (design distances
# plus word overlap) put trials the matcher called close in the top five no more
# often than random picks from ranks 6 to 100. The ranking below follows the order
# of importance the matcher uses (tumour, then setting and line, then biomarker),
# with design similarity only as a tie-breaker. Each attribute is scored by code
# from registry text:
#   tumour: rarity-weighted words of the plan's indication against the candidate's
#     conditions and titles; setting and design words are left out;
#   setting family: trials that do not test an anticancer treatment (registry primary
#     purpose) against those that do; curative-intent against advanced disease;
#   line: untreated, after a response (maintenance), or previously treated;
#   biomarker: markers named, with HER2 and hormone-receptor polarity;
#   design: one minus the weighted mean of the code distances.
# Sources behind the hierarchy: Pocock (1976) criteria for acceptable historical
# controls, as summarised by Freidlin and Korn (2023, JNCI, Box 1); local and global
# similarity in case-based reasoning (Bergmann and Stahl 1998). The weights are a
# draft judgment, fixed before the Q2 check (scripts/ranking_tiered_eval.R).

RANK_WEIGHTS <- c(tumour = 2, family = 1, line = 1, bio = 0.5, design = 0.25)

.RANK_NORM <- c("tumour" = "tumor", "aemi" = "emi", "oesoph" = "esoph", "haem" = "hem", "oestr" = "estr",
                "non-small-cell" = "non small cell", "non-small cell" = "non small cell")
.RANK_ABBR <- c(nsclc = "non small cell lung", sclc = "small cell lung", hcc = "hepatocellular", crc = "colorectal",
                aml = "acute myeloid leukemia", cll = "chronic lymphocytic leukemia", cml = "chronic myeloid leukemia",
                mds = "myelodysplastic", dlbcl = "diffuse large b cell lymphoma", rcc = "renal cell",
                gbm = "glioblastoma", hnscc = "head neck squamous", scchn = "head neck squamous",
                crpc = "castration resistant prostate", mcrpc = "metastatic castration resistant prostate",
                tnbc = "triple negative breast", nhl = "non hodgkin lymphoma", mcl = "mantle cell lymphoma",
                ptcl = "peripheral t cell lymphoma", ctcl = "cutaneous t cell lymphoma", gej = "gastroesophageal junction",
                mpm = "malignant pleural mesothelioma", net = "neuroendocrine", nets = "neuroendocrine")
# Words that carry no tumour identity: design, generic, setting and line words
# (setting and line are scored separately).
.RANK_STOP <- c("with", "and", "the", "for", "who", "whose", "from", "after", "before", "than", "into", "versus", "plus",
  "alone", "or", "not", "any", "all", "its", "their", "this", "that", "are", "were", "been", "has", "have", "per",
  "patient", "patients", "subject", "subjects", "participant", "participants", "people", "adult", "adults", "men", "women",
  "study", "trial", "phase", "pilot", "randomized", "randomised", "open", "label", "single", "arm", "multicenter",
  "multicentre", "prospective", "controlled", "efficacy", "safety", "evaluate", "evaluating", "evaluation", "assess",
  "treatment", "treating", "treat", "therapy", "therapies", "combination", "combined", "dose", "doses", "regimen",
  "cancer", "cancers", "carcinoma", "tumor", "tumors", "neoplasm", "neoplasms", "malignant", "malignancy", "disease",
  "advanced", "metastatic", "metastases", "metastasis", "recurrent", "relapsed", "refractory", "resistant", "unresectable",
  "local", "locally", "localized", "early", "stage", "late", "line", "first", "second", "third", "prior", "previously",
  "treated", "untreated", "pretreated", "naive", "newly", "diagnosed", "adjuvant", "neoadjuvant", "maintenance",
  "progressive", "progression", "high", "low", "risk", "grade", "positive", "negative", "unselected", "stated",
  "iii", "iiia", "iiib", "iiic", "iv", "ii", "type", "solid", "other", "primary", "secondary")

rank_tokens <- function(x) {
  x <- tolower(paste(x[!is.na(x)], collapse = " "))
  for (k in names(.RANK_NORM)) x <- gsub(k, .RANK_NORM[[k]], x, fixed = TRUE)
  t <- unlist(strsplit(x, "[^a-z0-9]+"))
  hit <- t %in% names(.RANK_ABBR)
  if (any(hit)) t <- c(t[!hit], unlist(strsplit(.RANK_ABBR[t[hit]], " ", fixed = TRUE)))
  t <- ifelse(nchar(t) > 4 & grepl("[^su]s$", t), sub("s$", "", t), t)
  unique(t[nchar(t) >= 3 & !t %in% .RANK_STOP & !grepl("^[0-9]+$", t)])
}

# Rarity of each word across the conditions and titles of phase II cancer trials: log(N / df), with N
# trials in all and df trials that have the word. The condition group is known in full; the trials outside
# it are represented by a sample, whose counts are scaled up (R/search.R draws it: every trial first posted
# in a March). On the 25 rated plans of scripts/ranking_tiered_eval.R these weights chose 19.7 of the same
# 20 trials, on average, as weights from all 30,818 trials, and put the trials the matcher called close
# ahead of the others equally often (concordance 0.74 with either; 2026-12-22).
trial_words <- function(tr) lapply(paste(tr$conditions, tr$title, tr$official_title), rank_tokens)
rank_idf <- function(tr) word_rarity(trial_words(tr))
word_rarity <- function(group, sample = list(), n_all = length(group)) {
  a <- table(unlist(group)); b <- table(unlist(sample)); w <- union(names(a), names(b))
  n <- function(d) { x <- as.numeric(d[w]); x[is.na(x)] <- 0; x }
  setNames(log(n_all / (n(a) + (if (length(sample)) (n_all - length(group)) / length(sample) else 0) * n(b))), w)
}

# Tumour score: F-measure of two rarity-weighted shares. Recall: the share of the
# plan's tumour words found in the candidate's conditions and titles. Precision: the
# share of the candidate's condition words found among the plan's words, which lowers
# trials that also enrol other tumour types.
.wshare <- function(a, b, idf) { if (!length(a)) return(NA_real_); w <- idf[a]; w[is.na(w)] <- max(idf)
  sum(w[a %in% b]) / sum(w) }
tumour_score <- function(plan_words, cand_cond, cand_text, idf)
  vapply(seq_along(cand_text), function(i)
    .tumour_score1(plan_words, rank_tokens(c(cand_cond[i], cand_text[i])), rank_tokens(cand_cond[i]), idf), numeric(1))
.tumour_score1 <- function(plan_words, ct, cc, idf) {
  r <- .wshare(plan_words, ct, idf); p <- if (length(cc)) .wshare(cc, plan_words, idf) else r
  if (is.na(r)) return(NA_real_)
  if (is.na(p) || r + p == 0) return(0)
  2 * r * p / (r + p)
}

NONTREATMENT_PURPOSES <- c("SUPPORTIVE_CARE", "PREVENTION", "SCREENING", "DIAGNOSTIC", "HEALTH_SERVICES_RESEARCH",
                           "BASIC_SCIENCE", "DEVICE_FEASIBILITY")
NONTREATMENT_RX <- paste0("supportive care|quality of life|symptom|palliat|fatigue|nausea|vomiting|mucositis|neuropath|",
  "\\bpain\\b|cachexia|anorexia|insomnia|anxiety|depress|exercise|nutrition|screening|early detection|imaging|",
  "diagnos(is|tic)|prevent|survivorship|smoking cessation|hot flash|lymph?edema|dermatitis|rash")
FAMILY_RX <- c(
  curative = paste0("neo-?adjuvant|pre-?operative|peri-?operative|(?<!neo)(?<!neo-)adjuvant|post-?operative|(?<!un)resect(ed|able|ion)|",
                    "early[- ]stage|(?<!in)operable|definitive|chemo-?radi|radio-?chemo|window[- ]of[- ]opportunity|curative|",
                    "locali[sz]ed|non-?metastatic|stage (i|ii|iii)[abc]?\\b"),
  advanced = paste0("(?<!non)(?<!non-)metasta|advanced|unresectable|inoperable|recurrent|stage iv|relapsed|refractory|",
                    "progressive|castration[- ]resistant"))
LINE_RX <- c(
  untreated = "first[- ]line|1st[- ]line|front-?line|untreated|treatment[- ]na[iï]ve|newly diagnosed|chemo(therapy)?[- ]na[iï]ve|de novo",
  after_response = "maintenance|consolidation|post-?transplant|minimal residual|residual disease",
  pretreated = paste0("second[- ]line|2nd[- ]line|third[- ]line|later[- ]line|previously treated|pre-?treated|refractory|relapsed|",
                      "progress(ed|ion|ing)? (on|after|following|during)|after failure|failed|salvage|resistant to|intoleran"))
MARKER_RX <- c(egfr = "egfr", alk = "\\balk\\b", ros1 = "ros1", braf = "braf", kras = "kras", nras = "nras",
  her2_pos = "(her2|erbb2|her-2)[- ]?(positive|\\+|amplif|overexpress)", her2_neg = "(her2|her-2)[- ]?(negative|-(?!\\w))",
  her2_low = "(her2|her-2)[- ]?low", hr_pos = "(hormone|estrogen|oestrogen)[- ]receptor[- ]?positive|\\b(hr|er)[- ]?(positive|\\+)",
  triple_neg = "triple[- ]negative", brca = "brca", pdl1 = "pd-?l1", msi = "\\bmsi\\b|microsatellite|mismatch repair|\\bdmmr\\b", neg_msi = "neg_msi",
  flt3 = "flt3", idh = "\\bidh[12]?\\b", npm1 = "npm1", kit = "\\bc?-?kit\\b", met = "\\bc-?met\\b|\\bmet[- ](amplif|exon|ex ?14|overexpress|alteration|mutat|fusion|positive|high)", ret = "\\bret\\b",
  ntrk = "ntrk", pik3ca = "pik3ca", fgfr = "fgfr", bcr_abl = "bcr-?abl|philadelphia", cd19 = "cd19", cd20 = "cd20",
  cd30 = "cd30", cd33 = "cd33", cd38 = "cd38", bcma = "bcma", psma = "psma", tp53 = "\\b17p\\b|tp53|p53", jak2 = "jak2",
  hpv = "\\bhpv\\b|papillomavirus", ebv = "\\bebv\\b|epstein", sstr = "somatostatin receptor", her3 = "her3")

# Biomarker polarity (code review, 2026-12-20): a wild-type, negative or excluded marker is its
# own tag, so a plan for patients with no known EGFR or ALK alteration does not match EGFR-mutant
# trials, and microsatellite-stable does not match MSI-high. HER2 and hormone receptors already
# have their own polarity tags. Positive tags skip the rewritten "neg_" words.
.NEG_MARKERS <- c("egfr", "alk", "ros1", "braf", "kras", "nras", "ret", "ntrk", "pik3ca", "fgfr", "idh", "flt3", "brca", "kit")
.marker_text <- function(x) .marker_words(tolower(paste(x[!is.na(x)], collapse = " ")))
.marker_words <- function(x) {   # several texts at once
  m <- paste(.NEG_MARKERS, collapse = "|")
  x <- gsub("\\b(all[- ]?)?[kn]?ras[- ]?(wild[- ]?type|wt|non[- ]?mutated|unmutated)\\b", " neg_ras ", x, perl = TRUE)
  x <- gsub(sprintf("\\b(%s)[- ]?(wild[- ]?type|wt|negative|non[- ]?mutated|unmutated|non[- ]?amplified)\\b", m), " neg_\\1 ", x, perl = TRUE)
  rx_list <- sprintf("\\b(no|without|absence of|negative for|lack of)( known| documented| actionable| targetable| sensiti[sz]ing)?\\s+(%s)(\\s*(,\\s*(or|and)?|or|and|/)\\s*(%s))*\\b", m, m)
  h <- gregexpr(rx_list, x, perl = TRUE)
  regmatches(x, h) <- lapply(regmatches(x, h), function(s) gsub(sprintf("\\b(%s)\\b", m), "neg_\\1", s, perl = TRUE))
  gsub("microsatellite[- ]stable|\\bmss\\b|\\bpmmr\\b|mismatch[- ]repair[- ]proficient|proficient mismatch[- ]repair", " neg_msi ", x, perl = TRUE)
}
MARKER_NEG_RX <- setNames(paste0("\\bneg_", c(.NEG_MARKERS, "ras"), "\\b"), paste0("neg_", c(.NEG_MARKERS, "ras")))
.MARKER_POS_RX <- local({ p <- MARKER_RX[names(MARKER_RX) != "neg_msi"]; setNames(paste0("(?<!neg_)(?:", p, ")"), names(p)) })
.marker_tags <- function(x) .tags_each(.marker_text(x), .MARKER_ALL_RX)[[1]]
.MARKER_ALL_RX <- c(.MARKER_POS_RX, neg_msi = "neg_msi", MARKER_NEG_RX)
.tags <- function(x, rx) .tags_each(tolower(paste(x[!is.na(x)], collapse = " ")), rx)[[1]]
# The names of the patterns found in each text. Each pattern is looked up in all texts at once, which takes
# a small part of the time of one text after another.
.tags_each <- function(x, rx) {
  hit <- vapply(rx, function(r) grepl(r, x, perl = TRUE), logical(length(x)))
  if (length(x) == 1) hit <- matrix(hit, nrow = 1)
  lapply(seq_along(x), function(i) names(rx)[hit[i, ]])
}
.jac <- function(a, b) { u <- union(a, b); if (!length(u)) NA_real_ else length(intersect(a, b)) / length(u) }

# Plan side, from the confirmed profile (draft 2 or 3 fields).
rank_plan_terms <- function(profile) {
  v <- function(f) { x <- profile[[f]]$value %||% ""; if (identical(x, "NOT_STATED")) "" else x }
  ind <- v("indication"); line <- v("line_of_therapy"); bio <- v("biomarker")
  # Profiler 3.3 states the purpose; earlier profiles fall back to word matching, which
  # misses imaging studies (an RGD-PET trial in the draft 4.1 recheck).
  pu <- v("purpose")
  list(tumour = rank_tokens(c(ind, profile$mesh_term %||% "")),
       nontreatment = if (pu %in% PURPOSE_V33) pu != "treatment" else
                      grepl(NONTREATMENT_RX, tolower(paste(ind, v("intervention"))), perl = TRUE) &&
                      !grepl("anticancer|antitumou?r|chemotherapy|immunotherapy|inhibitor", tolower(v("intervention"))),
       family = .tags(c(ind, line), FAMILY_RX), line = .tags(c(ind, line), LINE_RX),
       bio = if (grepl("^\\s*unselected", bio, ignore.case = TRUE)) character(0) else .marker_tags(bio))
}

# Candidate text for ranking: registry conditions and titles, or (when given) the
# head of the full record: titles, conditions, keywords and brief summary.
rank_cand_text <- function(cand, texts = NULL) {
  base <- paste(cand$title, cand$official_title, sep = ". ")
  if (is.null(texts)) return(base)
  vapply(seq_len(nrow(cand)), function(i) {
    t <- texts[[cand$nct[i]]]
    if (is.null(t) || is.na(t)) return(base[i])
    substr(sub("\nArms:.*$", "", t), 1, 3000)
  }, "")
}

# Scores in [0, 1] per candidate; NA where neither side gives the attribute.
# A candidate's own tags and tokens depend only on its text, so they are computed once per text
# and kept for the session: the match page re-ranks the whole condition group after every edit
# of the profile.
.RANK_TAGS <- new.env(parent = emptyenv())
.cand_rank_tags <- function(cond, txt) {
  k <- paste0(cond, "\r", txt)
  long <- nchar(k, type = "bytes") > 9000   # R names stop at 10,000 bytes (full-record texts)
  k[long] <- vapply(k[long], rlang::hash, "")
  new <- which(!duplicated(k) & !vapply(k, exists, TRUE, envir = .RANK_TAGS, inherits = FALSE))
  if (length(new)) {
    low <- tolower(txt[new]); cl <- tolower(cond[new])
    fam <- .tags_each(low, FAMILY_RX); line <- .tags_each(low, LINE_RX)
    bio <- .tags_each(.marker_words(ifelse(is.na(cl), low, paste(cl, low))), .MARKER_ALL_RX)
    for (j in seq_along(new)) { i <- new[j]
      assign(k[i], list(fam = fam[[j]], line = line[[j]], bio = bio[[j]], ct = rank_tokens(c(cond[i], txt[i])), cc = rank_tokens(cond[i])), envir = .RANK_TAGS) }
  }
  unname(mget(k, envir = .RANK_TAGS))
}

key_attribute_scores <- function(plan_terms, cand, idf, texts = NULL, D = NULL) {
  txt <- rank_cand_text(cand, texts)
  tg <- .cand_rank_tags(cand$conditions, txt)
  fam_c <- lapply(tg, `[[`, "fam")
  line_c <- lapply(tg, `[[`, "line")
  bio_c <- lapply(tg, `[[`, "bio")
  nontreat_c <- cand$purpose %in% NONTREATMENT_PURPOSES
  fam <- vapply(seq_along(txt), function(i) {
    if (nontreat_c[i] != plan_terms$nontreatment) return(0)
    if (nontreat_c[i]) return(1)
    .jac(plan_terms$family, fam_c[[i]]) %||% NA_real_
  }, numeric(1))
  fam[vapply(fam_c, length, 1L) == 0 & !nontreat_c & !plan_terms$nontreatment] <- NA
  if (!length(plan_terms$family)) fam[!nontreat_c & !plan_terms$nontreatment] <- NA
  ln <- vapply(line_c, function(b) if (!length(plan_terms$line) || !length(b)) NA_real_ else .jac(plan_terms$line, b), numeric(1))
  bio <- vapply(bio_c, function(b) if (!length(plan_terms$bio) && !length(b)) 1 else .jac(plan_terms$bio, b), numeric(1))
  design <- if (is.null(D)) rep(NA_real_, nrow(cand)) else {
    a <- setdiff(intersect(names(THETA), names(D)), PRECEDENT$drop_attrs)
    M <- as.matrix(D[, a, drop = FALSE]); M[is.na(M)] <- 0.5
    1 - as.vector(M %*% THETA[a]) / sum(THETA[a])
  }
  data.frame(tumour = vapply(tg, function(g) .tumour_score1(plan_terms$tumour, g$ct, g$cc, idf), numeric(1)), family = fam, line = ln,
             bio = bio, design = design)
}

# One number per candidate, higher is closer. A missing score takes the midpoint.
key_attribute_rank_score <- function(S, w = RANK_WEIGHTS) {
  M <- as.matrix(S[, names(w), drop = FALSE]); M[is.na(M)] <- 0.5
  as.vector(M %*% w)
}
