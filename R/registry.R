# Registry records as the rest of the code reads them: sponsor groups and counts, dates, the cancer scope,
# stop labels and outcomes, and condition groups. R/search.R fetches the records.

norm_sponsor <- function(x) tolower(norm_ws(gsub("[[:punct:]]", " ", x)))

# Sponsor type in three classes (user decision, 2026-12-19): industry; NIH or a
# cooperative group or research network ("nih_network"); other (academic centres,
# hospitals, governments, individuals). The registry's own class is set by the sponsor
# and is inconsistent: SWOG and EORTC are NETWORK, but Alliance, NRG Oncology,
# UNICANCER and about 1,100 trials of other cooperative groups are OTHER. A name rule
# therefore moves cooperative groups, the NCI and the NIH into nih_network; names of
# hospitals and universities are never moved. INDUSTRY is kept as the registry says.
COOP_GROUP_RX <- paste0(
  "(study|cooperative|co-operative|oncology|research|trials?|cancer) group|\\bgroupe?\\b|grupo|gruppo|arbeitsgemeinschaft|",
  "intergroup|\\bnetwork\\b|consortium|alliance for clinical|alliance foundation|nrg oncology|unicancer|eortc|\\becog\\b|",
  "swog|nsabp|\\bjcog\\b|\\bwjog\\b|\\bgog\\b|\\brtog\\b|precog|\\bsarc\\b|sarcoma alliance|\\baccru\\b|",
  "academic and community cancer research united|\\bhovon\\b|\\bgeicam\\b|\\bgbg\\b|\\bifct\\b|\\bgercor\\b|",
  "lymphoma study association|\\blysa\\b|fondazione italiana linfomi|\\bctg\\b")
NIH_NAME_RX <- "^national cancer institute( \\(nci\\))?$|^nci$|national institutes of health|^nih$"
sponsor_type <- function(class, name) {
  if (is.null(class)) class <- NA_character_; if (is.null(name)) name <- NA_character_   # empty vectors stay empty
  class <- toupper(class)
  nm <- tolower(norm_ws(ifelse(is.na(name), "", name)))
  coop <- (grepl(COOP_GROUP_RX, nm, perl = TRUE) & !grepl("hospital|universit", nm)) | grepl(NIH_NAME_RX, nm, perl = TRUE)
  out <- ifelse(class %in% "INDUSTRY", "industry",
         ifelse(class %in% c("NIH", "NETWORK", "NIH_NETWORK") | coop, "nih_network", "other"))
  out[(is.na(class) | class %in% c("NOT_STATED", "")) & !nzchar(nm)] <- NA_character_
  out
}
SPONSOR_TYPE_LABELS <- c(industry = "Industry", nih_network = "NIH or cooperative group", other = "Academic or non-profit")
SPONSOR_TYPE_CODES <- c(industry = "INDUSTRY", nih_network = "NIH_NETWORK", other = "OTHER")   # as a profile stores the group

# Number of trials the same lead sponsor registered before date d.
sponsor_count_before <- function(sponsor_norm, d, ref_sponsor_norm, ref_first_post) {
  by_sp <- split(ref_first_post, ref_sponsor_norm)
  by_sp <- lapply(by_sp, function(x) sort(as.numeric(x[!is.na(x)])))
  vapply(seq_along(sponsor_norm), function(i) {
    v <- by_sp[[sponsor_norm[i]]]
    if (is.null(v) || is.na(d[i])) return(NA_real_)
    as.numeric(findInterval(as.numeric(d[i]) - 1e-9, v))
  }, numeric(1))
}

# The trials that sponsor counts are made from: those the online search fetched for the sponsors looked up,
# or all trials of a registry held in full.
sponsor_ref <- function(reg) if (is.null(reg$sponsors)) reg$trials else reg$sponsors

# The sponsor's own record as of date d, for the dossier: among the sponsor's earlier phase II
# cancer trials whose window had closed by d with a known outcome and a usable reason,
# how many there were and how many failed to recruit; missing for a sponsor with no trial in `ref`.
# Outcomes come from today's records and labels, so a status posted after d counts. Shown to the
# statistician; not a model input.
sponsor_track <- function(sponsor_norm, d, ref, h = PRECEDENT$window_years) {
  wend <- add_years(ref$start_date, h)
  ok <- ref$at_risk & !ref$y_missing & !is.na(wend)
  by_sp <- split(which(ok), ref$sponsor_norm[ok]); known <- sponsor_norm %in% ref$sponsor_norm
  res <- vapply(seq_along(sponsor_norm), function(i) {
    if (is.na(sponsor_norm[i]) || is.na(d[i]) || !known[i]) return(c(NA_real_, NA_real_))
    j <- by_sp[[sponsor_norm[i]]]
    if (is.null(j)) return(c(0, 0))
    cl <- j[wend[j] <= d[i]]
    c(length(cl), sum(ref$y_recruit[cl]))
  }, numeric(2))
  data.frame(closed = res[1, ], failed = res[2, ])
}

prepare_trials <- function(tr) {
  tr$start_date <- parse_ym(tr$start_raw)
  tr$pcd_date <- parse_ym(tr$pcd_raw)
  tr$cd_date <- parse_ym(tr$cd_raw)
  tr$first_post_date <- parse_ym(tr$first_post_raw)
  tr$last_update_date <- parse_ym(tr$last_update_raw)
  tr$masked <- !(tr$masking %in% c("NONE", NA))
  tr$sponsor_norm <- norm_sponsor(tr$sponsor)
  tr$sponsor_type <- sponsor_type(tr$sponsor_class, tr$sponsor)
  if (!is.null(tr$collab_classes)) {
    cc <- strsplit(ifelse(is.na(tr$collab_classes), "", tr$collab_classes), "|", fixed = TRUE)
    cn <- strsplit(ifelse(is.na(tr$collaborators), "", tr$collaborators), " | ", fixed = TRUE)
    ct <- mapply(function(k, n) if (length(k)) sponsor_type(k, n) else character(0), cc, cn, SIMPLIFY = FALSE)
    tr$collab_industry <- vapply(ct, function(x) "industry" %in% x, TRUE)
    tr$collab_nih_network <- vapply(ct, function(x) "nih_network" %in% x, TRUE)
  }
  tr
}

# ---- cancer scope (2026-12-19) ---------------------------------------------------
# Trials are found by a search on cancer words, and MeSH files cysts,
# tumour-virus infections, precancerous conditions and benign tumours under
# Neoplasms, so some trials enrol nobody with cancer (polycystic ovary syndrome,
# warts, HPV vaccines, actinic keratosis, uterine fibroids). Author's rulings:
# drop trials with no cancer, trials of precancerous conditions only, and trials
# of benign tumours, except benign tumours that cancer services run (desmoid,
# neurofibroma and neurofibromatosis, meningioma, giant cell tumours; also
# craniopharyngioma and light-chain amyloidosis, run by neuro-oncology and myeloma groups). A trial is
# in scope when a condition MeSH term or its conditions, title or official title
# name a malignant disease (after precancerous phrases are removed) or one of
# those benign tumours. MeSH ancestors are not used: "Neoplasms by Histologic
# Type" holds benign tumours too.
SCOPE_PRECANCER_RX <- paste0("(cervical |anal |vulvar |vaginal |prostatic |prostate |penile )?intra-?epithelial (neoplasi[a-z]*|lesions?)|",
  "squamous intraepithelial lesions?|\\bhsil\\b|\\blsil\\b|dysplasias?|actinic keratos[ie]s|keratosis, actinic|barrett'?s?( o?esophagus)?|",
  "leukoplakias?|precancer(ous)?( skin)?( lesions?)?|pre-?malignan[a-z]*( lesions?)?|monoclonal gammopathy[a-z ]*|tumou?r virus infections?|",
  "papillomavirus infections?|condylomata?( acuminata)?|warts?|hyperplasias?")
SCOPE_MALIGNANT_RX <- paste0("cancer|carcinom|malignan|sarcom|lymphom|leuk[a]?emi|myelom|melanom|gliom|glioblastom|blastom|metasta|",
  "mesotheliom|myelodysplas|myeloprolif|myelofibros|polycyth[a]?emia vera|thrombocyth[a]?emia|macroglobulin|seminom|",
  "germ cell|thymom|carcinoid|neuroendocrine|gastrointestinal stromal|\\bgist\\b|mastocytos|histiocytos|chordom|ependymom|",
  "astrocytom|oligodendrogl|hodgkin|mycosis fungoides|s[eé]zary|extramammary paget|basal cell|hemangioendotheliom|",
  "pseudomyxoma|lymphoproliferative")
SCOPE_GENERIC_RX <- "neoplas|tumou?r"   # in scope only when no benign tumour is named
SCOPE_BENIGN_RX <- paste0("leiomyom|fibroid|\\bmyom|hemangiom|haemangiom|adenom|lipom|nev(us|i)\\b|papillom|angiofibrom|fibroadenom|",
  "lymphangiom|osteom|endometriom|cyst|polyp|tuberous sclerosis|lymphangioleiomyomatosis|neuroma|schwannom|pheochromocytom|",
  "paragangliom|teratom|osteomalacia|benign")
SCOPE_ONC_BENIGN_RX <- paste0("desmoid|aggressive fibromatosis|neurofibrom|meningiom|giant cell tumou?r|craniopharyngiom|",
  "light[- ]chain amyloidosis|\\bal amyloidosis|primary amyloidosis")

# TRUE for trials in scope. A trial whose only malignant-sounding words sit next to
# a benign tumour name (such as "benign adrenal tumor") is out unless it also
# names a malignant disease by a specific word.
cancer_scope <- function(tr, mesh) {
  clean <- function(x) gsub(SCOPE_PRECANCER_RX, " ", tolower(x), perl = TRUE)
  d <- mesh[mesh$kind == "mesh", ]
  dt <- tapply(clean(d$term), d$nct, paste, collapse = "; ")
  terms <- unname(dt[tr$nct]); terms[is.na(terms)] <- ""
  txt <- paste(terms, clean(paste(tr$conditions, tr$title, tr$official_title)))
  mal_specific <- grepl(SCOPE_MALIGNANT_RX, txt, perl = TRUE)
  mal_generic <- grepl(SCOPE_GENERIC_RX, txt, perl = TRUE)
  benign <- grepl(SCOPE_BENIGN_RX, txt, perl = TRUE)
  onc_benign <- grepl(SCOPE_ONC_BENIGN_RX, txt, perl = TRUE)
  mal_specific | onc_benign | (mal_generic & !benign)
}

# Labeller labels replace keyword labels when the labeller read the same text.
apply_labels <- function(reg, llm) {
  tr <- reg$trials
  tr$category <- tr$kw_category
  tr$subreason <- tr$kw_subreason
  tr$label_source <- ifelse(tr$status %in% c("TERMINATED", "WITHDRAWN"), "keyword rule", NA)
  if (!is.null(llm) && nrow(llm)) {
    llm <- llm[order(llm$labelled_at, decreasing = TRUE), ]
    llm <- llm[!duplicated(llm$nct), ]
    i <- match(tr$nct, llm$nct)
    hit <- !is.na(i) & llm$why_hash[i] == why_hash(tr$why_stopped)
    hit[is.na(hit)] <- FALSE
    tr$category[hit] <- llm$category[i[hit]]
    tr$subreason[hit] <- llm$subreason[i[hit]]
    tr$label_source[hit] <- "labeller"
  }
  reg$trials <- tr
  reg$llm <- if (is.null(llm)) data.frame(nct = character(0), why_hash = character(0), category = character(0),
    subreason = character(0), quote = character(0), quote_ok = logical(0), model = character(0),
    prompt_version = character(0), labelled_at = character(0)) else llm
  reg$as_of <- as.Date(substr(reg$meta[["data_timestamp"]], 1, 10))
  reg$trials <- derive_outcomes(reg$trials, reg$as_of)
  reg$trials$y <- outcome_y(reg$trials)
  tk <- sponsor_track(reg$trials$sponsor_norm, reg$trials$start_date, sponsor_ref(reg))
  reg$trials$sponsor_prior_closed <- tk$closed
  reg$trials$sponsor_prior_failed <- tk$failed
  reg
}

why_hash <- function(why) vapply(why, function(w) digest::digest(norm_ws(w %||% ""), algo = "xxhash64"), character(1), USE.NAMES = FALSE)

# ---- condition groups and vocabulary --------------------------------------

mesh_vocabulary <- function(reg) {
  m <- reg$mesh[!duplicated(reg$mesh[, c("nct", "mesh_id")]), ]
  tab <- aggregate(nct ~ mesh_id + term, data = m, FUN = length)
  names(tab)[3] <- "n_trials"
  tab[order(-tab$n_trials), ]
}

# Descriptors of `vocab` that match a term the profiler proposed: exact match
# first, then approximate matches, most-used first.
match_mesh <- function(term, vocab, n = 8) {
  if (is.null(term) || !nzchar(term)) return(head(vocab, n))
  exact <- vocab[tolower(vocab$term) == tolower(term), ]
  words <- unlist(strsplit(tolower(gsub("[^A-Za-z0-9 ]", " ", term)), "\\s+"))
  words <- words[nchar(words) > 3]
  fuzzy <- vocab[agrepl(term, vocab$term, ignore.case = TRUE, max.distance = 0.2), ]
  if (length(words)) {
    hits <- Reduce(`&`, lapply(words, function(w) grepl(w, tolower(vocab$term), fixed = TRUE)))
    fuzzy <- rbind(fuzzy, vocab[hits, ])
  }
  out <- rbind(exact, fuzzy[order(-fuzzy$n_trials), ])
  head(out[!duplicated(out$mesh_id), ], n)
}

group_ncts <- function(reg, mesh_id) unique(reg$mesh$nct[reg$mesh$mesh_id == mesh_id])

# Trials of a condition group open on each date in `dates`.
open_counts <- function(group_trials, dates) {
  s <- as.numeric(group_trials$start_date)
  e <- group_trials$cd_date
  e[is.na(e)] <- group_trials$pcd_date[is.na(e)]
  e <- as.numeric(e)
  ok <- !is.na(s) & group_trials$status != "WITHDRAWN"
  s <- s[ok]; e <- e[ok]
  vapply(as.numeric(dates), function(d) {
    if (is.na(d)) return(NA_real_)
    sum(s <= d & (is.na(e) | e > d))
  }, numeric(1))
}
