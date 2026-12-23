# Display pieces shared by the app and the printable report (2026-12-20): outcome and reason
# labels in words, the pie of how the close precedents ended, the coloured level pills and
# read badges, and the weight bars. Colours follow the Stage 1 mockup: light blue for same,
# yellow for adjacent, pink for different. No model calls.

PURPOSE_LABELS <- c(TREATMENT = "Treatment", SUPPORTIVE_CARE = "Supportive care", PREVENTION = "Prevention",
                    SCREENING = "Screening", DIAGNOSTIC = "Diagnostic", BASIC_SCIENCE = "Basic science",
                    HEALTH_SERVICES_RESEARCH = "Health services research", DEVICE_FEASIBILITY = "Device feasibility",
                    ECT = "Educational or counselling", OTHER = "Other")
purpose_label <- function(x) ifelse(is.na(x) | !nzchar(x %||% ""), "not available",
                                    ifelse(x %in% names(PURPOSE_LABELS), PURPOSE_LABELS[x], gsub("_", " ", tolower(x))))

# Outcome of a precedent in the table (the family of outcome_group_of) and its colour.
OUTCOME_FAMILY_WORDS <- c(fail = "Failed to recruit", done = "Completed", other = "Stopped, not for recruitment",
                          late = "Stopped after the window", open = "Still open after the window",
                          missing = "Stopped, no usable reason")
OUTCOME_COLOURS <- c(fail = "#d23369", done = "#1d76c2", other = "#e0a21b", late = "#7d8fa3", open = "#c9d3de", missing = "#ffffff")
# Slices of one family in the pie take successive shades of the family's colour.
OUTCOME_SHADES <- list(fail = c("#d23369", "#e3769c", "#efa9c1", "#f7d3df"), done = "#1d76c2",
                       other = c("#e0a21b", "#ebc066", "#f3d89b", "#f9ebcb"), late = c("#5f7186", "#8d9cae", "#b3bfcc"),
                       open = "#d5dde6", missing = "#ffffff")
.on_dark <- c(fail = TRUE, done = TRUE, other = FALSE, late = TRUE, open = FALSE, missing = FALSE)

STOP_CATEGORY_WORDS <- c(recruitment = "Recruitment", efficacy_futility = "Efficacy or futility", safety = "Safety",
                         business_strategic = "Strategy or business", other = "Operational or other",
                         no_usable_reason = "No usable reason")

# Why a precedent ended, in words: the recruitment sub-reason of a failure, the category of
# another stop (with the detail of an "other" stop), the reason of a stop after the window,
# and "Not applicable" for trials that completed or are still open.
reason_label <- function(t, g = outcome_group_of(t)) {
  sc <- t$stop_category %||% t$category
  ss <- t$stop_subreason %||% t$subreason
  sub_word <- function(s) ifelse(s %in% names(SUBREASONS), SUBREASONS[s], SUBREASONS[["no_detail"]])
  other_word <- function(cat, s) ifelse(cat %in% "other" & s %in% names(OTHER_DETAILS), paste0("Other: ", tolower(substr(OTHER_DETAILS[s], 1, 1)), substring(OTHER_DETAILS[s], 2)),
                                        ifelse(cat %in% names(STOP_CATEGORY_WORDS), STOP_CATEGORY_WORDS[cat], "Operational or other"))
  unname(ifelse(g$family == "fail", sub_word(t$subreason),
         ifelse(g$family == "other", other_word(t$category, t$subreason),
         ifelse(g$family == "late", ifelse(sc %in% "recruitment", paste0("Recruitment: ", tolower(sub_word(ss))), other_word(sc, ss)),
         ifelse(g$family == "missing", "No usable reason", "Not applicable")))))
}

DISPLAY_CSS <- "
.nw{white-space:nowrap}td.nw{white-space:nowrap}
.dpill{display:inline-block;padding:1px 10px;border-radius:999px;font-size:.8rem;font-weight:600;white-space:nowrap;line-height:1.6;border:1px solid}
.dpill-better{background:#e2f4e8;border-color:#a9dcb9;color:#1b6b38}.dpill-worse{background:#fde4e2;border-color:#f3b4ae;color:#a8231a}
.dpill-same,.dpill-thin{background:#eef1f4;border-color:#d5dbe2;color:#4d5b69}
tr.ct-better td{background:#f4fbf6}tr.ct-worse td{background:#fdf6f5}
.ct td{vertical-align:top}.ct tbody{border-top:0}.ct tr:has(+tr.ct-more) td{border-bottom:0}.ct tr.ct-more td{padding-top:0;border-bottom:1px solid #cfdbe6}.ct-is{margin-top:3px}
.ct-in summary{cursor:pointer;color:#1d5f9e;font-size:.82rem}.ct-cols{display:grid;grid-template-columns:repeat(auto-fit,minmax(300px,1fr));gap:4px 24px;margin-top:6px}
.ct-side{font-weight:600;color:#10243a}.ct-cols ul{margin:3px 0 8px;padding-left:18px}.ct-cols li{margin-bottom:2px;overflow-wrap:anywhere}.ct-end{color:#5b6876}.ct-fail .ct-end{color:#a8231a;font-weight:600}
.sg{border:1px solid #dbe6ef;border-radius:8px;margin:10px 0 14px;overflow:hidden;font-size:.88rem;line-height:1.45;break-inside:avoid}
.sg-h{display:flex;gap:12px;align-items:flex-start;padding:10px 14px;background:#f4f9fd;border-bottom:1px solid #dbe6ef}.sg-t{font-weight:600;font-size:.98rem;color:#10243a}
.sg-n{flex:0 0 auto;width:24px;height:24px;line-height:24px;border-radius:50%;background:#1d76c2;color:#fff;text-align:center;font-weight:600;font-size:.82rem;margin-top:2px}
.sg-b{display:grid;grid-template-columns:repeat(auto-fit,minmax(320px,1fr));gap:4px 28px;padding:10px 14px}.sg-b ol{margin:2px 0 8px;padding-left:20px}.sg-b li{margin-bottom:4px}.sg-b p{margin:0 0 8px}
.sg-k{font-weight:600;color:#10243a}.sg-fact{display:grid;grid-template-columns:118px 1fr;gap:10px;padding:4px 0;border-bottom:1px solid #eef2f6}.sg-fact:last-child{border-bottom:0}.sg-l{color:#5b6876}
.sg-ok{color:#1b6b38}.sg-bad{color:#a8231a;font-weight:600}
@media print{.ct-in::details-content{content-visibility:visible;height:auto}.ct-in summary{list-style:none}}
.po-m{line-height:1.35}.po-m+.po-m{margin-top:6px}.po-tf{font-size:.78rem;color:#5b6b7c;line-height:1.3;margin-top:1px}.po-more{font-size:.78rem;color:#5b6b7c;margin-top:4px}
.lv{display:inline-block;min-width:70px;padding:1px 10px;border-radius:999px;font-size:.78rem;font-weight:500;text-align:center;white-space:nowrap;line-height:1.6;border:1px solid}
.lv-same{background:#e3f0fb;border-color:#b9d7f0;color:#1d5f9e}.lv-adjacent{background:#fdf1d8;border-color:#efd39a;color:#934900}
.lv-different{background:#fbe3ea;border-color:#f1b6c7;color:#a3184f}
.lv-sa{background:linear-gradient(90deg,#e3f0fb 50%,#fdf1d8 50%);border-color:#d6d3b8;color:#10243a}
.lv-ad{background:linear-gradient(90deg,#fdf1d8 50%,#fbe3ea 50%);border-color:#efc3b0;color:#10243a}
.lv-notread{background:#fff;color:#7d8fa3;border:1px dashed #9aabbd}
.rb{display:inline-block;width:20px;height:20px;line-height:18px;text-align:center;border-radius:5px;font-size:.72rem;font-weight:600;margin-right:3px;border:1px solid}
.rb-S{background:#e3f0fb;border-color:#b9d7f0;color:#1d5f9e}.rb-A{background:#fdf1d8;border-color:#efd39a;color:#934900}
.rb-D{background:#fbe3ea;border-color:#f1b6c7;color:#a3184f}.rb-x{background:#fff;border:1px dashed #9aabbd;color:#7d8fa3}
.wbar{display:inline-block;width:56px;height:8px;border-radius:4px;background:#e6eef5;vertical-align:middle;margin-right:6px;overflow:hidden}
.wbar span{display:block;height:100%;background:#1d76c2;border-radius:4px}.wnum{font-variant-numeric:tabular-nums}
.ou-dot{display:inline-block;width:9px;height:9px;border-radius:2px;margin-right:6px;vertical-align:0}
.ou-reason{font-size:.8rem;color:#5b6876;margin:1px 0 0 15px}
.excl-tag{display:inline-block;font-size:.72rem;background:#eef2f6;color:#5b6876;border-radius:9px;padding:0 7px;margin-left:4px}
.close-mark{display:inline-block;width:4px;height:15px;border-radius:2px;margin-right:6px;vertical-align:-2px;background:transparent}
.close-mark.on{background:#1d76c2}
.pie-wrap{display:flex;align-items:center;gap:28px;flex-wrap:wrap}.pie-wrap svg{flex:0 0 auto}
.pie-legend{flex:1 1 240px;min-width:220px}.pie-row{display:grid;grid-template-columns:14px 1fr auto;gap:8px;align-items:center;padding:5px 0;border-bottom:1px solid #eef2f6;font-size:.86rem;color:#10243a}
.pie-row:last-child{border-bottom:0}.pie-row .sw{width:12px;height:12px;border-radius:3px}.pie-row .n{font-variant-numeric:tabular-nums;text-align:right}
.pie-row .fam{grid-column:2 / 4;font-size:.75rem;color:#5b6876;margin-top:-4px}
"

LEVEL_CLASS <- c("same" = "lv-same", "same or adjacent" = "lv-sa", "adjacent" = "lv-adjacent",
                 "adjacent or different" = "lv-ad", "different" = "lv-different", "not read" = "lv-notread")

# Coloured pill for a similarity level; `jc` marks a judgment call (?), `user` a level the user set (*).
level_box <- function(d, jc = FALSE, user = FALSE) {
  w <- level_word(d)
  sprintf('<span class="lv %s">%s%s%s</span>', LEVEL_CLASS[w], w, ifelse(jc %in% TRUE, " ?", ""), ifelse(user %in% TRUE, " *", ""))
}
level_boxes <- function(t, a) level_box(ifelse(t[[paste0("read_", a)]], t[[paste0("d_", a)]], NA), t[[paste0("jc_", a)]],
                                        grepl(a, t$user_rated %||% "", fixed = TRUE))
# One badge per matcher read: S same, A adjacent, D different, ? a read that failed.
read_badges <- function(levels) paste0(vapply(levels, function(l) {
  k <- c(same = "S", adjacent = "A", different = "D")[l]
  if (is.na(k)) '<span class="rb rb-x" title="read failed">?</span>' else sprintf('<span class="rb rb-%s" title="%s">%s</span>', k, l, k)
}, ""), collapse = "")

# Weight relative to the precedent with the largest weight; the number sorts the column.
weight_bar <- function(w) {
  r <- w / max(w, na.rm = TRUE)
  sprintf('<span class="nw"><span class="wbar"><span style="width:%.0f%%"></span></span><span class="wnum">%.2f</span></span>', 100 * pmax(r, 0.02), r)
}

# Outcome with its reason underneath for stopped trials (no quoted passage; the pop-up has it).
outcome_cell <- function(t, g = outcome_group_of(t)) {
  head <- sprintf('<span class="nw"><span class="ou-dot" style="background:%s;%s"></span>%s</span>', OUTCOME_COLOURS[g$family],
                  ifelse(g$family == "missing", "border:1px solid #7d8fa3", ""), OUTCOME_FAMILY_WORDS[g$family])
  rs <- reason_label(t, g)
  paste0(head, ifelse(g$family %in% c("done", "open"), "", sprintf('<div class="ou-reason">%s</div>', htmltools::htmlEscape(rs))))
}

# Pie of how the close precedents ended, as inline SVG, with a legend of counts. `b`: the
# breakdown of outcome_breakdown(); `titles`: named vector nct -> title for the hover text.
outcome_pie <- function(b, titles = NULL, r = 96) {
  H <- htmltools::tags
  if (is.null(b) || !nrow(b)) return(H$p("No close precedents."))
  n <- sum(b$trials); f <- b$trials / n
  fill <- character(nrow(b))
  for (fam in unique(b$family)) { i <- which(b$family == fam); sh <- OUTCOME_SHADES[[fam]]; fill[i] <- sh[pmin(seq_along(i), length(sh))] }
  cx <- r + 4; cy <- r + 4
  hover <- vapply(seq_len(nrow(b)), function(i) { ncts <- strsplit(b$ncts[i], ";", fixed = TRUE)[[1]]
    tt <- if (is.null(titles)) rep(NA_character_, length(ncts)) else unname(titles[ncts])
    paste0(b$outcome[i], ": ", b$trials[i], "\n", paste(ifelse(is.na(tt), ncts, paste0(ncts, " ", substr(tt, 1, 60))), collapse = "\n")) }, "")
  a1 <- -pi / 2 + 2 * pi * cumsum(f); a0 <- c(-pi / 2, head(a1, -1))
  slices <- vapply(seq_len(nrow(b)), function(i) {
    ttl <- sprintf("<title>%s</title>", htmltools::htmlEscape(hover[i]))
    if (f[i] >= 0.9999) return(sprintf('<circle cx="%.1f" cy="%.1f" r="%d" fill="%s" stroke="#7d8fa3" stroke-width="%s">%s</circle>', cx, cy, r, fill[i],
                                       if (b$family[i] == "missing") 1 else 0, ttl))
    sprintf('<path d="M%.1f %.1f L%.2f %.2f A%d %d 0 %d 1 %.2f %.2f Z" fill="%s" stroke="#ffffff" stroke-width="2">%s</path>',
            cx, cy, cx + r * cos(a0[i]), cy + r * sin(a0[i]), r, r, as.integer(f[i] > 0.5), cx + r * cos(a1[i]), cy + r * sin(a1[i]), fill[i], ttl)
  }, "")
  # percentages on slices of at least 8%, in white on the dark shades
  labs <- vapply(seq_len(nrow(b)), function(i) {
    if (f[i] < 0.08) return("")
    m <- (a0[i] + a1[i]) / 2; rr <- if (f[i] >= 0.9999) 0 else r * 0.62
    dark <- .on_dark[[b$family[i]]] && fill[i] == OUTCOME_SHADES[[b$family[i]]][1]
    sprintf('<text x="%.1f" y="%.1f" text-anchor="middle" dominant-baseline="central" font-size="12" font-weight="600" fill="%s" pointer-events="none">%s</text>',
            cx + rr * cos(m), cy + rr * sin(m), if (dark) "#ffffff" else "#10243a", fmt_pct(f[i], 0))
  }, "")
  svg <- sprintf('<svg width="%d" height="%d" viewBox="0 0 %d %d" role="img" aria-label="How the %d close precedents ended">%s%s</svg>',
                 2 * cx, 2 * cy, 2 * cx, 2 * cy, n, paste(slices, collapse = ""), paste(labs, collapse = ""))
  H$div(class = "pie-wrap", htmltools::HTML(svg),
    H$div(class = "pie-legend", lapply(seq_len(nrow(b)), function(i) H$div(class = "pie-row",
      H$span(class = "sw", style = sprintf("background:%s;%s", fill[i], if (b$family[i] == "missing") "border:1px solid #7d8fa3" else "")),
      H$span(b$outcome[i]), H$span(class = "n", sprintf("%d (%s)", b$trials[i], fmt_pct(f[i], 0)))))))
}

# Primary outcomes as the registry lists them ("measure [time frame] || ..."): each measure
# up to `max_chars`, its time frame in small grey text, the first `n_show` measures,
# and the whole text as a hover tip.
primary_outcome_cell <- function(x, n_show = 1, max_chars = 150, tf_chars = 80) {
  cut <- function(z, n) ifelse(nchar(z) > n, paste0(substr(z, 1, n - 1), "\u2026"), z)
  vapply(x, function(v) {
    if (is.na(v) || !nzchar(trimws(v))) return('<span class="muted">not available</span>')
    parts <- trimws(strsplit(v, "||", fixed = TRUE)[[1]]); parts <- parts[nzchar(parts)]
    one <- function(p) {
      tf <- regmatches(p, regexpr("\\[[^]]*\\]\\s*$", p))
      m <- trimws(if (length(tf)) substr(p, 1, nchar(p) - nchar(tf)) else p)
      tf <- if (length(tf)) gsub("^\\[|\\]\\s*$", "", tf) else ""
      paste0('<div class="po-m">', htmltools::htmlEscape(cut(m, max_chars)),
             if (nzchar(tf)) paste0('<div class="po-tf">', htmltools::htmlEscape(cut(tf, tf_chars)), "</div>"), "</div>")
    }
    more <- length(parts) - n_show
    paste0('<div title="', htmltools::htmlEscape(paste(parts, collapse = "\n"), attribute = TRUE), '">',
           paste(vapply(head(parts, n_show), one, ""), collapse = ""),
           if (more > 0) sprintf('<div class="po-more">+ %d more (hover to read all)</div>', more), "</div>")
  }, "", USE.NAMES = FALSE)
}

# The difference between the two sides of a contrast, changed minus as planned, as a pill: green
# when the precedents that made the change failed to recruit less often, red when more often. The
# words carry the direction too, so the colour is never the only cue.
diff_pill <- function(d, signal) {
  pts <- max(1, round(100 * abs(d)))
  txt <- if (signal %in% "thin") "too thin to read" else if (!signal %in% c("better", "worse")) "no difference" else
    sprintf("%d point%s %s failures", pts, if (pts == 1) "" else "s", if (d < 0) "fewer" else "more")
  cls <- if (signal %in% c("better", "worse")) signal else if (signal %in% "thin") "thin" else "same"
  htmltools::span(class = paste0("dpill dpill-", cls), txt)
}

# ---- what-if: the comparisons with what went into them, and the advisor's suggestions ----------
# Shared by the What-if page and the report (2026-12-22), so both show the same numbers. `prec`:
# the close precedents; `passages`: by contrast id, the passage behind each restriction.
NCT_URL <- "https://clinicaltrials.gov/study/"
.count_share <- function(S, n, rate) sprintf("%s (%s of %s trial%s)", fmt_pct(rate, 0), format(round(S)), n, if (n == 1) "" else "s")
.points <- function(lo, hi) sprintf("95%% interval %+.0f to %+.0f points", 100 * lo, 100 * hi)
.or_blank <- function(x) if (length(x) != 1 || is.na(x)) "" else as.character(x)
.cap1 <- function(x) paste0(toupper(substr(x, 1, 1)), substring(x, 2))
# How far the two sides differ in sponsor, which a contrast does not adjust for.
sponsor_line <- function(r) if (!isTRUE(r$planned_industry >= 0)) NULL else
  sprintf("industry sponsor in %d of %d as planned, in %d of %d with the change.", as.integer(r$planned_industry), as.integer(r$planned_n), as.integer(r$changed_industry), as.integer(r$changed_n))

contrast_table <- function(ctr, prec, passages = NULL) {
  H <- htmltools::tags
  side <- function(r, k) H$td(.count_share(r[[paste0(k, "_S")]], r[[paste0(k, "_n")]], r[[paste0(k, "_rate")]]),
    H$div(class = "muted", sprintf("95%% interval %s to %s", fmt_pct(r[[paste0(k, "_lo")]], 0), fmt_pct(r[[paste0(k, "_hi")]], 0))),
    if (nzchar(.or_blank(r[[paste0(k, "_is")]]))) H$div(class = "ct-is", paste("trials", r[[paste0(k, "_is")]]), if (nzchar(.or_blank(r[[paste0(k, "_detail")]]))) H$div(class = "muted", r[[paste0(k, "_detail")]])))
  trials <- function(r) {
    d <- contrast_trials(r, prec, passages[[r$id]])
    if (is.null(d)) return(NULL)
    one <- function(k, title) { x <- d[d$side == k, , drop = FALSE]
      H$div(H$div(class = "ct-side", title), H$ul(lapply(seq_len(nrow(x)), function(i) H$li(class = if (x$failed[i]) "ct-fail",
        htmltools::HTML(sprintf('<a href="%s%s" target="_blank">%s</a>: %s. <span class="ct-end">%s</span>', NCT_URL, x$nct[i], x$nct[i],
                                htmltools::htmlEscape(sub("[ .;,]+$", "", x$value[i])), htmltools::htmlEscape(x$outcome[i]))))))) }
    H$details(class = "ct-in", H$summary("What went in: the trials on each side"),
      H$div(class = "ct-cols", one("planned", paste("As planned: trials", r$planned_is)), one("changed", paste("With the change: trials", r$changed_is))),
      if (isTRUE(r$neither_n > 0)) H$div(class = "muted", sprintf("On neither side: %d close trial%s (%s).", as.integer(r$neither_n), if (r$neither_n == 1) "" else "s", r$neither_is)),
      if (length(sponsor_line(r))) H$div(class = "muted", paste("Not adjusted for:", sponsor_line(r))))
  }
  H$table(class = "table table-sm small ct",
    H$thead(H$tr(H$th("Change"), H$th("Failure share as planned"), H$th("Failure share with the change"), H$th("Difference, change minus as planned"), H$th("Tier"))),
    lapply(seq_len(nrow(ctr)), function(i) { r <- ctr[i, ]; H$tbody(
      H$tr(class = paste0("ct-", r$signal),
        H$td(H$strong(r$change), if (nzchar(.or_blank(r$plan_has))) H$div(class = "muted", paste("Your plan:", r$plan_has))),
        side(r, "planned"), side(r, "changed"),
        H$td(diff_pill(r$diff_obs, r$signal), H$div(class = "muted", .points(r$diff_lo, r$diff_hi))),
        H$td(gsub("_", " ", r$tier))),
      H$tr(class = paste0("ct-more ct-", r$signal), H$td(colspan = 5, trials(r)))) }))
}
# The contrasts left out of the table, in one line.
thin_line <- function(thin) if (!NROW(thin)) NULL else htmltools::tags$p(class = "small muted", htmltools::tags$strong("Too thin to read, so left out: "),
  paste0(paste0(sub("^Relax or drop the ", "", thin$change), " (", thin$planned_n, " as planned, ", thin$changed_n, " changed)", collapse = "; "), "."))
shown_contrasts <- function(ctr) { x <- ctr[ctr$signal != "thin", , drop = FALSE]; x[order(match(x$signal, c("better", "same", "worse")), x$diff_obs), , drop = FALSE] }
WHATIF_NOTE <- paste("Every suggestion rests on one of these comparisons. Each close trial with a known outcome counts once, and code counts the failures on either side; no effect of a change is estimated.",
                     "Site numbers, regions and design come from the registry record; a restriction counts when the matcher found one of that kind in the record, whatever its limit.",
                     "The record lists the sites as they stand today, so a trial that stopped early may list fewer than it planned.",
                     "In the pooled forecast the same entries only set how similar a trial is, and so its weight.")

# One card per suggestion: what to do on the left, the numbers it rests on (from code) on the right.
suggestion_cards <- function(tb) {
  H <- htmltools::tags
  lines <- function(x) { x <- strsplit(.or_blank(x), "\n", fixed = TRUE)[[1]]; x[nzchar(x)] }
  lapply(seq_len(nrow(tb)), function(i) { r <- tb[i, ]; steps <- lines(r$steps); quotes <- lines(r$quotes)
    fact <- function(l, ...) H$div(class = "sg-fact", H$span(class = "sg-l", l), H$div(...))
    share <- function(k, what) { v <- function(x) .or_blank(r[[paste0(k, x)]])
      fact(what, paste0(trimws(paste("Trials", v("_is"))), if (nzchar(v("_detail"))) paste0(" (", v("_detail"), ")"), ": "),
           H$strong(sprintf("%s of %s failed", format(round(r[[paste0(k, "_S")]])), r[[paste0(k, "_n")]])), sprintf(" (%s)", fmt_pct(r[[paste0(k, "_rate")]], 0))) }
    H$div(class = "sg",
      H$div(class = "sg-h", H$span(class = "sg-n", i), H$div(H$div(class = "muted", field_words(r$field)), H$div(class = "sg-t", r$change))),
      H$div(class = "sg-b",
        H$div(if (length(steps)) htmltools::tagList(H$div(class = "sg-k", "What to do"), H$ol(lapply(steps, H$li))),
              H$div(class = "sg-k", "Why"), H$p(r$rationale), H$div(class = "sg-k", "Cost to weigh"), H$p(r$cost)),
        H$div(class = "sg-e", H$div(class = "sg-k", "What it rests on (numbers from code)"),
              if (nzchar(.or_blank(r$plan_has))) fact("Your plan", r$plan_has),
              share("planned", "As planned"), share("changed", "With the change"),
              fact("Difference", diff_pill(r$diff_obs, r$signal), H$span(class = "muted", " ", .points(r$diff_lo, r$diff_hi))),
              fact("Strength", r$support),
              if (length(sponsor_line(r))) fact("Not adjusted for", .cap1(sponsor_line(r))),
              if (length(quotes)) fact("From a trial's record", lapply(quotes, function(q) { n <- substr(q, 1, 11)
                H$div(htmltools::HTML(sprintf('<a href="%s%s" target="_blank">%s</a>: \u201c%s\u201d', NCT_URL, n, n, htmltools::htmlEscape(substring(q, 14))))) }),
                H$div(class = "muted", "Found in the record; not part of the calculation.")),
              if (nzchar(r$guidance)) fact("Guidance", r$guidance),
              if (nzchar(r$precedents)) fact("Trials named", r$precedents),
              fact("Code checks", H$span(class = if (r$checks == "passed") "sg-ok" else "sg-bad", if (r$checks == "passed") "passed: every number and passage has a source" else r$checks))))) })
}
