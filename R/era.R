# ---- precedent era (user decision 2026-12-20) ------------------------------------------
# Precedents are trials of the condition group that started in a range of calendar years the
# user sets; the default range starts in 2008. In the registry snapshot of 2026-12-18 the
# failure share of trials that started up to 2004 is 2.9%, against 9.5% to 10.4% in every
# three-year band from 2008 to 2022: older records describe recruitment differently, so they
# would pull the rates down. The range ends at the last start year whose four-year window has
# closed at the registry date. (Code name `start_years`; the similarity attribute "era", the
# gap in start years between a precedent and the plan, is a different thing.)

latest_start_year <- function(as_of, h = PRECEDENT$window_years) as.integer(format(as.Date(as_of), "%Y")) - as.integer(h)

# c(from, to) in calendar years, with `to` capped at the latest scorable start year; NULL keeps
# every year. `years` may be NULL, a single year (from) or two years (NA `to` means the latest).
resolve_start_years <- function(years, as_of) {
  if (is.null(years) || !length(years) || is.na(years[1])) return(NULL)
  hi <- latest_start_year(as_of)
  to <- if (length(years) > 1 && !is.na(years[2])) min(as.integer(years[2]), hi) else hi
  c(from = min(as.integer(years[1]), to), to = to)
}

in_start_years <- function(start_date, years) {
  if (is.null(years)) return(rep(TRUE, length(start_date)))
  y <- as.integer(format(start_date, "%Y"))
  !is.na(y) & y >= years[["from"]] & y <= years[["to"]]
}

start_years_label <- function(years) if (is.null(years)) "all start years" else sprintf("%d to %d", years[["from"]], years[["to"]])

# Trials of a condition group per start year: scorable (closed window, known status), failed,
# missing outcome, still inside the window, and how many of `read_ncts` started that year.
start_year_counts <- function(tr, read_ncts = character()) {
  y <- as.integer(format(tr$start_date, "%Y"))
  open <- !tr$window_closed & !(tr$excluded_stale %in% TRUE)
  keep <- !is.na(y) & (tr$at_risk | open)
  if (!any(keep)) return(data.frame(year = integer(), scorable = integer(), failed = integer(), missing = integer(), open = integer(), read = integer()))
  yrs <- seq(min(y[keep]), max(y[keep]))
  f <- function(k) as.integer(tabulate(match(y[k & keep], yrs), length(yrs)))
  data.frame(year = yrs, scorable = f(tr$at_risk), failed = f(tr$at_risk & tr$y %in% 1), missing = f(tr$at_risk & is.na(tr$y)),
             open = f(open), read = f(tr$nct %in% read_ncts))
}

# Bars of the condition group per start year. Inside the era: trials the matcher will read
# (dark blue) on top of the other scorable trials (light blue); outside it, grey; years whose
# window is still open, a dashed outline. Each bar has a hover text.
era_chart_svg <- function(cnt, years, latest, w = 760, h = 250) {
  if (!nrow(cnt)) return(htmltools::HTML("<p class='muted'>No trial of this condition group has a start date.</p>"))
  ml <- 34; mr <- 8; mt <- 10; mb <- 66; pw <- w - ml - mr; ph <- h - mt - mb   # below the axis: year labels, then one dot per trial read
  n <- nrow(cnt); bw <- pw / n; gap <- min(2, bw * 0.25)
  tot <- pmax(cnt$scorable, cnt$open)
  ymax <- max(5, tot); step <- c(5, 10, 20, 25, 50, 100, 200)[findInterval(ymax / 4, c(0, 5, 10, 20, 25, 50, 100))]
  ymax <- ceiling(ymax / step) * step
  Y <- function(v) mt + ph - ph * v / ymax
  X <- function(i) ml + (i - 1) * bw
  inr <- !is.null(years) & cnt$year >= (years[["from"]] %||% -Inf) & cnt$year <= (years[["to"]] %||% Inf)
  if (is.null(years)) inr <- cnt$year <= latest
  out <- character()
  if (any(inr)) { i1 <- min(which(inr)); i2 <- max(which(inr))
    out <- c(out, sprintf('<rect x="%.1f" y="%d" width="%.1f" height="%d" fill="#f1f7fd"/>', X(i1), mt, (i2 - i1 + 1) * bw, ph)) }
  for (g in seq(0, ymax, by = step))
    out <- c(out, sprintf('<line x1="%d" x2="%d" y1="%.1f" y2="%.1f" stroke="#e3e8ee" stroke-width="1"/><text x="%d" y="%.1f" font-size="10" fill="#5b6b7c" text-anchor="end">%d</text>',
                          ml, w - mr, Y(g), Y(g), ml - 5, Y(g) + 3, g))
  rnd <- function(x, y, ww, hh, fill, extra = "") if (hh <= 0) "" else
    sprintf('<rect x="%.1f" y="%.1f" width="%.1f" height="%.1f" rx="1.5" fill="%s"%s/>', x, y, ww, hh, fill, extra)
  for (i in seq_len(n)) {
    r <- cnt[i, ]; x <- X(i) + gap / 2; bwi <- bw - gap
    if (r$year > latest) {
      tip <- sprintf("%d: %d trial%s still inside the four-year window, not scorable yet", r$year, r$open, if (r$open == 1) "" else "s")
      body <- rnd(x, Y(r$open), bwi, ph * r$open / ymax, "#ffffff", ' stroke="#9aa6b2" stroke-dasharray="3 2" stroke-width="1"')
    } else {
      sc <- r$scorable; rd <- if (inr[i]) r$read else 0
      known <- sc - r$missing
      tip <- sprintf("%d: %d trial%s with a closed window%s; %d failed to recruit%s%s", r$year, sc, if (sc == 1) "" else "s",
                     if (inr[i]) "" else ", outside the era", r$failed,
                     if (known > 0) sprintf(" (%.0f%% of %d with a known outcome)", 100 * r$failed / known, known) else "",
                     if (rd) sprintf("; %d for the matcher to read", rd) else "")
      body <- paste0(rnd(x, Y(sc), bwi, ph * (sc - rd) / ymax, if (inr[i]) "#a9cdec" else "#d5dbe2"),
                     rnd(x, Y(rd), bwi, ph * rd / ymax, "#1d5f9e"))
    }
    out <- c(out, sprintf('<g><title>%s</title><rect x="%.1f" y="%d" width="%.1f" height="%d" fill="transparent"/>%s</g>',
                          htmltools::htmlEscape(tip), X(i), mt, bw, ph, body))
    if (r$year %% 5 == 0 || i == 1 || i == n)
      out <- c(out, sprintf('<text x="%.1f" y="%.1f" font-size="10" fill="#5b6b7c" text-anchor="middle">%d</text>', X(i) + bw / 2, mt + ph + 14, r$year))
    rd <- if (inr[i] && r$year <= latest) r$read else 0
    if (rd > 0) {
      base <- h - 6; rr <- min(3, bw / 2 - 0.5)
      dots <- if (rd <= 5) paste(sprintf('<circle cx="%.1f" cy="%.1f" r="%.1f" fill="#1d5f9e"/>', X(i) + bw / 2, base - (seq_len(rd) - 1) * (2 * rr + 1.5), rr), collapse = "")
              else sprintf('<circle cx="%.1f" cy="%.1f" r="%.1f" fill="#1d5f9e"/><text x="%.1f" y="%.1f" font-size="9" fill="#1d5f9e" text-anchor="middle">%d</text>',
                           X(i) + bw / 2, base, rr, X(i) + bw / 2, base - 2 * rr - 3, rd)
      out <- c(out, sprintf('<g><title>%d: %d trial%s for the matcher to read</title>%s</g>', r$year, rd, if (rd == 1) "" else "s", dots))
    }
  }
  out <- c(out, sprintf('<text x="%d" y="%d" font-size="9" fill="#1d5f9e" text-anchor="end">to read</text>', ml - 5, h - 3))
  il <- match(latest, cnt$year)
  if (!is.na(il) && il < n)
    out <- c(out, sprintf('<line x1="%.1f" x2="%.1f" y1="%d" y2="%d" stroke="#5b6b7c" stroke-width="1" stroke-dasharray="2 2"/>',
                          X(il + 1), X(il + 1), mt, mt + ph))
  out <- c(out, sprintf('<line x1="%d" x2="%d" y1="%.1f" y2="%.1f" stroke="#9aa6b2" stroke-width="1"/>', ml, w - mr, Y(0), Y(0)))
  htmltools::HTML(sprintf('<svg viewBox="0 0 %d %d" width="100%%" role="img" aria-label="Trials of the condition group by start year" style="max-width:%dpx">%s</svg>',
                          w, h, w, paste(out, collapse = "")))
}

ERA_CSS <- "
.era-legend{display:flex;flex-wrap:wrap;gap:14px;font-size:.78rem;color:#4d5b69;margin:4px 0 2px}
.era-legend i{display:inline-block;width:11px;height:11px;border-radius:2px;margin-right:5px;vertical-align:-1px}
"
