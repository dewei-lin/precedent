# Small helpers used across the app.

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

# Registry dates come as "YYYY-MM" or "YYYY-MM-DD"; a month without a day is
# read as the first of the month.
parse_ym <- function(x) {
  x <- as.character(x)
  x[is.na(x) | !nzchar(x)] <- NA_character_
  out <- ifelse(!is.na(x) & nchar(x) == 7, paste0(x, "-01"), x)
  as.Date(out, format = "%Y-%m-%d")
}

years_between <- function(a, b) as.numeric(difftime(b, a, units = "days")) / 365.25

add_years <- function(d, y) d + round(y * 365.25)

norm_ws <- function(x) gsub("\\s+", " ", trimws(x))

# Quote check: the quote must appear in the source as one contiguous span.
# Spacing, letter case, curly quotes and dash variants are ignored; nothing else is.
norm_quote <- function(x) {
  x <- enc2utf8(as.character(x))
  x <- gsub("[\u2018\u2019\u201b]", "'", x)
  x <- gsub("[\u201c\u201d\u201f]", "\"", x)
  x <- gsub("[\u2010-\u2015\u2212]", "-", x)
  x <- gsub("[\u2264]", "<=", x)
  x <- gsub("[\u2265]", ">=", x)
  tolower(norm_ws(x))
}

quote_in_source <- function(quote, source) {
  if (is.null(quote) || is.na(quote) || !nzchar(trimws(quote))) return(FALSE)
  grepl(norm_quote(quote), norm_quote(source), fixed = TRUE)
}

split_bar <- function(x) {
  if (is.null(x) || is.na(x) || !nzchar(x)) return(character(0))
  strsplit(x, "|", fixed = TRUE)[[1]]
}

fmt_pct <- function(x, digits = 1) ifelse(is.na(x), "NA", paste0(formatC(100 * x, format = "f", digits = digits), "%"))

# Countries as the registry spells them, mapped to broad regions.
REGION_NAMES <- c(
  NA_ = "North America", LA = "Latin America", EU = "Europe",
  EA = "East Asia", SA = "South and Southeast Asia", OC = "Oceania",
  MEA = "Middle East and Africa", OT = "Other"
)

.region_map <- list(
  NA_ = c("United States", "Canada", "Puerto Rico", "USA", "US", "America"),
  LA = c("Mexico", "Brazil", "Argentina", "Chile", "Colombia", "Peru", "Venezuela",
         "Ecuador", "Guatemala", "Panama", "Costa Rica", "Uruguay", "Paraguay",
         "Bolivia", "Dominican Republic", "Honduras", "El Salvador", "Nicaragua",
         "Cuba", "Jamaica", "Trinidad and Tobago"),
  EU = c("United Kingdom", "Germany", "France", "Italy", "Spain", "Netherlands",
         "Belgium", "Switzerland", "Austria", "Sweden", "Norway", "Denmark",
         "Finland", "Ireland", "Portugal", "Poland", "Czechia", "Czech Republic",
         "Hungary", "Romania", "Bulgaria", "Greece", "Slovakia", "Slovenia",
         "Croatia", "Serbia", "Estonia", "Latvia", "Lithuania", "Luxembourg",
         "Iceland", "Russian Federation", "Russia", "Ukraine", "Belarus",
         "Bosnia and Herzegovina", "North Macedonia", "Macedonia, The Former Yugoslav Republic of",
         "Moldova", "Moldova, Republic of", "Georgia", "Armenia", "Albania", "Montenegro",
         "Malta", "Cyprus", "Europe"),
  EA = c("China", "Japan", "Korea, Republic of", "South Korea", "Korea", "Taiwan",
         "Hong Kong", "Mongolia", "Macao"),
  SA = c("India", "Thailand", "Malaysia", "Singapore", "Philippines", "Vietnam",
         "Viet Nam", "Indonesia", "Pakistan", "Bangladesh", "Sri Lanka", "Nepal",
         "Myanmar", "Cambodia"),
  OC = c("Australia", "New Zealand"),
  MEA = c("Israel", "Turkey", "T\u00fcrkiye", "Egypt", "South Africa", "Saudi Arabia",
          "Iran, Islamic Republic of", "Iran", "Lebanon", "Jordan", "Tunisia",
          "Morocco", "Algeria", "Nigeria", "Kenya", "Uganda", "Tanzania",
          "Ethiopia", "Ghana", "Malawi", "Zambia", "Zimbabwe", "Mozambique",
          "United Arab Emirates", "Qatar", "Kuwait", "Oman", "Bahrain", "Iraq",
          "Botswana", "Cameroon", "Senegal", "Mali", "Burkina Faso", "Rwanda",
          "Kazakhstan", "Uzbekistan", "Africa", "Middle East")
)

.region_lookup <- local({
  v <- unlist(lapply(names(.region_map), function(r) setNames(rep(r, length(.region_map[[r]])), tolower(.region_map[[r]]))))
  v
})

# Accepts country names or region names ("Europe", "East Asia", ...).
to_regions <- function(places) {
  places <- trimws(places[!is.na(places) & nzchar(places)])
  if (!length(places)) return(character(0))
  out <- vapply(places, function(p) {
    lp <- tolower(p)
    hit <- match(lp, tolower(REGION_NAMES))
    if (!is.na(hit)) return(names(REGION_NAMES)[hit])
    if (lp == "north america") return("NA_")
    if (lp %in% names(.region_lookup)) return(unname(.region_lookup[[lp]]))
    "OT"
  }, character(1))
  sort(unique(out))
}

region_label <- function(codes) paste(REGION_NAMES[codes], collapse = ", ")
