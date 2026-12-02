# Shared, offline functions. Run entry-point scripts from the rfsa package root.
state_release_dir <- file.path("data-raw", "fsaUpdatedBaseAcres", "fsa_state_releases")
fsa_origin <- "https://www.fsa.usda.gov"
release_path_pattern <- "^/news-events/news/([0-9]{2}-[0-9]{2}-[0-9]{4})/([^/?#]+)/?$"

state_lookup <- data.frame(
  state = state.name, state_abb = state.abb,
  state_fips = c("01", "02", "04", "05", "06", "08", "09", "10", "12", "13",
                 "15", "16", "17", "18", "19", "20", "21", "22", "23", "24",
                 "25", "26", "27", "28", "29", "30", "31", "32", "33", "34",
                 "35", "36", "37", "38", "39", "40", "41", "42", "44", "45",
                 "46", "47", "48", "49", "50", "51", "53", "54", "55", "56"),
  stringsAsFactors = FALSE
)

clean_text <- function(x) {
  stringr::str_squish(gsub("[\u00a0\u202f]", " ", x))
}

read_csv_text <- function(path) {
  read.csv(path, colClasses = "character", na.strings = "", check.names = FALSE,
           stringsAsFactors = FALSE, fileEncoding = "UTF-8")
}

write_csv <- function(x, path) {
  write.csv(x, path, row.names = FALSE, na = "", fileEncoding = "UTF-8")
}

bind_rows_or_empty <- function(rows, template) {
  if (!length(rows)) return(template)
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

empty_links <- function() {
  data.frame(release_date = character(), url = character(), title = character(),
             slug = character(), candidate = logical(), source = character(),
             page = integer(), stringsAsFactors = FALSE)
}

# Use one identity for sitemap, listing and release metadata. Keep sitemap
# query strings (pagination), but discard tracking queries on dated releases.
normalize_fsa_url <- function(url) {
  url <- trimws(url)
  relative <- !is.na(url) & grepl("^/[^/]", url)
  url[relative] <- paste0(fsa_origin, url[relative])
  url <- sub("^(?:https?:)?//(?:www\\.)?fsa\\.usda\\.gov(?=[/?#]|$)",
             fsa_origin, url, ignore.case = TRUE, perl = TRUE)
  valid <- !is.na(url) & grepl("^https://www\\.fsa\\.usda\\.gov(?:[/?#]|$)", url, perl = TRUE)
  url[!valid] <- NA_character_
  url <- sub("#.*$", "", url)
  release <- !is.na(url) & grepl(
    "/news-events/news/[0-9]{2}-[0-9]{2}-[0-9]{4}/[^/?#]+/?(?:\\?.*)?$", url, perl = TRUE)
  url[release] <- sub("/$", "", sub("\\?.*$", "", url[release]))
  url
}

url_release_date <- function(url) {
  token <- stringr::str_match(url, "/news-events/news/([0-9]{2}-[0-9]{2}-[0-9]{4})/")[, 2]
  as.Date(token, format = "%m-%d-%Y")
}

is_candidate_release <- function(slug, title) {
  # Includes boosts + agricultural-economy, and preserves the broader round-1 rule.
  grepl("boosts|safety-net", slug, ignore.case = TRUE) |
    grepl("base[[:space:]-]+acres", title, ignore.case = TRUE)
}

parse_sitemap_index <- function(path) {
  doc <- xml2::read_xml(path, options = "NONET")
  if (xml2::xml_name(xml2::xml_root(doc)) != "sitemapindex") stop("Expected sitemap index in ", path)
  urls <- normalize_fsa_url(xml2::xml_text(xml2::xml_find_all(doc,
    "/*[local-name()='sitemapindex']/*[local-name()='sitemap']/*[local-name()='loc']")))
  if (!length(urls) || anyNA(urls) || any(!grepl(
    "^https://www\\.fsa\\.usda\\.gov/sitemap\\.xml\\?page=[0-9]+$", urls))) {
    stop("Missing or unexpected sitemap page URL in ", path)
  }
  unique(urls)
}

parse_sitemap_page <- function(path, cutoff = as.Date("2026-09-15")) {
  doc <- xml2::read_xml(path, options = "NONET")
  if (xml2::xml_name(xml2::xml_root(doc)) != "urlset") stop("Expected sitemap urlset in ", path)
  urls <- normalize_fsa_url(xml2::xml_text(xml2::xml_find_all(doc,
    "/*[local-name()='urlset']/*[local-name()='url']/*[local-name()='loc']")))
  paths <- sub("^https://www\\.fsa\\.usda\\.gov", "", urls)
  bits <- stringr::str_match(paths, release_path_pattern)
  valid <- which(!is.na(bits[, 1]))
  if (!length(valid)) return(empty_links())
  dates <- as.Date(bits[valid, 2], "%m-%d-%Y")
  if (anyNA(dates)) stop("Invalid release date in sitemap: ", path)
  out <- data.frame(release_date = as.character(dates), url = urls[valid], title = "",
    slug = bits[valid, 3], candidate = is_candidate_release(bits[valid, 3], ""),
    source = "sitemap", page = NA_integer_, stringsAsFactors = FALSE)
  out <- out[dates >= cutoff & !duplicated(out$url), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# Prefer the listing's actual title, retain the earliest listing page, and
# combine provenance after host normalization rather than keeping duplicates.
merge_release_links <- function(links) {
  if (!nrow(links)) return(empty_links())
  links$url <- normalize_fsa_url(links$url)
  if (anyNA(links$url)) stop("Non-FSA release link")
  rows <- lapply(unique(links$url), function(url) {
    hits <- links[links$url == url, , drop = FALSE]
    if (length(unique(hits$release_date)) != 1L || length(unique(hits$slug)) != 1L) {
      stop("Inconsistent release metadata for ", url)
    }
    row <- hits[1, , drop = FALSE]
    titled <- which(!is.na(hits$title) & nzchar(hits$title))
    if (length(titled)) row$title <- hits$title[titled[1]]
    row$candidate <- any(hits$candidate)
    sources <- unique(hits$source)
    row$source <- if ("both" %in% sources || all(c("sitemap", "listing") %in% sources)) "both" else sources[1]
    pages <- hits$page[!is.na(hits$page)]
    row$page <- if (length(pages)) min(pages) else NA_integer_
    row
  })
  bind_rows_or_empty(rows, empty_links())
}

parse_listing <- function(path) {
  doc <- xml2::read_html(path, options = c("RECOVER", "NONET"))
  # Restrict to release headings: body excerpts can link older releases.
  anchors <- rvest::html_elements(doc, ".views-row .views-field-title a[href]")
  if (!length(anchors)) stop("No listing release headings in ", path)
  rows <- lapply(anchors, function(a) {
    url <- normalize_fsa_url(xml2::xml_attr(a, "href"))
    href <- sub("^https://www\\.fsa\\.usda\\.gov", "", url)
    bits <- stringr::str_match(href, release_path_pattern)
    if (is.na(bits[1, 1])) stop("Unexpected listing release URL: ", href)
    date <- as.Date(bits[1, 2], "%m-%d-%Y")
    if (is.na(date)) stop("Invalid release date in URL: ", href)
    # The fixture supplies both a date in the URL and a time element.
    row <- xml2::xml_find_first(a, "ancestor::div[contains(concat(' ', normalize-space(@class), ' '), ' views-row ')][1]")
    time <- rvest::html_element(row, "time[datetime]")
    visible_date <- substr(xml2::xml_attr(time, "datetime"), 1, 10)
    if (!is.na(visible_date) && visible_date != as.character(date)) {
      stop("Listing date disagrees with URL: ", href)
    }
    title <- clean_text(rvest::html_text2(a))
    data.frame(release_date = as.character(date), url = url,
               title = title, slug = bits[1, 3],
               candidate = is_candidate_release(bits[1, 3], title),
               source = "listing", page = NA_integer_,
               stringsAsFactors = FALSE)
  })
  out <- bind_rows_or_empty(rows, empty_links())
  out[!duplicated(out$url), , drop = FALSE]
}

listing_before_cutoff <- function(links, cutoff = as.Date("2026-09-15")) {
  nrow(links) > 0L && all(as.Date(links$release_date) < cutoff)
}

# Keep decimal points intact, including "1.67 million". Paragraphs are split
# separately, so unpunctuated headings cannot absorb the following sentence.
split_sentences <- function(text) {
  # Keep the district abbreviation together so a split cannot expose
  # 'Washington' as a state before the D.C. exclusion below runs.
  text <- stringr::str_replace_all(clean_text(text),
    stringr::regex("\\bD\\.\\s*C\\.", ignore_case = TRUE), "D__DOT__C__DOT__")
  out <- unlist(stringr::str_split(text,
    "(?<=[.!?])(?=[\"'\u201d\u2019]*\\s)(?![0-9])|[\\r\\n]+"), use.names = FALSE)
  out <- gsub("__DOT__", ".", out, fixed = TRUE)
  out <- clean_text(out)
  out[nzchar(out)]
}

states_in_sentence <- function(sentence) {
  sentence <- gsub("\\bWashington\\s*,?\\s*D\\.?\\s*C\\.?(?![A-Za-z])",
                   "District of Columbia", sentence, ignore.case = TRUE, perl = TRUE)
  # Consume full names longest first, so West Virginia cannot also match
  # Virginia. Word boundaries also keep Arkansas from matching Kansas.
  names <- state_lookup$state[order(nchar(state_lookup$state), decreasing = TRUE)]
  found <- stringr::str_extract_all(sentence, stringr::regex(
    paste0("\\b(?:", paste(names, collapse = "|"), ")\\b"), ignore_case = TRUE))[[1]]
  names_found <- tolower(state_lookup$state) %in% tolower(found)
  # Only whole uppercase tokens in an explicit state context. In particular,
  # the preposition in 'IN KANSAS' is not the abbreviation for Indiana.
  abbs_found <- vapply(state_lookup$state_abb, function(abb) {
    grepl(paste0("\\b(?i:in|for|across|state of)\\s+", abb, "\\b|\\b", abb,
      "\\b\\s+(?i:received|added|gained|was allocated)\\b"), sentence, perl = TRUE)
  }, logical(1))
  state_lookup$state[names_found | abbs_found]
}

number_token <- "(?:[0-9]{1,3}(?:,[0-9]{3})+|[0-9]+)(?:\\.[0-9]+)?"
rounded_qualifiers <- "approximately|about|roughly|nearly|almost"
lower_qualifiers <- "more\\s+than|over|at\\s+least"
qualifier_token <- paste0("(?:(?:", rounded_qualifiers, "|", lower_qualifiers,
                          ")\\s+|[~>]\\s*)?")
acre_number_token <- paste0(qualifier_token, "\\$?", number_token,
                           "(?:\\s*(?:million|thousand|[KM])\\b)?")

parse_printed_number <- function(text, force_precision = NULL, halfwidth = NULL) {
  text <- clean_text(text)
  m <- stringr::str_match(text, stringr::regex(paste0(
    "^(", qualifier_token, ")(\\$?)(", number_token, ")\\s*(million|thousand|[KM])?"),
    ignore_case = TRUE))
  if (is.na(m[1, 1])) stop("Unrecognized acreage number: ", text)
  # Reject ranges/second numbers or unknown units rather than partially parse.
  remainder <- substring(text, nchar(m[1, 1]) + 1L)
  if (nzchar(remainder) && !grepl("^[*.;: ]*$", remainder)) {
    stop("Unrecognized text after acreage number: ", text)
  }
  qualifier <- tolower(clean_text(m[1, 2]))
  currency <- m[1, 3] == "$"
  numeric_text <- gsub(",", "", m[1, 4], fixed = TRUE)
  unit <- tolower(m[1, 5])
  multiplier <- if (is.na(unit)) 1 else if (unit %in% c("million", "m")) 1e6 else 1e3
  value <- as.numeric(numeric_text) * multiplier
  lower_bound <- qualifier %in% c("more than", "over", "at least", ">")
  approximate <- qualifier %in% c("approximately", "about", "roughly", "nearly", "almost", "~")
  # Preserve "nearly"/"almost" in as_printed and classify the printed figure
  # as rounded, like other approximations. It is never an exact allocation.
  precision <- if (lower_bound) "lower_bound" else if (approximate || multiplier > 1) "rounded" else "exact"
  if (!is.null(force_precision)) precision <- force_precision
  if (!precision %in% c("exact", "rounded", "lower_bound")) stop("Unknown precision: ", precision)
  decimals <- if (grepl(".", numeric_text, fixed = TRUE)) nchar(sub("^.*\\.", "", numeric_text)) else 0L
  printed_resolution <- multiplier * 10^(-decimals)
  resolution <- printed_resolution
  if (approximate && multiplier == 1 && decimals == 0 && value > 0) {
    # ~279,000 implies nearest thousand, not nearest acre.
    trailing_zeros <- nchar(stringr::str_extract(numeric_text, "0*$"))
    resolution <- 10^trailing_zeros
  }
  width <- if (precision == "exact") 0 else resolution / 2
  if (!is.null(halfwidth) && !is.na(halfwidth)) width <- as.numeric(halfwidth)
  if (!is.finite(width) || width < 0) stop("Invalid rounding halfwidth: ", text)
  # precision column: exact means 'unqualified full-digit value as published',
  # not proof that FSA did not round the underlying allocation.
  # Conservative review flag: exact positive integer, divisible by 1,000,
  # OR at least 10,000 and divisible by 100. This includes OK and FL.
  coarse <- precision == "exact" && value > 0 && value == floor(value) &&
    (value %% 1000 == 0 || (value >= 10000 && value %% 100 == 0))
  list(value = value, precision = precision, as_printed = text, halfwidth = width,
       qualifier = qualifier, printed_resolution = printed_resolution,
       coarse_figure = coarse,
       parse_note = if (currency) "currency symbol in source; treated as acres (typo)" else "",
       lower = if (precision == "lower_bound") value else max(0, value - width),
       upper = if (precision == "lower_bound") Inf else value + width)
}

known_quantity_lead <- function(lead) {
  lead <- clean_text(lead)
  lead <- clean_text(sub("\\b(?:(?:an|the)\\s+)?(?:additional|new)$", "", lead,
                        ignore.case = TRUE, perl = TRUE))
  state_context <- paste0("^(?:(?:in|for|across)\\s+)?(?:",
    paste(c(state.name, state.abb), collapse = "|"), ")\\s*[,;:]?$")
  !nzchar(lead) || grepl(state_context, lead, ignore.case = TRUE, perl = TRUE) ||
    (!grepl("[0-9$~>+\u2212-]", lead, perl = TRUE) &&
     grepl("\\b(?:received|added|allocated|include[sd]?|gained)$", lead,
           ignore.case = TRUE, perl = TRUE))
}

extract_base_numbers <- function(sentence) {
  # Validate complete quantity phrases, rather than search for a recognizable
  # number within unfamiliar wording. Unknown qualifiers/ranges fail closed.
  if (grepl("\\b[0-9][0-9,]*,\\s+(?:(?:additional|new)\\s+)*base[ -]+acres?\\b",
            sentence, ignore.case = TRUE, perl = TRUE)) stop("malformed_base_acre_number")
  locations <- stringr::str_locate_all(sentence,
    stringr::regex("\\bbase[ -]+acres?\\b", ignore_case = TRUE))[[1]]
  if (!nrow(locations)) return(list())
  if (nrow(locations) > 1L) stop("multiple_base_acre_numbers")
  left <- substr(sentence, 1, locations[1, 1] - 1L)
  right <- substring(sentence, locations[1, 2] + 1L)
  # Known grammatical tails delimit the quantity. They are fully anchored:
  # 'or 2,000' may not be silently discarded, even after 'were added'.
  context_tail <- paste0("(?:\\s+(?:to\\s+farms\\s+nationwide|nationwide|",
    "in\\s+[0-9]{4}(?:,?\\s+after\\s+a\\s+[0-9.]+%\\s+reduction)?))?")
  tail <- paste0("(?:\\s+(?:were|was)\\s+(?:added|allocated))?", context_tail, "[.!?]?\\s*$")
  before <- stringr::str_match(left, stringr::regex(paste0(
    "^(.*?)(", acre_number_token, ")\\s+(?:(?:additional|new)\\s+)*$"), ignore_case = TRUE))
  if (!is.na(before[1, 1])) {
    if (!known_quantity_lead(before[1, 2]) ||
        !grepl(paste0("^", tail), right, ignore.case = TRUE, perl = TRUE)) {
      stop("unrecognized_or_ambiguous_base_acre_quantity")
    }
    return(list(parse_printed_number(before[1, 3])))
  }
  after <- stringr::str_match(right, stringr::regex(paste0(
    "^\\s+(?:(?:in|for)\\s+(?:", paste(state.name, collapse = "|"), ")\\s+)?",
    "(?:total(?:ed|s)?|(?:were|was)(?:\\s+(?:added|allocated))?|amount(?:ed|s)?\\s+to)",
    "\\s*[:=]?\\s*(.*)$"), ignore_case = TRUE))
  if (!is.na(after[1, 1]) && grepl("[0-9]", after[1, 2])) {
    # Postfix quantities must start immediately after the verb. Check the
    # entire remainder, including any following alternative/range or qualifier.
    quantity <- stringr::str_match(after[1, 2], stringr::regex(
      paste0("^(", acre_number_token, ")", tail), ignore_case = TRUE))
    if (is.na(quantity[1, 1]) || !known_quantity_lead(left)) {
      stop("unrecognized_or_ambiguous_base_acre_quantity")
    }
    return(list(parse_printed_number(quantity[1, 2])))
  }
  if (grepl("[0-9]", left)) stop("unrecognized_or_ambiguous_base_acre_quantity")
  list()
}

analyze_base_sentence <- function(sentence, national_release = FALSE) {
  states <- states_in_sentence(sentence)
  numbers <- tryCatch(extract_base_numbers(sentence), error = identity)
  if (inherits(numbers, "error")) {
    reason <- conditionMessage(numbers)
    if (length(states) > 1L) reason <- paste("multiple_states", reason, sep = "; ")
    return(list(status = "manual_review", reason = reason,
                states = states, numbers = list(), sentence = sentence))
  }
  # Only this literal anomaly has been reviewed as a source typo. Other
  # currency tokens need review instead of inheriting California's exception.
  if (any(vapply(numbers, function(n) nzchar(n$parse_note), logical(1))) &&
      !(identical(states, "California") && length(numbers) == 1L &&
        numbers[[1]]$as_printed == "$252,246.00")) {
    return(list(status = "manual_review", reason = "unreviewed_currency_symbol_in_acreage",
                states = states, numbers = numbers, sentence = sentence))
  }
  nationwide <- grepl("nationwide|national(?:ly)?|across (?:the (?:country|nation)|all states)",
                       sentence, ignore.case = TRUE, perl = TRUE)
  if (national_release && !length(states)) nationwide <- TRUE
  status <- if (length(states) > 0 && nationwide) "manual_review" else if (
    length(states) == 0 && nationwide) "national_context" else if (
    length(states) == 0 && length(numbers) == 0) "base_acre_context" else if (
    length(states) == 1 && length(numbers) == 1) "state_figure" else "manual_review"
  reason <- if (length(states) > 1) "multiple_states" else if (length(numbers) > 1) {
    "multiple_base_acre_numbers"
  } else if (!length(numbers)) "no_recognized_base_acre_number" else if (!length(states)) {
    "no_state_in_sentence"
  } else ""
  if (length(states) > 0 && nationwide) reason <- "mixed_national_and_state_scope"
  if (status %in% c("national_context", "base_acre_context")) reason <- ""
  list(status = status, reason = reason, states = states, numbers = numbers, sentence = sentence)
}

empty_figures <- function() {
  # precision: exact = unqualified full-digit value as published.
  data.frame(state = character(), state_abb = character(), state_fips = character(),
    fsa_new_base_acres = numeric(), precision = character(), as_printed = character(),
    parse_note = character(), coarse_figure = logical(),
    sentence = character(), release_date = character(), source_url = character(),
    retrieved = character(), stringsAsFactors = FALSE)
}

first_text <- function(doc, selector) {
  node <- rvest::html_element(doc, selector)
  clean_text(rvest::html_text2(node))
}

parse_release <- function(path, retrieved = NULL) {
  doc <- xml2::read_html(path, options = c("RECOVER", "NONET"))
  title <- first_text(doc, "h1")
  canonical <- normalize_fsa_url(xml2::xml_attr(rvest::html_element(doc, "link[rel='canonical']"), "href"))
  date_text <- first_text(doc, "article .field--name-field-release-date .field__item")
  date <- suppressWarnings(as.Date(date_text, "%B %d, %Y"))
  # Numeric URL dates avoid dependence on the process's month-name locale.
  url_date <- url_release_date(canonical)
  if (is.na(date)) date <- url_date
  metadata_issues <- character()
  if (is.na(title) || !nzchar(title)) metadata_issues <- c(metadata_issues, "missing_release_title")
  if (is.na(canonical) || !grepl("^https://www\\.fsa\\.usda\\.gov/news-events/news/", canonical)) {
    metadata_issues <- c(metadata_issues, "missing_or_non_FSA_canonical_URL")
  }
  if (is.na(date)) metadata_issues <- c(metadata_issues, "missing_release_date")
  if (!is.na(date) && !is.na(url_date) && date != url_date) metadata_issues <- c(metadata_issues, "release_date_disagrees_with_URL")
  if (!is.na(date) && format(date, "%Y") != "2026") metadata_issues <- c(metadata_issues, "release_year_not_2026")
  if (is.null(retrieved)) retrieved <- as.character(as.Date(file.info(path)$mtime, tz = "UTC"))
  # The first body in article's main (8-column) content is the release. The
  # second body contains the contact address (including Washington, DC).
  bodies <- rvest::html_elements(doc, "article .desktop\\:grid-col-8 .field--name-body")
  if (!length(bodies)) bodies <- rvest::html_elements(doc, "article .field--name-body")
  if (!length(bodies)) {
    paragraphs <- character()
    metadata_issues <- c(metadata_issues, "missing_article_body")
  } else {
    blocks <- rvest::html_elements(bodies[[1]], "p, li")
    paragraphs <- if (length(blocks)) rvest::html_text2(blocks) else rvest::html_text2(bodies[[1]])
  }
  sentences <- unlist(lapply(paragraphs, split_sentences), use.names = FALSE)
  # Broad detection is intentional: unfamiliar quantity wording must reach
  # validation and manual review, rather than disappear from the audit.
  relevant_pattern <- "\\b(?:additional|new)\\b.*\\bbase[ -]+acres?\\b"
  relevant <- sentences[grepl(relevant_pattern, sentences, ignore.case = TRUE, perl = TRUE)]
  # A release with no state in its title and explicit national scope in its
  # body (e.g. the September completion notice) supplies no state allocation.
  national_release <- !is.na(title) && !length(states_in_sentence(title)) &&
    any(grepl("nationwide|national(?:ly)?|across (?:the (?:country|nation)|all states)",
              paragraphs, ignore.case = TRUE, perl = TRUE))
  analysis <- lapply(relevant, analyze_base_sentence, national_release = national_release)
  title_states <- if (is.na(title)) character() else states_in_sentence(title)
  slug <- if (is.na(canonical)) "" else gsub("-", " ", basename(canonical), fixed = TRUE)
  # Slugs omit apostrophes in possessives such as 'alaskas' and 'floridas'.
  for (state in state.name[order(nchar(state.name), decreasing = TRUE)]) {
    slug <- gsub(paste0("\\b", state, "s\\b"), state, slug, ignore.case = TRUE, perl = TRUE)
  }
  slug_states <- states_in_sentence(slug)
  if (length(title_states) && length(slug_states) && !setequal(title_states, slug_states)) {
    metadata_issues <- c(metadata_issues, "title_state_disagrees_with_slug")
  }
  release_states <- unique(c(title_states, slug_states))
  analysis <- lapply(analysis, function(a) {
    if (a$status == "state_figure" &&
        (length(release_states) != 1L || !identical(a$states, release_states))) {
      a$status <- "manual_review"
      a$reason <- "sentence_state_disagrees_with_release"
    }
    a
  })
  state_rows <- Filter(function(x) x$status == "state_figure", analysis)
  manual_rows <- Filter(function(x) x$status == "manual_review", analysis)
  reasons <- metadata_issues
  if (!length(relevant)) reasons <- c(reasons, "no_additional_or_new_base_acre_sentence")
  if (length(manual_rows)) reasons <- c(reasons, vapply(manual_rows, `[[`, character(1), "reason"))
  if (length(state_rows) > 1L) reasons <- c(reasons, "multiple_state_base_acre_figures_in_release")
  if (!length(state_rows)) reasons <- c(reasons, "no_state_figure")
  figures <- empty_figures()
  if (!length(reasons) && length(state_rows) == 1L) {
    hit <- state_rows[[1]]
    key <- state_lookup[match(hit$states, state_lookup$state), ]
    n <- hit$numbers[[1]]
    figures <- data.frame(key, fsa_new_base_acres = n$value, precision = n$precision,
      as_printed = n$as_printed, parse_note = n$parse_note, coarse_figure = n$coarse_figure,
      sentence = hit$sentence, release_date = as.character(date),
      source_url = canonical, retrieved = retrieved, stringsAsFactors = FALSE)
  }
  list(figures = figures, title = title, release_date = as.character(date),
       source_url = canonical, retrieved = retrieved, analysis = analysis,
       reason = paste(unique(reasons), collapse = "; "),
       review_required = length(metadata_issues) > 0 || length(manual_rows) > 0 || length(state_rows) > 1L)
}
