# Plain stopifnot tests, entirely offline. Scratch files stay in this folder
# and are removed on exit. Run from the rfsa package root.
source("data-raw/fsaUpdatedBaseAcres/fsa_state_releases/fetch_state_releases.R")
source("data-raw/fsaUpdatedBaseAcres/fsa_state_releases/parse_state_releases.R")
source("data-raw/fsaUpdatedBaseAcres/fsa_state_releases/crosscheck.R")

run_offline_tests <- function() {
  scratch <- tempfile(".offline-tests-", tmpdir = state_release_dir)
  dir.create(scratch)
  on.exit(unlink(scratch, recursive = TRUE), add = TRUE)
  fixture <- file.path(state_release_dir, "fixtures", "release_kansas_10-26-2026.html")
  listing_fixture <- file.path(state_release_dir, "fixtures", "listing_page1_2026-12-01.html")
  sitemap_index_fixture <- file.path(state_release_dir, "fixtures", "sitemap_index_2026-12-01.xml")
  sitemap_fixture <- file.path(state_release_dir, "fixtures", "sitemap_page_with_kansas_2026-12-01.xml")
  k <- parse_release(fixture, retrieved = "2026-12-01")
  stopifnot(nrow(k$figures) == 1L, k$figures$state == "Kansas", k$figures$state_abb == "KS",
    k$figures$state_fips == "20", k$figures$fsa_new_base_acres == 1670000,
    k$figures$precision == "rounded", k$figures$as_printed == "1.67 million",
    k$figures$release_date == "2026-10-26", !k$review_required, k$reason == "",
    any(vapply(k$analysis, function(x) x$status == "national_context", logical(1))))
  cat("PASS: Kansas fixture -> Kansas / 1,670,000 / rounded; national count kept as context.\n")

  links <- parse_listing(listing_fixture)
  stopifnot(nrow(links) == 5L,
    all(grepl("^https://www\\.fsa\\.usda\\.gov/news-events/news/[0-9]{2}-[0-9]{2}-[0-9]{4}/[^/]+$", links$url)),
    min(links$release_date) == "2026-11-25", max(links$release_date) == "2026-11-30",
    !anyDuplicated(links$url), !listing_before_cutoff(links))
  older <- links
  older$release_date <- "2026-09-14"
  stopifnot(listing_before_cutoff(older))
  older$release_date[1] <- "2026-09-15"
  stopifnot(!listing_before_cutoff(older), !listing_before_cutoff(links[FALSE, ]),
    is_candidate_release("usda-boosts-kansas", "other"),
    is_candidate_release("other-safety-net", "other"),
    is_candidate_release("other", "New Base Acres Announced"))
  cat("PASS: listing fixture -> 5 dated release URLs; candidate and whole-page cutoff rules.\n")

  sitemap_urls <- parse_sitemap_index(sitemap_index_fixture)
  sitemap_links <- parse_sitemap_page(sitemap_fixture)
  sitemap_ks <- sitemap_links[grepl("/usda-boosts-kansas-", sitemap_links$url), ]
  stopifnot(identical(sitemap_urls, paste0(fsa_origin, "/sitemap.xml?page=", 1:36)),
    nrow(sitemap_ks) == 1L, sitemap_ks$release_date == "2026-10-26", sitemap_ks$candidate,
    all(sitemap_links$source == "sitemap"), all(is.na(sitemap_links$page)),
    !anyDuplicated(sitemap_links$url), all(as.Date(sitemap_links$release_date) >= as.Date("2026-09-15")),
    all(grepl("^https://www\\.fsa\\.usda\\.gov/news-events/news/", sitemap_links$url)),
    nrow(parse_sitemap_page(sitemap_fixture, as.Date("1900-01-01"))) > nrow(sitemap_links))
  url_path <- sub(fsa_origin, "", sitemap_ks$url, fixed = TRUE)
  stopifnot(all(normalize_fsa_url(c(sitemap_ks$url,
    paste0("https://fsa.usda.gov", url_path), paste0("http://fsa.usda.gov", url_path),
    paste0("//fsa.usda.gov", url_path), url_path, paste0(url_path, "/?ref=listing#main"))) == sitemap_ks$url),
    normalize_fsa_url("https://fsa.usda.gov/sitemap.xml?page=2#top") == sitemap_urls[2],
    all(is.na(normalize_fsa_url(c(NA_character_, "https://fsa.usda.gov.evil.test/news",
      "https://other.example/news", "https://fsa.usda.gov@other.example/news")))))
  listing_ks <- sitemap_ks
  listing_ks$url <- sub("www.", "", sitemap_ks$url, fixed = TRUE)
  listing_ks$title <- "USDA Boosts Kansas Agricultural Economy"
  listing_ks$source <- "listing"
  listing_ks$page <- 3L
  combined <- merge_release_links(rbind(sitemap_ks, listing_ks, sitemap_ks))
  stopifnot(nrow(combined) == 1L, combined$source == "both", combined$url == sitemap_ks$url,
    combined$title == listing_ks$title, combined$page == 3L)
  # Absolute bare-host listing links and release canonical URLs normalize too.
  bare_listing <- file.path(scratch, "bare_listing.html")
  listing_html <- paste(readLines(listing_fixture, warn = FALSE), collapse = "\n")
  writeLines(gsub('href="/news-events/news/', 'href="https://fsa.usda.gov/news-events/news/',
                  listing_html, fixed = TRUE), bare_listing)
  stopifnot(identical(parse_listing(bare_listing)$url, links$url))
  bad_sitemap <- file.path(scratch, "bad_sitemap.xml")
  writeLines("<html><body>Server error</body></html>", bad_sitemap)
  stopifnot(inherits(tryCatch(parse_sitemap_index(bad_sitemap), error = identity), "error"),
    inherits(tryCatch(parse_sitemap_page(bad_sitemap), error = identity), "error"))
  cat("PASS: sitemap fixtures -> 36 index pages, dated Kansas link; host normalization and combined provenance.\n")

  stopifnot(identical(states_in_sentence("In Arkansas, new base acres were added."), "Arkansas"),
    identical(states_in_sentence("In Kansas, new base acres were added."), "Kansas"),
    identical(states_in_sentence("In West Virginia, new base acres were added."), "West Virginia"),
    identical(states_in_sentence("In Virginia, new base acres were added."), "Virginia"),
    identical(states_in_sentence("in west virginia, new base acres were added."), "West Virginia"),
    setequal(states_in_sentence("Arkansas and Kansas received new base acres."), c("Arkansas", "Kansas")),
    setequal(states_in_sentence("West Virginia and Virginia received new base acres."), c("West Virginia", "Virginia")))
  cat("PASS: exact state names distinguish Arkansas/Kansas and West Virginia/Virginia.\n")

  stopifnot(identical(states_in_sentence("IN KANSAS, 1,000 new base acres were added."), "Kansas"),
    identical(states_in_sentence("In IN, 1,000 new base acres were added."), "Indiana"),
    identical(states_in_sentence("In KS, 1,000 new base acres were added."), "Kansas"),
    identical(states_in_sentence("WITHIN KANSAS"), "Kansas"),
    !length(states_in_sentence("KSAM received new base acres.")),
    !length(states_in_sentence("In ks, 1,000 new base acres were added.")),
    !length(states_in_sentence("KS products mention new base acres.")),
    !length(states_in_sentence("In Washington, D.C., 30 million new base acres were added.")),
    !length(states_in_sentence("In Washington, DC, 30 million new base acres were added.")),
    analyze_base_sentence("In Washington, D.C., 30 million new base acres were added.")$status != "state_figure")
  stopifnot(length(split_sentences("In Washington, D.C. 30 million new base acres were added.")) == 1L)
  cat("PASS: state abbreviations require uppercase tokens in state context; Washington, D.C. excluded.\n")

  cases <- data.frame(
    sentence = c(
      "In Kansas,1.67 million additional base acres were added.",
      "In Wisconsin, 1,988,344.80 additional base acres were added.",
      "In North Dakota, ~2 million additional base acres were added.",
      "In Iowa, approximately 1.49 million new base acres were added.",
      "In New York, more than 599,000 additional base acres were added.",
      "In Arizona, over 88,700 new base acres were added.",
      "Kansas added approximately 279,000 additional base acres.",
      "In Nevada, about 30.6 thousand new base acres were added.",
      "In Alaska, ~1.5K additional base acres were added.",
      "In KS, 1670000 new base acres were added.",
      "In Kansas, additional base acres totaled 1,670,000.",
      "In Kansas, an additional 1.67 million base acres were added.",
      "Kansas received 1,670,000 new base acres in 2026, after a 3.69% reduction.",
      "In New York, >599K additional base acres were added.",
      "In Washington, nearly 220,000 additional base acres were added.",
      "In Nevada, nearly 30,600 additional base acres were added.",
      "In Arkansas, 242,000 additional base acres were added.",
      "In West Virginia, 24,000 additional base acres were added."),
    state = c("Kansas", "Wisconsin", "North Dakota", "Iowa", "New York", "Arizona",
              "Kansas", "Nevada", "Alaska", "Kansas", "Kansas", "Kansas", "Kansas", "New York",
              "Washington", "Nevada", "Arkansas", "West Virginia"),
    value = c(1670000, 1988344.8, 2000000, 1490000, 599000, 88700,
              279000, 30600, 1500, 1670000, 1670000, 1670000, 1670000, 599000,
              220000, 30600, 242000, 24000),
    precision = c("rounded", "exact", "rounded", "rounded", "lower_bound", "lower_bound",
                  "rounded", "rounded", "rounded", "exact", "exact", "rounded", "exact", "lower_bound",
                  "rounded", "rounded", "exact", "exact"),
    stringsAsFactors = FALSE)
  for (i in seq_len(nrow(cases))) {
    a <- analyze_base_sentence(cases$sentence[i])
    stopifnot(a$status == "state_figure", identical(a$states, cases$state[i]),
      a$numbers[[1]]$value == cases$value[i], a$numbers[[1]]$precision == cases$precision[i])
  }
  a <- analyze_base_sentence("Kansas and Missouri received 1.67 million additional base acres.")
  b <- analyze_base_sentence("Kansas received 1 million new base acres and 2 million additional base acres.")
  stopifnot(a$status == "manual_review", a$reason == "multiple_states",
    b$status == "manual_review", b$reason == "multiple_base_acre_numbers")
  # The real West Virginia sentence contains a truncated number, not 24 acres.
  wv <- analyze_base_sentence("In West Virginia, 24, additional base acres were added.")
  stopifnot(wv$status == "manual_review", wv$reason == "malformed_base_acre_number",
    identical(wv$states, "West Virginia"), !length(wv$numbers),
    inherits(tryCatch(parse_printed_number("24,"), error = identity), "error"))
  for (sentence in c(
    "Kansas received between 1 and 2 million new base acres.",
    "Kansas received 1.67 or 1.68 million additional base acres.",
    "Kansas received -100 additional base acres.",
    "Kansas producers benefited when 30 million new base acres were added nationwide.")) {
    stopifnot(analyze_base_sentence(sentence)$status == "manual_review")
  }
  stopifnot(parse_printed_number("1.67 million")$halfwidth == 5000,
    parse_printed_number("~279,000")$halfwidth == 500,
    parse_printed_number("1,988,344.80")$halfwidth == 0,
    parse_printed_number(">599K")$lower == 599000,
    is.infinite(parse_printed_number(">599K")$upper),
    parse_printed_number("nearly 220,000")$halfwidth == 5000,
    parse_printed_number("nearly 30,600")$halfwidth == 50)
  cat(sprintf("PASS: %d number formats, including real WA/NV sentences; two-state/multiple-number/truncated-number review flags.\n", nrow(cases)))

  # Both sides of 'base acres' must contain a single complete quantity.
  ambiguous_quantities <- c("1,000 or 2,000", "1 to 2 million", "1-2 million",
    "1,000 and 2,000", "1 / 2 million", "between 1 and 2 million",
    "around 100,000", "some 100,000", "estimated 100,000", "almost about 100,000",
    "no more than 100,000", "fewer than 100,000", "less than 100,000",
    "up to 100,000", "under 100,000")
  for (quantity in ambiguous_quantities) {
    for (sentence in c(paste0("In Kansas, ", quantity, " additional base acres were added."),
                       paste0("In Kansas, additional base acres totaled ", quantity, "."))) {
      stopifnot(analyze_base_sentence(sentence)$status == "manual_review")
    }
  }
  for (sentence in c("In Kansas, 1,000 additional base acres or 2,000 were added.",
    "In Kansas, additional base acres totaled 1,000, or possibly 2,000.",
    "In Kansas, 1,000 additional base acres were added or 2,000 were allocated.",
    "In Kansas, no more than additional base acres totaled 100,000.")) {
    stopifnot(analyze_base_sentence(sentence)$status == "manual_review")
  }
  for (qualifier in c("nearly", "about", "approximately", "~", "roughly", "almost",
                      "more than", "over", "at least")) {
    expected <- if (qualifier %in% c("more than", "over", "at least")) "lower_bound" else "rounded"
    for (sentence in c(paste0("In Kansas, ", qualifier, " 100,000 additional base acres were added."),
                       paste0("In Kansas, additional base acres totaled ", qualifier, " 100,000."))) {
      a <- analyze_base_sentence(sentence)
      stopifnot(a$status == "state_figure", a$numbers[[1]]$precision == expected,
                a$numbers[[1]]$value == 100000)
    }
  }
  stopifnot(parse_printed_number("279,000")$precision == "exact",
    parse_printed_number("279,000")$coarse_figure,
    parse_printed_number("173,600")$coarse_figure,
    !parse_printed_number("173,601")$coarse_figure,
    !parse_printed_number("about 173,600")$coarse_figure,
    parse_printed_number("1.7 million")$printed_resolution == 100000,
    parse_printed_number("1.70 million")$printed_resolution == 10000)
  ca <- analyze_base_sentence("In California, $252,246.00 additional base acres were added.")
  stopifnot(ca$status == "state_figure", ca$numbers[[1]]$as_printed == "$252,246.00",
    ca$numbers[[1]]$value == 252246, ca$numbers[[1]]$precision == "exact",
    ca$numbers[[1]]$parse_note == "currency symbol in source; treated as acres (typo)")
  stopifnot(analyze_base_sentence("In California, $252,247.00 additional base acres were added.")$status == "manual_review")
  cat("PASS: whole prefix/postfix quantities, explicit qualifiers, CA literal/note, coarse counts and printed resolution.\n")

  # Exercise release-level ambiguity and missing-metadata behavior by editing
  # copies of the fixture, not the real fixture or production raw_html.
  html <- paste(readLines(fixture, warn = FALSE), collapse = "\n")
  synthetic_path <- file.path(scratch, "synthetic.html")
  ca_html <- gsub("Kansas", "California", html, fixed = TRUE)
  ca_html <- gsub("kansas", "california", ca_html, fixed = TRUE)
  ca_html <- sub("1.67 million additional base acres", "$252,246.00 additional base acres", ca_html, fixed = TRUE)
  writeLines(ca_html, synthetic_path)
  california <- parse_release(synthetic_path)$figures
  stopifnot(nrow(california) == 1L, california$as_printed == "$252,246.00",
    california$precision == "exact", california$fsa_new_base_acres == 252246,
    california$parse_note == "currency symbol in source; treated as acres (typo)")
  write_csv(california, file.path(scratch, "california.csv"))
  stopifnot(identical(read_csv_text(file.path(scratch, "california.csv"))$as_printed, "$252,246.00"))
  writeLines(sub("In Kansas,1.67 million additional base acres were added.",
    "In Nebraska,1.67 million additional base acres were added.", html, fixed = TRUE), synthetic_path)
  wrong_state <- parse_release(synthetic_path)
  stopifnot(nrow(wrong_state$figures) == 0L, wrong_state$review_required,
    grepl("sentence_state_disagrees_with_release", wrong_state$reason, fixed = TRUE))
  writeLines(gsub("USDA Boosts Kansas", "USDA Boosts Nebraska", html, fixed = TRUE), synthetic_path)
  stopifnot(parse_release(synthetic_path)$review_required,
    grepl("title_state_disagrees_with_slug", parse_release(synthetic_path)$reason, fixed = TRUE))
  writeLines(sub("In Kansas,1.67 million additional base acres were added.",
    "In Kansas, additional base acres totaled 1,000 or 2,000.", html, fixed = TRUE), synthetic_path)
  stopifnot(parse_release(synthetic_path)$review_required, nrow(parse_release(synthetic_path)$figures) == 0L)
  writeLines(sub("1.67 million additional base acres", "additional some 100,000 base acres",
    html, fixed = TRUE), synthetic_path)
  unfamiliar <- parse_release(synthetic_path)
  stopifnot(unfamiliar$review_required, nrow(unfamiliar$figures) == 0L,
    any(vapply(unfamiliar$analysis, function(a) a$status == "manual_review", logical(1))))
  writeLines(sub("In Kansas,1.67 million additional base acres were added.",
    "In Kansas and Missouri,1.67 million additional base acres were added.", html, fixed = TRUE), synthetic_path)
  ambiguous <- parse_release(synthetic_path)
  stopifnot(nrow(ambiguous$figures) == 0L, ambiguous$review_required,
            grepl("multiple_states", ambiguous$reason, fixed = TRUE))
  writeLines(sub("In Kansas,1.67 million additional base acres were added.",
    "In Kansas,1.67 million additional base acres were added. Kansas received 2 million new base acres.",
    html, fixed = TRUE), synthetic_path)
  ambiguous <- parse_release(synthetic_path)
  stopifnot(nrow(ambiguous$figures) == 0L, ambiguous$review_required,
    grepl("multiple_state_base_acre_figures", ambiguous$reason, fixed = TRUE))
  writeLines(sub("In Kansas,1.67 million additional base acres were added.", "", html, fixed = TRUE), synthetic_path)
  stopifnot(parse_release(synthetic_path)$reason == "no_state_figure")
  writeLines(gsub('<link rel="canonical"[^>]+>', "", html), synthetic_path)
  stopifnot(parse_release(synthetic_path)$review_required)
  # Remove all occurrences to exercise the no-sentence report.
  no_base_html <- gsub("additional base acres", "additional planted acres",
                      gsub("new base acres", "new planted acres", html, fixed = TRUE), fixed = TRUE)
  writeLines(no_base_html, synthetic_path)
  stopifnot(grepl("no_additional_or_new_base_acre_sentence", parse_release(synthetic_path)$reason, fixed = TRUE),
    grepl("no_state_figure", parse_release(synthetic_path)$reason, fixed = TRUE))
  writeLines(gsub("https://www.fsa.usda.gov", "https://fsa.usda.gov", html, fixed = TRUE), synthetic_path)
  stopifnot(parse_release(synthetic_path)$source_url == k$source_url,
    nrow(parse_release(synthetic_path)$figures) == 1L)
  # No figure in New Hampshire: the actual national sentence never supplies one.
  nh_sentence <- "The WFTCA added an additional 30 million new base acres to farms nationwide."
  stopifnot(analyze_base_sentence(nh_sentence)$status == "national_context")
  # National completion notice: 30 million is national even when its count
  # sentence omits 'nationwide'; the release body supplies the scope.
  national_sentence <- "Agricultural producers can soon begin enrolling in the Agriculture Risk Coverage (ARC) and Price Loss Coverage (PLC) programs, which the U.S. Department of Agriculture (USDA) recently updated to include more than 30 million new base acres."
  national_html <- sub("In Kansas,1.67 million additional base acres were added.",
                      national_sentence, html, fixed = TRUE)
  national_html <- gsub("Kansas", "the Nation", national_html, fixed = TRUE)
  writeLines(national_html, synthetic_path)
  national <- parse_release(synthetic_path)
  stopifnot(nrow(national$figures) == 0L, national$reason == "no_state_figure", !national$review_required)
  writeLines(sub("In Kansas,1.67 million additional base acres were added.",
    "In West Virginia, 24, additional base acres were added.", html, fixed = TRUE), synthetic_path)
  truncated <- parse_release(synthetic_path)
  stopifnot(nrow(truncated$figures) == 0L, truncated$review_required,
    grepl("malformed_base_acre_number", truncated$reason, fixed = TRUE),
    grepl("no_state_figure", truncated$reason, fixed = TRUE))
  writeLines(sub("1.67 million additional base acres", "additional approximately 279,000 base acres",
                 html, fixed = TRUE), synthetic_path)
  approximate <- parse_release(synthetic_path)
  stopifnot(nrow(approximate$figures) == 1L, approximate$figures$fsa_new_base_acres == 279000,
            approximate$figures$precision == "rounded")
  cat("PASS: ambiguous releases excluded; national-only and missing-canonical releases reported.\n")

  # Integration: raw release + listing subfolder -> parsed CSV -> crosscheck.
  dir.create(file.path(scratch, "raw_html", "listing"), recursive = TRUE)
  stopifnot(file.copy(fixture, file.path(scratch, "raw_html", "2026-10-26_kansas.html")),
    file.copy(listing_fixture, file.path(scratch, "raw_html", "listing", "page_001.html")),
    file.copy(file.path(state_release_dir, "crosscheck_arpc_26_states.csv"), scratch),
    file.copy(file.path(state_release_dir, "crosscheck_ifft_45_states.csv"), scratch))
  write_csv(data.frame(success = "TRUE", destination = "raw_html/2026-10-26_kansas.html",
    requested_at = "2026-12-01T12:00:00Z"), file.path(scratch, "fetch_log.csv"))
  parsed <- parse_state_releases(scratch)
  stopifnot(nrow(parsed) == 1L, parsed$retrieved == "2026-12-01")
  report <- crosscheck(scratch)
  ks <- report[report$state == "Kansas", ]
  stopifnot(nrow(report) == 51L, ks$parsed_acres == 1670000,
    ks$parsed_minus_arpc == 0, ks$parsed_minus_ifft == 0,
    ks$parsed_within_arpc, ks$parsed_within_ifft,
    sum(report$ifft_present, na.rm = TRUE) == 45L,
    sum(report$arpc_present, na.rm = TRUE) == 26L,
    !in_interval(598999, 599000, Inf), in_interval(600000, 599000, Inf),
    intervals_overlap(1665000, 1675000, 1670000, 1670000),
    !intervals_overlap(0, 100, 101, 200))
  # A numeric match must not hide a precision disagreement (real OK/ARPC case).
  ok_html <- gsub("Kansas", "Oklahoma", html, fixed = TRUE)
  ok_html <- gsub("kansas", "oklahoma", ok_html, fixed = TRUE)
  ok_html <- sub("1.67 million additional base acres", "279,000 additional base acres", ok_html, fixed = TRUE)
  writeLines(ok_html, file.path(scratch, "raw_html", "2026-10-26_oklahoma.html"))
  parse_state_releases(scratch)
  ok <- crosscheck(scratch)
  ok <- ok[ok$state == "Oklahoma", ]
  stopifnot(ok$parsed_minus_arpc == 0, ok$parsed_precision == "exact",
    ok$arpc_precision == "rounded", ok$parsed_arpc_precision_disagrees,
    ok$parsed_coarse_figure, !ks$parsed_arpc_precision_disagrees)
  unlink(file.path(scratch, "raw_html", "2026-10-26_oklahoma.html"))
  # Same value/category is insufficient: qualifier and decimal resolution matter.
  duplicate_path <- file.path(scratch, "raw_html", "2026-10-27_kansas.html")
  for (quantities in list(c("1.7 million", "1.70 million"),
                         c("about 1.7 million", "nearly 1.7 million"),
                         c("more than 1.7 million", "over 1.7 million"),
                         c("1,700,000", "1,700,000.00"))) {
    for (j in 1:2) writeLines(sub("1.67 million additional base acres",
      paste(quantities[j], "additional base acres"), html, fixed = TRUE),
      file.path(scratch, "raw_html", paste0("2026-10-", 25 + j, "_kansas.html")))
    error <- tryCatch(parse_state_releases(scratch), error = identity)
    stopifnot(inherits(error, "error"), grepl("Conflicting figures", conditionMessage(error)),
      !file.exists(file.path(scratch, "fsa_state_additional_base_2026.csv")))
  }
  # Genuinely identical quantities retain the first row, with all copies audited.
  writeLines(html, file.path(scratch, "raw_html", "2026-10-26_kansas.html"))
  writeLines(html, duplicate_path)
  stopifnot(nrow(parse_state_releases(scratch)) == 1L,
    nrow(read_csv_text(file.path(scratch, "duplicate_state_releases.csv"))) == 2L)
  # Conflicting duplicate state figures must stop and remove stale output.
  writeLines(sub("1.67 million additional base acres", "1.68 million additional base acres", html, fixed = TRUE),
             file.path(scratch, "raw_html", "2026-10-27_kansas.html"))
  error <- tryCatch(parse_state_releases(scratch), error = identity)
  stopifnot(inherits(error, "error"), grepl("Conflicting figures", conditionMessage(error)),
    !file.exists(file.path(scratch, "fsa_state_additional_base_2026.csv")))
  cat("PASS: offline parse/crosscheck integration, 26/45-state snapshots, rounding intervals, duplicate-state failure.\n")

  # A fake curl implementation verifies retries, logging, waits and cache
  # behavior without opening a socket or invoking curl.
  transport_dir <- file.path(scratch, "transport")
  dir.create(transport_dir)
  calls <- waits <- 0L
  fake_curl <- function(command, args, stdout, stderr) {
    calls <<- calls + 1L
    stopifnot(command == "curl", "--max-time" %in% args, "-A" %in% args)
    dest <- args[match("-o", args) + 1L]
    dest <- sub("^'", "", sub("'$", "", dest))
    writeLines(if (calls < 3L) "temporary failure" else "<html>ok</html>", dest)
    if (calls < 3L) "503" else "200"
  }
  fake_pause <- function(seconds) { stopifnot(seconds == 1); waits <<- waits + 1L }
  fetch <- make_fetcher(transport_dir, request = fake_curl, pause = fake_pause)
  stopifnot(fetch("https://www.fsa.usda.gov/example", file.path(transport_dir, "saved.html"), "release"))
  log <- read_csv_text(file.path(transport_dir, "fetch_log.csv"))
  stopifnot(calls == 3L, waits == 2L, nrow(log) == 3L,
            identical(log$http_status, c("503", "503", "200")), all(as.numeric(log$bytes) > 0))
  # Exhaustion logs all three failed attempts and never saves an error body.
  failed_curl <- function(command, args, stdout, stderr) "503"
  failed_fetch <- make_fetcher(transport_dir, request = failed_curl, pause = function(seconds) NULL)
  failed_dest <- file.path(transport_dir, "failed.html")
  stopifnot(!failed_fetch("https://www.fsa.usda.gov/failure", failed_dest, "release"),
            !file.exists(failed_dest), nrow(read_csv_text(file.path(transport_dir, "fetch_log.csv"))) == 6L)
  pipeline_dir <- file.path(scratch, "fetch-pipeline")
  dir.create(file.path(pipeline_dir, "raw_html"), recursive = TRUE)
  cached_ks <- file.path(pipeline_dir, "raw_html", paste0(sitemap_ks$release_date, "_", sitemap_ks$slug, ".html"))
  stopifnot(file.copy(fixture, cached_ks))
  cached_hash <- tools::md5sum(cached_ks)
  request_calls <- character()
  # One listing candidate is also in a bare-host sitemap URL, to exercise
  # 'both' in the full crawl. All 36 index pages must be requested even though
  # the first already contains recent releases and the rest are empty.
  shared_link <- links[grepl("/usda-announces-payment-rates-harvest-fuel-relief-program-0$", links$url), ]
  stopifnot(nrow(shared_link) == 1L)
  shared_url <- sub("usda-announces-payment-rates-harvest-fuel-relief-program-0", "usda-boosts-example",
                    shared_link$url, fixed = TRUE)
  fake_fetch <- function(url, destination, kind) {
    request_calls <<- c(request_calls, url)
    if (kind == "sitemap_index") {
      file.copy(sitemap_index_fixture, destination)
    } else if (kind == "sitemap") {
      if (url == sitemap_urls[1]) {
        text <- paste(readLines(sitemap_fixture, warn = FALSE), collapse = "\n")
        text <- sub("</urlset>", paste0("<url><loc>", sub("www.", "", shared_url, fixed = TRUE),
                                       "</loc></url></urlset>"), text, fixed = TRUE)
        writeLines(text, destination)
      } else writeLines('<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9"/>', destination)
    } else if (kind == "listing") {
      text <- paste(readLines(listing_fixture, warn = FALSE), collapse = "\n")
      # One mixed boundary page must continue; next wholly old page stops.
      if (grepl("page=1$", url)) {
        text <- gsub("11-30-2026", "09-15-2026", text, fixed = TRUE)
        text <- gsub("2026-11-30", "2026-09-15", text, fixed = TRUE)
        text <- gsub("11-27-2026", "09-14-2026", text, fixed = TRUE)
        text <- gsub("2026-11-27", "2026-09-14", text, fixed = TRUE)
        text <- gsub("11-25-2026", "09-14-2026", text, fixed = TRUE)
        text <- gsub("2026-11-25", "2026-09-14", text, fixed = TRUE)
      } else if (grepl("page=2$", url)) {
        text <- gsub("11-(30|27|25)-2026", "09-13-2026", text)
        text <- gsub("2026-11-(30|27|25)", "2026-09-13", text)
      }
      text <- sub("usda-announces-payment-rates-harvest-fuel-relief-program-0", "usda-boosts-example", text, fixed = TRUE)
      writeLines(text, destination)
    } else file.copy(fixture, destination)
    TRUE
  }
  found <- fetch_state_releases(pipeline_dir, fetch = fake_fetch)
  stopifnot(all(sitemap_links$url %in% found$url), all(c("sitemap", "listing", "both") %in% found$source),
            found$source[found$url == sitemap_ks$url] == "sitemap",
            found$source[found$url == shared_url] == "both", !anyDuplicated(found$url),
            !sitemap_ks$url %in% request_calls, identical(tools::md5sum(cached_ks), cached_hash),
            length(list.files(file.path(pipeline_dir, "raw_html", "listing"))) == 3L,
            length(list.files(file.path(pipeline_dir, "raw_html", "sitemap"))) == 37L,
            all(sitemap_urls %in% request_calls), request_calls[1] == paste0(fsa_origin, "/sitemap.xml"),
            length(request_calls) == 1L + 36L + 3L + sum(found$candidate) - 1L,
            identical(read_csv_text(file.path(pipeline_dir, "listing_links.csv"))$source, found$source))
  request_calls <- character()
  fetch_state_releases(pipeline_dir, fetch = fake_fetch)
  stopifnot(length(request_calls) == 40L) # only index + 36 sitemaps + 3 listings
  # A hard cap or a broken pagination parameter must fail, never claim a
  # complete crawl. These use only the fake transport above.
  capped <- tryCatch(fetch_state_releases(file.path(scratch, "capped"), max_pages = 1L,
                                         fetch = fake_fetch), error = identity)
  stopifnot(inherits(capped, "error"), grepl("Hard cap reached", conditionMessage(capped)))
  repeated_fetch <- function(url, destination, kind) {
    if (kind == "listing") {
      file.copy(listing_fixture, destination)
      TRUE
    } else fake_fetch(url, destination, kind)
  }
  repeated <- tryCatch(fetch_state_releases(file.path(scratch, "repeated"), fetch = repeated_fetch), error = identity)
  stopifnot(inherits(repeated, "error"), grepl("Repeated listing page", conditionMessage(repeated)))
  failing_sitemap_fetch <- function(url, destination, kind) {
    if (kind == "sitemap" && url == sitemap_urls[2]) return(FALSE)
    fake_fetch(url, destination, kind)
  }
  failed_sitemap <- tryCatch(fetch_state_releases(file.path(scratch, "failed-sitemap"),
    fetch = failing_sitemap_fetch), error = identity)
  stopifnot(inherits(failed_sitemap, "error"),
    grepl("Sitemap page request failed", conditionMessage(failed_sitemap)))
  cat("PASS: mocked HTTP retries/logging/throttling, complete sitemap crawl, provenance, boundary listing crawl, cache skips and incomplete-discovery failures.\n")
  # Verify cleanup before reporting success (this path may be cloud-synced).
  unlink(scratch, recursive = TRUE)
  if (dir.exists(scratch)) unlink(scratch, recursive = TRUE)
  stopifnot(!dir.exists(scratch))
  cat("All offline tests passed. No network requests made.\n")
}

if (sys.nframe() == 0L) run_offline_tests()
