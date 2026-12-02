# OFFLINE ENTRY POINT. Fetch first; fixtures are exercised by tests_offline.R.
source("data-raw/fsaUpdatedBaseAcres/fsa_state_releases/state_release_helpers.R")

parse_state_releases <- function(directory = state_release_dir) {
  files <- sort(list.files(file.path(directory, "raw_html"), pattern = "\\.html?$",
                           full.names = TRUE, recursive = FALSE, ignore.case = TRUE))
  if (!length(files)) stop("No release HTML in raw_html/. Run the fetch script first.")
  output <- file.path(directory, "fsa_state_additional_base_2026.csv")
  # A failed run must not leave a prior accepted table looking current.
  if (file.exists(output)) unlink(output)
  log_path <- file.path(directory, "fetch_log.csv")
  fetch_log <- if (file.exists(log_path)) read_csv_text(log_path) else NULL
  results <- lapply(files, function(path) {
    retrieved <- NULL
    if (!is.null(fetch_log)) {
      ok <- fetch_log$success == "TRUE" & basename(fetch_log$destination) == basename(path)
      hits <- which(!is.na(ok) & ok)
      if (length(hits)) retrieved <- substr(tail(fetch_log$requested_at[hits], 1), 1, 10)
    }
    tryCatch(parse_release(path, retrieved), error = function(e) {
      list(figures = empty_figures(), title = NA_character_, release_date = NA_character_,
           source_url = NA_character_, retrieved = retrieved, analysis = list(),
           reason = paste("HTML_parse_error:", conditionMessage(e)), review_required = TRUE)
    })
  })
  figures <- bind_rows_or_empty(lapply(results, `[[`, "figures"), empty_figures())
  unparsed <- data.frame(file = character(), title = character(), release_date = character(),
    source_url = character(), review_required = logical(), reason = character(),
    sentences = character(), stringsAsFactors = FALSE)
  audit <- data.frame(file = character(), source_url = character(), sentence = character(),
    states = character(), number_count = integer(), as_printed = character(),
    status = character(), reason = character(), stringsAsFactors = FALSE)
  for (i in seq_along(results)) {
    r <- results[[i]]
    if (nzchar(r$reason)) {
      unparsed <- rbind(unparsed, data.frame(file = basename(files[i]), title = r$title,
        release_date = r$release_date, source_url = r$source_url,
        review_required = r$review_required, reason = r$reason,
        sentences = paste(vapply(r$analysis, `[[`, character(1), "sentence"), collapse = " | "),
        stringsAsFactors = FALSE))
    }
    for (a in r$analysis) {
      audit <- rbind(audit, data.frame(file = basename(files[i]), source_url = r$source_url,
        sentence = a$sentence, states = paste(a$states, collapse = "; "),
        number_count = length(a$numbers),
        as_printed = paste(vapply(a$numbers, `[[`, character(1), "as_printed"), collapse = " | "),
        status = a$status, reason = a$reason, stringsAsFactors = FALSE))
    }
  }
  write_csv(unparsed, file.path(directory, "unparsed_releases.csv"))
  write_csv(audit, file.path(directory, "base_acre_sentences.csv"))
  duplicate <- duplicated(figures$state) | duplicated(figures$state, fromLast = TRUE)
  duplicates <- figures[duplicate, , drop = FALSE]
  write_csv(duplicates, file.path(directory, "duplicate_state_releases.csv"))
  if (nrow(duplicates)) {
    conflicting <- vapply(split(duplicates, duplicates$state), function(x) {
      quantities <- lapply(x$as_printed, parse_printed_number)
      length(unique(x$fsa_new_base_acres)) > 1L || length(unique(x$precision)) > 1L ||
        length(unique(vapply(quantities, `[[`, character(1), "qualifier"))) > 1L ||
        length(unique(vapply(quantities, `[[`, numeric(1), "printed_resolution"))) > 1L
    }, logical(1))
    if (any(conflicting)) {
      stop("Conflicting figures/precision/qualifier/printed resolution for state(s): ", paste(names(conflicting)[conflicting], collapse = ", "),
           ". See duplicate_state_releases.csv; accepted output was not written.", call. = FALSE)
    }
    message("Identical state figures repeated across releases; kept first by filename, all copies in duplicate_state_releases.csv")
    figures <- figures[!duplicated(figures$state), , drop = FALSE]
  }
  figures <- figures[order(figures$state_fips), , drop = FALSE]
  write_csv(figures, output)
  cat(sprintf("Parsed %d release files: %d accepted states, %d unparsed releases (%d require manual review).\n",
              length(files), nrow(figures), nrow(unparsed), sum(unparsed$review_required)))
  cat(sprintf("Printed state figures sum to %.2f acres (includes rounded figures and lower bounds).\n",
              sum(figures$fsa_new_base_acres)))
  if (any(unparsed$review_required)) warning("Review required: see unparsed_releases.csv; affected releases were excluded", call. = FALSE)
  invisible(figures)
}

if (sys.nframe() == 0L) parse_state_releases()
