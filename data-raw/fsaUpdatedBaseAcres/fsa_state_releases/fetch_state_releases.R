# NETWORK ENTRY POINT. Do not run in the coder's network-free sandbox.
# From the package root: Rscript --vanilla data-raw/fsaUpdatedBaseAcres/fsa_state_releases/fetch_state_releases.R
source("data-raw/fsaUpdatedBaseAcres/fsa_state_releases/state_release_helpers.R")

make_fetcher <- function(directory, request = system2, pause = Sys.sleep) {
  log_path <- file.path(directory, "fetch_log.csv")
  requested <- FALSE
  ua <- "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/131.0.0.0 Safari/537.36"
  function(url, destination, kind) {
    dir.create(dirname(destination), recursive = TRUE, showWarnings = FALSE)
    for (attempt in seq_len(3L)) { # initial attempt plus two retries
      if (requested) pause(1)
      requested <<- TRUE
      tmp <- tempfile(".fetch-", tmpdir = dirname(destination))
      err <- paste0(tmp, ".stderr")
      args <- c("-sL", "--max-time", "60", "-A", shQuote(ua),
                "-w", shQuote("%{http_code}"), shQuote(url), "-o", shQuote(tmp))
      result <- tryCatch(suppressWarnings(request("curl", args, stdout = TRUE, stderr = err)),
                         error = identity)
      exit_status <- if (inherits(result, "error")) 127L else attr(result, "status")
      if (is.null(exit_status)) exit_status <- 0L
      status <- if (inherits(result, "error")) "000" else trimws(paste(result, collapse = ""))
      if (!grepl("^[0-9]{3}$", status)) status <- "000"
      bytes <- if (file.exists(tmp)) unname(file.info(tmp)$size) else 0
      error <- if (inherits(result, "error")) conditionMessage(result) else if (file.exists(err)) {
        paste(readLines(err, warn = FALSE), collapse = " ")
      } else ""
      success <- exit_status == 0L && as.integer(status) >= 200L && as.integer(status) < 300L && bytes > 0
      entry <- data.frame(requested_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
        kind = kind, url = url, destination = destination, attempt = attempt,
        http_status = status, bytes = bytes, curl_exit_status = exit_status,
        success = success, error = error, stringsAsFactors = FALSE)
      exists <- file.exists(log_path)
      write.table(entry, log_path, sep = ",", row.names = FALSE, col.names = !exists,
                  append = exists, quote = TRUE, na = "", fileEncoding = "UTF-8")
      unlink(err)
      if (success) {
        if (!file.rename(tmp, destination)) {
          unlink(tmp)
          stop("Could not save download: ", destination)
        }
        return(TRUE)
      }
      unlink(tmp)
    }
    FALSE
  }
}

fetch_state_releases <- function(directory = state_release_dir, max_pages = 150L,
                                 cutoff = as.Date("2026-09-15"), fetch = NULL) {
  if (max_pages < 1L || max_pages > 150L) stop("max_pages must be between 1 and 150")
  if (is.null(fetch)) {
    if (!nzchar(Sys.which("curl"))) stop("curl executable is required")
    fetch <- make_fetcher(directory)
  }
  dir.create(file.path(directory, "raw_html", "listing"), recursive = TRUE, showWarnings = FALSE)
  sitemap_dir <- file.path(directory, "raw_html", "sitemap")
  dir.create(sitemap_dir, recursive = TRUE, showWarnings = FALSE)
  pages <- downloaded <- cached <- failures <- 0L
  sitemap_pages <- 0L
  reached_cutoff <- FALSE
  errors <- character()
  links <- empty_links()
  save_links <- function() write_csv(links, file.path(directory, "listing_links.csv"))
  # Read the complete index on every run: a listing cutoff says nothing about
  # sitemap order, and old lastmod values do not determine release dates.
  index_url <- paste0(fsa_origin, "/sitemap.xml")
  index_dest <- file.path(sitemap_dir, "index.xml")
  sitemap_urls <- character()
  if (!fetch(index_url, index_dest, "sitemap_index")) {
    failures <- failures + 1L
    errors <- c(errors, paste("Sitemap index request failed after three attempts:", index_url))
  } else {
    parsed_index <- tryCatch(parse_sitemap_index(index_dest), error = identity)
    if (inherits(parsed_index, "error")) {
      failures <- failures + 1L
      errors <- c(errors, conditionMessage(parsed_index))
    } else sitemap_urls <- parsed_index
  }
  for (url in sitemap_urls) {
    page <- as.integer(sub("^.*page=", "", url))
    dest <- file.path(sitemap_dir, sprintf("page_%03d.xml", page))
    if (!fetch(url, dest, "sitemap")) {
      failures <- failures + 1L
      errors <- c(errors, paste("Sitemap page request failed after three attempts:", url))
      next
    }
    sitemap_pages <- sitemap_pages + 1L
    parsed <- tryCatch(parse_sitemap_page(dest, cutoff), error = identity)
    if (inherits(parsed, "error")) {
      failures <- failures + 1L
      errors <- c(errors, paste(url, conditionMessage(parsed)))
      next
    }
    links <- merge_release_links(rbind(links, parsed))
    save_links()
  }
  # The listing remains a secondary source, including titles not in sitemaps.
  seen_pages <- character()
  for (page in seq.int(0L, max_pages - 1L)) {
    url <- paste0(fsa_origin, "/news-events/news?page=", page)
    dest <- file.path(directory, "raw_html", "listing", sprintf("page_%03d.html", page))
    if (!fetch(url, dest, "listing")) {
      failures <- failures + 1L
      errors <- c(errors, paste("Listing request failed after three attempts:", url))
      break
    }
    pages <- pages + 1L
    parsed <- tryCatch(parse_listing(dest), error = identity)
    if (inherits(parsed, "error")) {
      failures <- failures + 1L
      errors <- c(errors, conditionMessage(parsed))
      break
    }
    signature <- paste(sort(parsed$url), collapse = "|")
    if (signature %in% seen_pages) {
      failures <- failures + 1L
      errors <- c(errors, paste("Repeated listing page; pagination may be ignored at page", page))
      break
    }
    seen_pages <- c(seen_pages, signature)
    recent <- parsed[as.Date(parsed$release_date) >= cutoff, , drop = FALSE]
    recent$page <- rep.int(page, nrow(recent))
    links <- merge_release_links(rbind(links, recent))
    save_links()
    if (listing_before_cutoff(parsed, cutoff)) {
      reached_cutoff <- TRUE
      break
    }
  }
  save_links()
  candidates <- links[links$candidate, , drop = FALSE]
  for (i in seq_len(nrow(candidates))) {
    dest <- file.path(directory, "raw_html", paste0(candidates$release_date[i], "_", candidates$slug[i], ".html"))
    if (file.exists(dest) && file.info(dest)$size > 0) {
      cached <- cached + 1L
      next
    }
    if (fetch(candidates$url[i], dest, "release")) downloaded <- downloaded + 1L else failures <- failures + 1L
  }
  if (!length(errors) && !reached_cutoff) {
    errors <- paste("Hard cap reached before a whole page predates", cutoff,
                    "-- listing discovery is incomplete")
  }
  cat(sprintf("Sitemap pages read: %d/%d; listing pages walked: %d; links found (since %s): %d; candidates downloaded: %d; already cached: %d; failures: %d\n",
              sitemap_pages, length(sitemap_urls), pages, cutoff, nrow(links), downloaded, cached, failures))
  cat(sprintf("Link sources: sitemap=%d; listing=%d; both=%d.\n", sum(links$source == "sitemap"),
              sum(links$source == "listing"), sum(links$source == "both")))
  if (length(errors)) stop(paste(unique(errors), collapse = "\n"), call. = FALSE)
  if (failures > 0L) stop("Some release downloads failed; see fetch_log.csv and rerun", call. = FALSE)
  invisible(links)
}

if (sys.nframe() == 0L) fetch_state_releases()
