#' Download FSA county-level acreage for all crops
#'
#' Releases are immutable snapshots named `acreage-YYYY-MM-DD`. The newest
#' acreage date is used for `"latest"`, independently of GitHub's latest release.
#' Downloads are cached per tag; the current tag and six newest other cached
#' tags are retained. If release discovery or downloading fails, `"latest"`
#' uses the newest cached tag with a message.
#'
#' Versions from `acreage-2026-11-10` onward contain FSA's in-season releases
#' for each crop year (several per year). A copy of `acreage-2026-11-10` cached
#' before 2026-12-04 holds only the final release for each crop year; delete it
#' from the cache directory to download the full version. By default, only the latest release for each crop year
#' is returned. Summing acres with `releases = "all"` double counts unless
#' grouped by `release_date`.
#'
#' Coverage begins in 2012, with the final release for that year in January 2013.
#' FSA's Not Planted category was available in 2011 and 2012 only; its values
#' are preserved without reallocating them to planted acres. This affects
#' comparisons of planted acreage and covered-commodity shares across years.
#'
#' @param year Optional crop year or vector of crop years, matched to `crop_yr`.
#' @param state Optional state name, abbreviation, or numeric FIPS code.
#' @param version `"latest"`, a date (`"YYYY-MM-DD"`), or a full acreage tag.
#' @param releases `"current"` (default) returns rows flagged `current_release`;
#'   `"all"` returns every release. If `current_release` is absent, `"current"`
#'   returns the data without filtering releases.
#' @return A tibble of all-crop acreage, retaining the source columns. These
#'   include numeric `fips`, `state_cd`, `county_cd`, `crop_cd`, and `crop_yr`;
#'   character `state`, `county`, `crop`, `fsa_crop_type`, `intended_use`, and
#'   `irrigation_practice`; numeric `planted_acres`, `volunteer_acres`,
#'   `failed_acres`, `prevented_acres`, `not_planted_acres`, and
#'   `planted_and_failed_acres`; Date `release_date`, numeric `release_month`,
#'   `release_yr`, `release_day`, and logical `current_release` and
#'   `covered_commodity`. State names retain source casing. RMA codes are
#'   added only in the bundled [fsaCropAcreageCC] dataset.
#' @export
#' @examples
#' \dontrun{
#' get_fsa_crop_acreage(year = 2026, state = "ND")
#' get_fsa_crop_acreage(year = 2025, releases = "all")
#' get_fsa_crop_acreage(version = "2026-11-10")
#' }
get_fsa_crop_acreage <- function(year = NULL, state = NULL, version = "latest",
                               releases = c("current", "all")) {
  releases <- match.arg(releases)
  if (!is.character(version) || length(version) != 1L || is.na(version)) {
    stop("version must be 'latest', YYYY-MM-DD, or acreage-YYYY-MM-DD.")
  }
  if (version == "latest") {
    remote <- tryCatch(acreage_release_tags(), error = function(e) NULL)
    if (is.null(remote)) {
      cached <- acreage_cached_tags()
      if (!length(cached)) stop("Cannot list acreage releases and no versions are cached.")
      tag <- cached[1L]
      message("Cannot list acreage releases; using cached version ", tag, ".")
    } else {
      if (!length(remote)) stop("No acreage releases available. Available versions: none.")
      tag <- remote[1L]
    }
  } else {
    tag <- if (startsWith(version, "acreage-")) version else paste0("acreage-", version)
    if (!length(acreage_sort_tags(tag))) stop("Invalid acreage version: ", version)
  }

  path <- file.path(acreage_cache_dir(), tag, "fsaCropAcreage.rds")
  if (!file.exists(path)) {
    value <- tryCatch({
      available <- tryCatch(acreage_release_tags(), error = function(e) {
        stop("Cannot discover acreage version ", tag, ". Available cached versions: ",
             paste(acreage_cached_tags(), collapse = ", "), ". ", conditionMessage(e))
      })
      if (!tag %in% available) {
        stop("Acreage version ", tag, " is unavailable. Available versions: ",
             if (length(available)) paste(available, collapse = ", ") else "none", ".")
      }
      dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
      staging <- tempfile("download-", tmpdir = dirname(path))
      dir.create(staging)
      on.exit(unlink(staging, recursive = TRUE), add = TRUE)
      acreage_download(tag, staging)
      downloaded <- file.path(staging, "fsaCropAcreage.rds")
      value <- readRDS(downloaded)
      if (!is.data.frame(value)) stop("Downloaded acreage must be a data frame.")
      if (!file.rename(downloaded, path)) stop("Could not move acreage download into cache.")
      other <- setdiff(acreage_cached_tags(), tag)
      old <- setdiff(other, utils::head(other, acreage_keep_n()))
      unlink(file.path(acreage_cache_dir(), old), recursive = TRUE)
      value
    }, error = function(e) {
      cached <- acreage_cached_tags()
      if (version != "latest" || !length(cached)) stop(e)
      fallback <- cached[1L]
      message("Cannot load acreage version ", tag, ": ", conditionMessage(e),
              "; using cached version ", fallback, ".")
      readRDS(file.path(acreage_cache_dir(), fallback, "fsaCropAcreage.rds"))
    })
  } else {
    value <- readRDS(path)
  }
  value <- dplyr::as_tibble(value)
  if (releases == "current" && "current_release" %in% names(value)) {
    value <- dplyr::filter(value, .data$current_release)
  }
  if (!is.null(year)) value <- dplyr::filter(value, .data$crop_yr %in% year)
  if (!is.null(state)) {
    state_name <- acreage_state_name(state)
    value <- dplyr::filter(value, tolower(.data$state) %in% tolower(state_name))
  }
  value
}

#' List available FSA acreage versions
#'
#' Release discovery is memoised for the session. Only immutable acreage tags
#' are listed, newest date first. Cached versions remain listed while offline.
#' @return A tibble with `version` (full tag), `date` (Date), `available`
#'   (on GitHub), and `cached` (stored locally). While offline, `available` is NA.
#' @export
list_crop_acreage_versions <- function() {
  remote <- tryCatch(acreage_release_tags(), error = function(e) NULL)
  cached <- acreage_cached_tags()
  tags <- acreage_sort_tags(c(remote, cached))
  if (is.null(remote)) message("Cannot list acreage releases; showing cached versions.")
  dplyr::tibble(version = tags, date = as.Date(sub("^acreage-", "", tags)),
                available = if (is.null(remote)) rep(NA, length(tags)) else tags %in% remote,
                cached = tags %in% cached)
}

acreage_cache_dir <- function() {
  file.path(tools::R_user_dir("rfsa", "cache"), "acreage")
}

acreage_keep_n <- function() 6L

acreage_sort_tags <- function(tags) {
  tags <- unique(tags[grepl("^acreage-[0-9]{4}-[0-9]{2}-[0-9]{2}$", tags)])
  dates <- suppressWarnings(as.Date(sub("^acreage-", "", tags), format = "%Y-%m-%d"))
  sort(tags[!is.na(dates)], decreasing = TRUE)
}

acreage_cached_tags <- function() {
  dirs <- list.dirs(acreage_cache_dir(), recursive = FALSE, full.names = TRUE)
  acreage_sort_tags(basename(dirs[file.exists(file.path(dirs, "fsaCropAcreage.rds"))]))
}

acreage_release_tags <- memoise::memoise(function() {
  releases <- gh::gh("GET /repos/{owner}/{repo}/releases", owner = "dylan-turner25",
                     repo = "rfsa", .limit = Inf)
  # gh paginates if necessary; unrelated payment/program releases are excluded.
  acreage_sort_tags(vapply(releases, function(x) x$tag_name, character(1)))
})

acreage_download <- function(tag, dest) {
  piggyback::pb_download(file = "fsaCropAcreage.rds", repo = "dylan-turner25/rfsa",
                        tag = tag, dest = dest)
}

acreage_state_name <- function(state) {
  if (length(state) != 1L || is.na(state)) stop("Supply one valid state.")
  state <- valid_state(state)
  index <- match(tolower(state), tolower(datasets::state.abb))
  if (!is.na(index)) return(datasets::state.name[index])
  index <- match(tolower(state), tolower(datasets::state.name))
  if (!is.na(index)) return(datasets::state.name[index])
  code <- sprintf("%02d", as.numeric(state))
  datasets::state.name[match(code, usmap::fips(state = datasets::state.name))]
}
