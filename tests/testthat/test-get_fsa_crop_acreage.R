# All files here are tiny synthetic fixtures, never the production data.
acreage_fixture <- function() {
  data.frame(crop_yr = c(2012, 2026, 2026), state = c("north dakota", "NORTH DAKOTA", "iowa"),
             planted_acres = c(1, 2, 3))
}

mock_acreage_cache <- function(env = parent.frame()) {
  cache <- tempfile("acreage-cache-")
  dir.create(cache)
  testthat::local_mocked_bindings(acreage_cache_dir = function() cache, .package = "rfsa", .env = env)
  cache
}

cache_acreage_fixture <- function(cache, tag, fixture = acreage_fixture()) {
  dir.create(file.path(cache, tag), recursive = TRUE)
  saveRDS(fixture, file.path(cache, tag, "fsaCropAcreage.rds"))
}

test_that("release selection defaults to current rows and combines with year and state", {
  cache <- mock_acreage_cache()
  on.exit(unlink(cache, recursive = TRUE), add = TRUE)
  fixture <- data.frame(
    crop_yr = c(2025, 2025, 2025, 2025, 2026),
    state = c("north dakota", "iowa", "north dakota", "iowa", "north dakota"),
    planted_acres = c(10, 20, 12, 24, 15),
    release_date = as.Date(c("2025-09-01", "2025-09-01", "2026-01-01",
                             "2026-01-01", "2026-11-01")),
    current_release = c(FALSE, FALSE, TRUE, TRUE, TRUE)
  )
  cache_acreage_fixture(cache, "acreage-2026-12-01", fixture)
  local_mocked_bindings(acreage_release_tags = function() stop("network called"),
                        acreage_download = function(...) stop("network called"), .package = "rfsa")

  current <- dplyr::as_tibble(fixture[fixture$current_release, ])
  expect_equal(get_fsa_crop_acreage(version = "2026-12-01"), current)
  expect_equal(get_fsa_crop_acreage(version = "2026-12-01", releases = "current"), current)
  expect_equal(get_fsa_crop_acreage(version = "2026-12-01", releases = "all"),
               dplyr::as_tibble(fixture))
  expect_equal(get_fsa_crop_acreage(year = 2025, state = "ND", version = "2026-12-01")$planted_acres,
               12)
  expect_equal(get_fsa_crop_acreage(year = 2025, state = "ND", version = "2026-12-01",
                                  releases = "all")$planted_acres, c(10, 12))
  expect_error(get_fsa_crop_acreage(releases = "invalid"), "'arg' should be one of")
})

test_that("current selection leaves legacy fixtures without a release flag unfiltered", {
  cache <- mock_acreage_cache()
  on.exit(unlink(cache, recursive = TRUE), add = TRUE)
  cache_acreage_fixture(cache, "acreage-2026-11-19")
  local_mocked_bindings(acreage_release_tags = function() stop("network called"),
                        acreage_download = function(...) stop("network called"), .package = "rfsa")
  expect_equal(get_fsa_crop_acreage(version = "2026-11-19"), dplyr::as_tibble(acreage_fixture()))
  expect_equal(get_fsa_crop_acreage(version = "2026-11-19", releases = "all"),
               dplyr::as_tibble(acreage_fixture()))
})

test_that("release discovery excludes other releases and sorts dates, once per session", {
  calls <- 0L
  local_mocked_bindings(gh = function(...) {
    calls <<- calls + 1L
    lapply(c("program", "acreage-2026-01-01", "acreage-2026-11-19", "acreage-bad"),
           function(tag) list(tag_name = tag))
  }, .package = "gh")
  memoise::forget(rfsa:::acreage_release_tags)
  on.exit(memoise::forget(rfsa:::acreage_release_tags))
  expect_equal(rfsa:::acreage_release_tags(), c("acreage-2026-11-19", "acreage-2026-01-01"))
  expect_equal(rfsa:::acreage_release_tags(), c("acreage-2026-11-19", "acreage-2026-01-01"))
  expect_equal(calls, 1L)
})

test_that("latest resolves by date, downloads once, and supports named cached versions", {
  cache <- mock_acreage_cache()
  on.exit(unlink(cache, recursive = TRUE), add = TRUE)
  downloads <- character()
  local_mocked_bindings(
    acreage_release_tags = function() c("acreage-2026-11-19", "acreage-2026-01-01"),
    acreage_download = function(tag, dest) {
      downloads <<- c(downloads, tag)
      saveRDS(acreage_fixture(), file.path(dest, "fsaCropAcreage.rds"))
    }, .package = "rfsa")
  expect_s3_class(get_fsa_crop_acreage(), "tbl_df")
  expect_equal(downloads, "acreage-2026-11-19")
  local_mocked_bindings(acreage_release_tags = function() stop("network called"),
                        acreage_download = function(...) stop("network called"), .package = "rfsa")
  expect_equal(nrow(get_fsa_crop_acreage(version = "2026-11-19")), 3L)
  expect_equal(nrow(get_fsa_crop_acreage(version = "acreage-2026-11-19")), 3L)
  expect_message(expect_equal(nrow(get_fsa_crop_acreage()), 3L), "using cached version acreage-2026-11-19")
})

test_that("offline discovery lists cached tags and errors clearly without cache", {
  cache <- mock_acreage_cache()
  on.exit(unlink(cache, recursive = TRUE), add = TRUE)
  local_mocked_bindings(acreage_release_tags = function() stop("offline"), .package = "rfsa")
  expect_error(get_fsa_crop_acreage(), "no versions are cached")
  cache_acreage_fixture(cache, "acreage-2026-01-01")
  cache_acreage_fixture(cache, "acreage-2026-11-19")
  expect_message(versions <- list_crop_acreage_versions(), "showing cached")
  expect_equal(versions$version, c("acreage-2026-11-19", "acreage-2026-01-01"))
  expect_true(all(versions$cached))
  expect_true(all(is.na(versions$available)))
  expect_message(get_fsa_crop_acreage(), "using cached version acreage-2026-11-19")
})

test_that("failed and unreadable downloads leave existing cache intact", {
  cache <- mock_acreage_cache()
  on.exit(unlink(cache, recursive = TRUE), add = TRUE)
  cache_acreage_fixture(cache, "acreage-2026-01-01")
  local_mocked_bindings(acreage_release_tags = function() "acreage-2026-11-19",
    acreage_download = function(tag, dest) {
      writeLines("incomplete", file.path(dest, "fsaCropAcreage.rds"))
      stop("download interrupted")
    }, .package = "rfsa")
  expect_error(get_fsa_crop_acreage(version = "2026-11-19"), "download interrupted")
  expect_equal(readRDS(file.path(cache, "acreage-2026-01-01", "fsaCropAcreage.rds")), acreage_fixture())
  expect_false(file.exists(file.path(cache, "acreage-2026-11-19", "fsaCropAcreage.rds")))
  local_mocked_bindings(acreage_download = function(tag, dest) {
    writeLines("incomplete", file.path(dest, "fsaCropAcreage.rds"))
  }, .package = "rfsa")
  expect_error(get_fsa_crop_acreage(version = "2026-11-19"), "unknown input format|error reading")
  expect_false(file.exists(file.path(cache, "acreage-2026-11-19", "fsaCropAcreage.rds")))
  local_mocked_bindings(acreage_download = function(tag, dest) {
    saveRDS("not a table", file.path(dest, "fsaCropAcreage.rds"))
  }, .package = "rfsa")
  expect_error(get_fsa_crop_acreage(version = "2026-11-19"), "must be a data frame")
  expect_false(file.exists(file.path(cache, "acreage-2026-11-19", "fsaCropAcreage.rds")))
  expect_length(list.files(file.path(cache, "acreage-2026-11-19")), 0)
})

test_that("unknown tags name available versions and filters normalize state input", {
  cache <- mock_acreage_cache()
  on.exit(unlink(cache, recursive = TRUE), add = TRUE)
  cache_acreage_fixture(cache, "acreage-2026-11-19")
  local_mocked_bindings(acreage_release_tags = function() "acreage-2026-11-19", .package = "rfsa")
  expect_error(get_fsa_crop_acreage(version = "2025-01-01"), "Available versions: acreage-2026-11-19")
  expect_error(get_fsa_crop_acreage(version = "../bad"), "Invalid acreage version")
  for (state in list("North Dakota", "north dakota", "ND", "nd", "38", 38)) {
    out <- get_fsa_crop_acreage(year = 2026, state = state, version = "2026-11-19")
    expect_equal(out$planted_acres, 2)
  }
  expect_equal(nrow(get_fsa_crop_acreage(year = c(2012, 2026), version = "2026-11-19")), 3L)
  expect_error(get_fsa_crop_acreage(state = "bad", version = "2026-11-19"), "not valid")
  versions <- list_crop_acreage_versions()
  expect_true(versions$available)
  expect_true(versions$cached)
})

test_that("successful downloads prune only the oldest cached tags", {
  cache <- mock_acreage_cache()
  on.exit(unlink(cache, recursive = TRUE), add = TRUE)
  for (month in 1:8) cache_acreage_fixture(cache, sprintf("acreage-2026-%02d-01", month))
  local_mocked_bindings(acreage_release_tags = function() "acreage-2026-11-19",
    acreage_download = function(tag, dest) {
      saveRDS(acreage_fixture(), file.path(dest, "fsaCropAcreage.rds"))
    }, .package = "rfsa")
  get_fsa_crop_acreage()
  expect_length(rfsa:::acreage_cached_tags(), 7)
  expect_false(dir.exists(file.path(cache, "acreage-2026-01-01")))
  expect_true(file.exists(file.path(cache, "acreage-2026-11-19", "fsaCropAcreage.rds")))
})


test_that("old pinned downloads stay cached alongside the newest other tags", {
  cache <- mock_acreage_cache()
  on.exit(unlink(cache, recursive = TRUE), add = TRUE)
  for (month in 2:8) cache_acreage_fixture(cache, sprintf("acreage-2026-%02d-01", month))
  local_mocked_bindings(acreage_release_tags = function() "acreage-2026-01-01",
    acreage_download = function(tag, dest) {
      saveRDS(acreage_fixture(), file.path(dest, "fsaCropAcreage.rds"))
    }, .package = "rfsa")
  expect_equal(get_fsa_crop_acreage(version = "2026-01-01"), dplyr::as_tibble(acreage_fixture()))
  expect_equal(rfsa:::acreage_cached_tags(),
               sprintf("acreage-2026-%02d-01", c(8:3, 1)))
  local_mocked_bindings(acreage_release_tags = function() stop("network called"),
                        acreage_download = function(...) stop("network called"), .package = "rfsa")
  expect_equal(get_fsa_crop_acreage(version = "2026-01-01"), dplyr::as_tibble(acreage_fixture()))
})

test_that("latest falls back to the newest cache on download or read failure", {
  cache <- mock_acreage_cache()
  on.exit(unlink(cache, recursive = TRUE), add = TRUE)
  cache_acreage_fixture(cache, "acreage-2026-01-01")
  cache_acreage_fixture(cache, "acreage-2026-06-01")
  local_mocked_bindings(acreage_release_tags = function() "acreage-2026-11-19",
    acreage_download = function(tag, dest) stop("download interrupted"), .package = "rfsa")
  expect_message(out <- get_fsa_crop_acreage(),
                 "download interrupted; using cached version acreage-2026-06-01")
  expect_equal(out, dplyr::as_tibble(acreage_fixture()))
  local_mocked_bindings(acreage_download = function(tag, dest) {
    writeLines("incomplete", file.path(dest, "fsaCropAcreage.rds"))
  }, .package = "rfsa")
  expect_message(out <- get_fsa_crop_acreage(),
                 "(unknown input format|error reading).*using cached version acreage-2026-06-01")
  expect_equal(out, dplyr::as_tibble(acreage_fixture()))
  expect_false(file.exists(file.path(cache, "acreage-2026-11-19", "fsaCropAcreage.rds")))
  expect_length(list.files(file.path(cache, "acreage-2026-11-19")), 0)

  unlink(file.path(cache, c("acreage-2026-01-01", "acreage-2026-06-01")), recursive = TRUE)
  expect_error(get_fsa_crop_acreage(), "unknown input format|error reading")
  local_mocked_bindings(acreage_download = function(tag, dest) stop("download interrupted"),
                        .package = "rfsa")
  expect_error(get_fsa_crop_acreage(), "download interrupted")
})
