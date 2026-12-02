s1_bench_rows <- function() {
  data("fsaUpdatedBaseAcres", package = "rfsa", envir = environment())
  fsaUpdatedBaseAcres[fsaUpdatedBaseAcres$scenario == "s1_bench", ]
}

test_that("s1_bench is the default scenario", {
  expect_identical(formals(calc_arc_plc_payments)$base_acre_scenario, "s1_bench")
})

test_that("s1_bench totals 30 million acres with valid, unique keys", {
  b <- s1_bench_rows()
  expect_gt(nrow(b), 0)
  expect_equal(sum(b$additional_base_acres), 30e6, tolerance = 1e-9)
  expect_true(all(is.finite(b$additional_base_acres) & b$additional_base_acres > 0))
  expect_false(anyNA(b$fips) || anyNA(b$crop))
  expect_equal(anyDuplicated(b[c("fips", "crop")]), 0)
})

test_that("every s1_bench county-crop has a 2026 panel row", {
  b <- s1_bench_rows()
  data("fsaArcPlcData", package = "rfsa", envir = environment())
  keep <- !is.na(fsaArcPlcData$program_year) & fsaArcPlcData$program_year == 2026
  panel <- unique(fsaArcPlcData[keep, c("fips", "crop")])
  panel$fips <- as.numeric(panel$fips)
  missing <- dplyr::anti_join(b, panel, by = c("fips", "crop"))
  expect_equal(nrow(missing), 0)
})

test_that("s1_bench matches FSA's exact state figures and lower bounds", {
  path <- test_path("..", "..", "data-raw", "fsaUpdatedBaseAcres", "fsa_state_releases",
                    "fsa_state_additional_base_2026.csv")
  skip_if_not(file.exists(path), "state figures file is only in the source tree")
  targets <- utils::read.csv(path, colClasses = c(state_fips = "character"))
  b <- s1_bench_rows()
  totals <- stats::aggregate(additional_base_acres ~ st,
                             data = transform(b, st = sprintf("%02d", as.integer(fips) %/% 1000L)),
                             FUN = sum)
  expect_equal(nrow(targets), 44)
  m <- merge(targets, totals, by.x = "state_fips", by.y = "st", all.x = TRUE)
  m$additional_base_acres[is.na(m$additional_base_acres)] <- 0
  exact <- m[m$precision == "exact", ]
  expect_equal(nrow(exact), 31)
  expect_equal(exact$additional_base_acres, exact$fsa_new_base_acres, tolerance = 1e-9)
  bound <- m[m$precision == "lower_bound", ]
  expect_equal(nrow(bound), 2)
  expect_true(all(bound$additional_base_acres >= bound$fsa_new_base_acres - 1e-6))
  rounded <- m[m$precision == "rounded", ]
  expect_equal(nrow(rounded), 11)
  ratio <- rounded$additional_base_acres / rounded$fsa_new_base_acres
  expect_lt(max(ratio) - min(ratio), 1e-9)
  # The common adjustment is a small trim, not a wholesale rescale.
  expect_true(all(abs(ratio - 1) < 0.10))
})

dropped_warnings <- function(scenario) {
  msgs <- character()
  withCallingHandlers(
    calc_arc_plc_payments(program_year = 2026, aggregate_level = "none",
                          updated_base_acres = TRUE, base_acre_scenario = scenario),
    warning = function(w) {
      msgs <<- c(msgs, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
  grep("no 2026 panel row", msgs, value = TRUE)
}

test_that("the default scenario drops no additional base in 2026", {
  # Positive control: s1 has county-crops off the 2026 panel, so the same
  # pattern must match its warning. Guards against a wording change.
  expect_gt(length(dropped_warnings("s1")), 0)
  expect_length(dropped_warnings("s1_bench"), 0)
})
