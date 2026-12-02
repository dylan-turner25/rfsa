# Keep the static guard outside the runtime skips: it must always run.
rfsa_source_files <- function(source_dir) {
  list.files(source_dir, pattern = "\\.([RrSs]|q)$", full.names = TRUE,
             recursive = TRUE)
}

rfsa_source_dir <- function(test_dir = test_path()) {
  root <- normalizePath(file.path(test_dir, "..", ".."), mustWork = TRUE)
  # Trust only the test's own source root or R CMD check's retained sources.
  # Directory checks with --output elsewhere may lack 00_pkg_src and skip.
  # A sibling rfsa checkout could be stale and must never be used.
  roots <- c(root, file.path(root, "00_pkg_src", "rfsa"))
  for (candidate in roots) {
    description <- file.path(candidate, "DESCRIPTION")
    source_dir <- file.path(candidate, "R")
    if (file.exists(description) &&
        identical(unname(read.dcf(description, fields = "Package")[1L]), "rfsa") &&
        length(rfsa_source_files(source_dir))) {
      return(normalizePath(source_dir))
    }
  }
  skip(paste0("rfsa R sources unavailable; static data() guard skipped. Searched: ",
              paste(file.path(roots, "R"), collapse = ", ")))
}

unqualified_rfsa_data_calls <- function(source_dir) {
  files <- rfsa_source_files(source_dir)
  if (!length(files)) stop("No R source files found in ", source_dir)

  is_name <- function(x, name) identical(x, as.name(name)) || identical(x, name)
  violations <- character()
  for (file in files) {
    tree <- parse(file = file, keep.source = TRUE)
    nodes <- utils::getParseData(tree, includeText = TRUE)

    # Each opening parenthesis points to its enclosing expression. Inspect
    # those expressions as calls, including calls nested in function defaults.
    # Comments and strings never become call nodes.
    call_ids <- unique(nodes$parent[nodes$token == "'('"])
    for (id in call_ids) {
      node <- nodes[match(id, nodes$id), ]
      if (node$token != "expr") next
      call <- parse(text = node$text)[[1L]]
      if (!is.call(call)) next
      callee <- call[[1L]]
      while (is.call(callee) && identical(callee[[1L]], quote(`(`))) {
        callee <- callee[[2L]]
      }
      if (!(is_name(callee, "data") ||
            (is.call(callee) && length(callee) == 3L &&
             identical(callee[[1L]], quote(`::`)) &&
             is_name(callee[[2L]], "utils") && is_name(callee[[3L]], "data")))) next

      # This syntactic guard reserves the callee name data for utils::data:
      # a callback such as function(data) data(1) is also flagged. It does
      # not resolve local bindings; use another name for unrelated callbacks.
      args <- as.list(call)[-1L]
      package_arg <- unname(args[which(names(args) == "package")])
      if (!identical(package_arg, list("rfsa"))) {
        violations <- c(violations, sprintf("%s:%d", file, node$line1))
      }
    }
  }
  violations
}

expect_qualified_rfsa_data_calls <- function(source_dir) {
  violations <- unqualified_rfsa_data_calls(source_dir)
  expect_true(length(violations) == 0L, info = paste(
    'data() calls must explicitly use package = "rfsa":',
    paste(violations, collapse = "\n"), sep = "\n"
  ))
}

test_that("all source data calls explicitly name rfsa", {
  expect_qualified_rfsa_data_calls(rfsa_source_dir())
})

test_that("the static guard locates source-tree and check sources", {
  layout <- tempfile("rfsa-source-layout-")
  dir.create(layout)
  on.exit(unlink(layout, recursive = TRUE), add = TRUE)
  source_root <- file.path(layout, "rfsa")
  check_root <- file.path(layout, "rfsa.Rcheck")
  tar_root <- file.path(check_root, "00_pkg_src", "rfsa")
  for (root in c(source_root, tar_root)) {
    dir.create(file.path(root, "R"), recursive = TRUE)
    writeLines("Package: rfsa", file.path(root, "DESCRIPTION"))
    writeLines('data("qualified", package = "rfsa")', file.path(root, "R", "fixture.R"))
    dir.create(file.path(root, "tests", "testthat"), recursive = TRUE)
  }
  check_tests <- file.path(check_root, "tests", "testthat")
  dir.create(check_tests, recursive = TRUE)
  expect_equal(rfsa_source_dir(file.path(source_root, "tests", "testthat")),
               normalizePath(file.path(source_root, "R")))
  expect_equal(rfsa_source_dir(check_tests), normalizePath(file.path(tar_root, "R")))
  unlink(file.path(check_root, "00_pkg_src"), recursive = TRUE)
  expect_condition(rfsa_source_dir(check_tests), "rfsa R sources unavailable", class = "skip")

  # Directory names need not match the Package field in DESCRIPTION.
  renamed_root <- file.path(layout, "renamed-source")
  expect_true(file.rename(source_root, renamed_root))
  renamed_tests <- file.path(renamed_root, "tests", "testthat")
  expect_equal(rfsa_source_dir(renamed_tests), normalizePath(file.path(renamed_root, "R")))
})

for (stale_sibling in c(FALSE, TRUE)) {
  test_that(sprintf(
    "separate source and output parents are safe with %s sibling",
    if (stale_sibling) "a stale rfsa" else "no"
  ), {
    layout <- tempfile("rfsa-separate-parents-")
    on.exit(unlink(layout, recursive = TRUE), add = TRUE)
    source_root <- file.path(layout, "source-parent", "rfsa")
    source_tests <- file.path(source_root, "tests", "testthat")
    check_root <- file.path(layout, "output-parent", "rfsa.Rcheck")
    check_tests <- file.path(check_root, "tests", "testthat")
    dir.create(source_tests, recursive = TRUE)
    dir.create(check_tests, recursive = TRUE)
    dir.create(file.path(source_root, "R"))
    writeLines("Package: rfsa", file.path(source_root, "DESCRIPTION"))
    source_file <- file.path(source_root, "R", "current.R")
    writeLines('data("missing")', source_file)

    # The current source contains a real violation; the optional stale copy
    # is clean, so accepting it would incorrectly pass the static guard.
    expect_equal(unqualified_rfsa_data_calls(rfsa_source_dir(source_tests)),
                 paste0(normalizePath(source_file), ":1"))
    expect_failure(expect_qualified_rfsa_data_calls(rfsa_source_dir(source_tests)),
                   "current[.]R:1")
    if (stale_sibling) {
      stale_root <- file.path(layout, "output-parent", "rfsa")
      dir.create(file.path(stale_root, "R"), recursive = TRUE)
      writeLines("Package: rfsa", file.path(stale_root, "DESCRIPTION"))
      writeLines('data("qualified", package = "rfsa")',
                 file.path(stale_root, "R", "stale.R"))
      expect_length(unqualified_rfsa_data_calls(file.path(stale_root, "R")), 0L)
    }
    expect_condition(expect_qualified_rfsa_data_calls(rfsa_source_dir(check_tests)),
                     "rfsa R sources unavailable", class = "skip")

    # Once check retains the current source, the same violation must fail
    # through that location too, even when the clean stale sibling exists.
    retained_parent <- file.path(check_root, "00_pkg_src")
    dir.create(retained_parent)
    expect_true(file.copy(source_root, retained_parent, recursive = TRUE))
    retained_source <- file.path(retained_parent, "rfsa", "R")
    expect_equal(rfsa_source_dir(check_tests), normalizePath(retained_source))
    expect_equal(unqualified_rfsa_data_calls(rfsa_source_dir(check_tests)),
                 paste0(normalizePath(file.path(retained_source, "current.R")), ":1"))
    expect_failure(expect_qualified_rfsa_data_calls(rfsa_source_dir(check_tests)),
                   "current[.]R:1")
  })
}

test_that("the static guard skips explicitly when sources are unavailable", {
  layout <- tempfile("rfsa-no-sources-")
  test_dir <- file.path(layout, "rfsa.Rcheck", "tests", "testthat")
  dir.create(test_dir, recursive = TRUE)
  on.exit(unlink(layout, recursive = TRUE), add = TRUE)
  expect_condition(rfsa_source_dir(test_dir), "rfsa R sources unavailable", class = "skip")

  # An installed package's R/ loader and databases are not source files.
  installed <- file.path(layout, "rfsa.Rcheck")
  dir.create(file.path(installed, "R"))
  writeLines("Package: rfsa", file.path(installed, "DESCRIPTION"))
  writeLines("# installed namespace loader", file.path(installed, "R", "rfsa"))
  expect_condition(rfsa_source_dir(test_dir), "rfsa R sources unavailable", class = "skip")
})

test_that("the static guard finds nested calls and ignores comments and strings", {
  source_dir <- tempfile("rfsa-data-guard-")
  dir.create(source_dir)
  on.exit(unlink(source_dir, recursive = TRUE), add = TRUE)
  file <- file.path(source_dir, "fixture.R")
  writeLines(c(
    '#\' data("roxygen example")',
    'example <- "data(quoted text)"',
    'reference <- data',
    'f <- function(x = data("missing")) {',
    '  utils::data("wrong", package = "another_package")',
    '  data("dynamic", package = package_name)',
    '  data("qualified", package = "rfsa")',
    '  utils::data("qualified", package = "rfsa")',
    '  other_package::data("unrelated")',
    '}',
    'for (i in 1L) data("loop", package = "rfsa")'
  ), file)
  expect_equal(unqualified_rfsa_data_calls(source_dir),
               paste0(file, ":", 4:6))
})

test_that("the static guard normalizes parenthesized and quoted callees", {
  source_dir <- tempfile("rfsa-data-callees-")
  dir.create(source_dir)
  on.exit(unlink(source_dir, recursive = TRUE), add = TRUE)
  file <- file.path(source_dir, "fixture.R")
  writeLines(c(
    '(data)("missing")',
    '(utils::data)("missing")',
    'utils::"data"("missing")',
    '((utils::"data"))("missing")',
    '"utils"::data("missing")',
    '(data)("qualified", package = "rfsa")',
    '(utils::data)("qualified", package = "rfsa")',
    'utils::"data"("qualified", package = "rfsa")',
    '((utils::"data"))("qualified", package = "rfsa")',
    '(other_package::"data")("unrelated")',
    'reference <- (utils::data)'
  ), file)
  expect_equal(unqualified_rfsa_data_calls(source_dir), paste0(file, ":", 1:5))
})

test_that("the static guard scans mixed R source extensions", {
  source_dir <- tempfile("rfsa-data-extensions-")
  dir.create(source_dir)
  on.exit(unlink(source_dir, recursive = TRUE), add = TRUE)
  writeLines('data("qualified", package = "rfsa")', file.path(source_dir, "valid.R"))
  extensions <- c("R", "r", "S", "s", "q")
  # Distinct basenames also work on case-insensitive filesystems.
  files <- file.path(source_dir, paste0("methods-", seq_along(extensions), ".", extensions))
  for (file in files) writeLines('data("missing")', file)
  writeLines('data("not R source")', file.path(source_dir, "ignored.txt"))
  expect_setequal(unqualified_rfsa_data_calls(source_dir), paste0(files, ":1"))
})

# callr::r() exercises the INSTALLED rfsa package, not this source tree.
# Install the fixed package separately before running these runtime checks.
for (policy in c("fb18", "obbb")) {
  for (updated in c(FALSE, TRUE)) {
    test_that(sprintf(
      "calc_arc_plc_payments works unattached (%s, updated_base_acres = %s)",
      policy, updated
    ), {
      skip_if_not_installed("callr")
      skip_on_cran()

      result <- callr::r(function(policy, updated) {
        loadNamespace("rfsa")
        before <- search()
        payments <- rfsa::calc_arc_plc_payments(
          crop = "corn", program_year = 2026L, fips = "19001",
          policy_environment = policy, updated_base_acres = updated,
          payment_type = c("arc", "plc"), aggregate_level = "none",
          quiet = TRUE
        )
        list(rows = nrow(payments), before = before, after = search())
      }, args = list(policy = policy, updated = updated))

      expect_gt(result$rows, 0L)
      expect_false("package:rfsa" %in% result$before)
      expect_false("package:rfsa" %in% result$after)
    })
  }
}

test_that("calc_plc_payment loads prices and PLC yields while unattached", {
  skip_if_not_installed("callr")
  skip_on_cran()

  result <- callr::r(function() {
    loadNamespace("rfsa")
    before <- search()
    # Unset prices exercise data() in arc_plc_helpers.R; the unset plc_yield
    # also reaches get_plc_yield() and its data() call in helpers.R.
    payment <- rfsa::calc_plc_payment(
      crop = "corn", program_year = 2019L, fips = "19001",
      base_acres = 1, quiet = TRUE
    )
    list(payment = payment, before = before, after = search())
  })

  expect_length(result$payment, 1L)
  expect_true(is.finite(result$payment))
  expect_gte(result$payment, 0)
  expect_false("package:rfsa" %in% result$before)
  expect_false("package:rfsa" %in% result$after)
})

test_that("calc_arcco_payment loads benchmarks and revenue while unattached", {
  skip_if_not_installed("callr")
  skip_on_cran()

  result <- callr::r(function() {
    loadNamespace("rfsa")
    before <- search()
    # Unset benchmarks and actual revenue reach get_arcco_benchmarks() and
    # get_arcco_actual_revenue(), which load data in helpers.R.
    payment <- rfsa::calc_arcco_payment(
      crop = "corn", program_year = 2021L, fips = "46105",
      yield_type = "All", base_acres = 1, quiet = TRUE
    )
    list(payment = payment, before = before, after = search())
  })

  expect_length(result$payment, 1L)
  expect_true(is.finite(result$payment))
  expect_gte(result$payment, 0)
  expect_false("package:rfsa" %in% result$before)
  expect_false("package:rfsa" %in% result$after)
})
