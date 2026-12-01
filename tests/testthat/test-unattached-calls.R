# Keep the static guard outside the runtime skips: it must always run.
unqualified_rfsa_data_calls <- function(source_dir) {
  files <- list.files(source_dir, pattern = "\\.[Rr]$", full.names = TRUE,
                      recursive = TRUE)
  if (!length(files)) stop("No R source files found in ", source_dir)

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
      if (!is.call(call) ||
          !(identical(call[[1L]], quote(data)) ||
            identical(call[[1L]], quote(utils::data)))) next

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
  expect_length(violations, 0L, info = paste(
    'data() calls must explicitly use package = "rfsa":',
    paste(violations, collapse = "\n"), sep = "\n"
  ))
}

test_that("all source data calls explicitly name rfsa", {
  expect_qualified_rfsa_data_calls(test_path("..", "..", "R"))
})

test_that("the static guard finds nested calls and ignores comments and strings", {
  source_dir <- tempfile("rfsa-data-guard-")
  dir.create(source_dir)
  on.exit(unlink(source_dir, recursive = TRUE), add = TRUE)
  file <- file.path(source_dir, "fixture.R")
  writeLines(c(
    '#\' data("roxygen example")',
    'example <- "data(quoted text)"',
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
               paste0(file, ":", 3:5))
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
