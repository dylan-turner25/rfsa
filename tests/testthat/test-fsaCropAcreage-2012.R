# National corn controls from the final January 2013 county workbook.
measures <- c("planted_acres", "failed_acres", "prevented_acres", "planted_and_failed_acres")
expected <- c(93947622.02, 122311.82, 262467.10, 94069933.84)

test_that("bundled 2012 acreage and covered-commodity shares work offline", {
  acreage <- new.env()
  data("fsaCropAcreageCC", package = "rfsa", envir = acreage)
  cc <- acreage$fsaCropAcreageCC
  cc_corn <- cc[which(cc$crop_yr == 2012 & cc$crop == "corn"), ]
  expect_gt(nrow(cc_corn), 0)
  expect_equal(round(unname(colSums(cc_corn[measures])), 2), expected)

  data("fsaCoveredCommodityShares", package = "rfsa", envir = acreage)
  shares <- acreage$fsaCoveredCommodityShares
  shares <- shares[which(shares$crop_yr == 2012), ]
  expect_gt(nrow(shares), 0)
  data("fsaPlcYields", package = "rfsa", envir = acreage)
  covered <- cc[which(cc$crop_yr == 2012 & cc$crop %in% unique(acreage$fsaPlcYields$crop)), ]
  expect_equal(sum(shares$cc_planted_acres), sum(covered$planted_acres))
  expect_true(all(shares$total_planted_acres >= shares$cc_planted_acres))
  expect_equal(shares$cc_planted_share, shares$cc_planted_acres / shares$total_planted_acres)
})

test_that("2012 acreage uses the final release and preserves crop classifications", {
  skip_on_cran()
  skip_if_offline()
  tags <- tryCatch(rfsa:::acreage_release_tags(), error = function(e) character())
  if (!length(tags)) skip("No acreage releases can be listed.")
  acres_2012 <- get_fsa_crop_acreage(year = 2012)

  expect_gt(nrow(acres_2012), 0)
  expect_equal(unique(acres_2012$release_date), as.Date("2013-01-01"))
  expect_true(all(acres_2012$current_release))

  # National controls from the final January 2013 county workbook. These also
  # distinguish the final release from the retained in-season releases.
  corn <- acres_2012[acres_2012$crop == "corn", ]
  expect_equal(round(unname(colSums(corn[measures])), 2), expected)

  # Literal NULL in the source's type column must not hide the cotton subtype
  # embedded in the crop name.
  cotton <- acres_2012[acres_2012$crop == "cotton", ]
  expect_setequal(unique(cotton$fsa_crop_type), c("upland", "extra long staple"))
  expect_equal(round(sum(cotton$planted_acres[cotton$fsa_crop_type == "upland"]), 2),
               9673500.52)
  expect_equal(round(sum(cotton$planted_acres[cotton$fsa_crop_type == "extra long staple"]), 2),
               230972.41)

  acreage <- new.env()
  data("fsaCoveredCommodityShares", package = "rfsa", envir = acreage)
  shares <- acreage$fsaCoveredCommodityShares
  shares <- shares[which(shares$crop_yr == 2012), ]
  expect_equal(sum(shares$total_planted_acres), sum(acres_2012$planted_acres))
  expect_equal(sum(shares$cc_planted_acres),
               sum(acres_2012$planted_acres[acres_2012$covered_commodity]))
})

test_that("historical 2012 acreage flags only the latest release as current", {
  skip_on_cran()
  skip_if_offline()
  tags <- tryCatch(rfsa:::acreage_release_tags(), error = function(e) character())
  if (!length(tags)) skip("No acreage releases can be listed.")
  acres_2012 <- get_fsa_crop_acreage(year = 2012, version = tags[1L], releases = "all")
  if (length(unique(acres_2012$release_date)) <= 1L) {
    skip("Published acreage version contains only the final 2012 release.")
  }

  current_dates <- unique(acres_2012$release_date[acres_2012$current_release %in% TRUE])
  expect_length(current_dates, 1L)
  expect_equal(current_dates, max(acres_2012$release_date))
  expect_equal(acres_2012$current_release,
               acres_2012$release_date == max(acres_2012$release_date))
})
