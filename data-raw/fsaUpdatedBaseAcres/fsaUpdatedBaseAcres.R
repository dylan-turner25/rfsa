# fsaUpdatedBaseAcres --------------------------------------------------------
# County x crop estimates of the ADDITIONAL base acres allocated under the
# One Big Beautiful Bill Act (OBBBA) base-acre update, effective the 2026 crop
# year. Snapshotted from the `proj-base-vs-planted-acres` project, which
# implements the statutory allocation formula (5-yr 2019-2023 covered-commodity
# plantings + capped noncovered adjustment, less existing base, prorated to the
# national 30 million acre cap) under 8 policy interpretations (scenarios s1-s8;
# s1 is the white paper scenario). See estimate_base_acre_updates.R /
# build_dataset.R in that project for the methodology. A ninth scenario,
# s1_bench, is s1 benchmarked to FSA's announced state totals (see below).
#
# The snapshot CSVs live in ./data-raw/fsaUpdatedBaseAcres/s{1..8}/ and are a
# point-in-time copy; re-copy them if the project re-estimates.

library(dplyr)

scenario_ids <- paste0("s", 1:8)
base_dir <- "./data-raw/fsaUpdatedBaseAcres"

fsaUpdatedBaseAcres <- purrr::map_dfr(scenario_ids, function(sid) {
  fp <- file.path(base_dir, sid, "base_acres_2026_county_commodity.csv")
  if (!file.exists(fp)) stop("Missing scenario snapshot: ", fp)

  read.csv(fp, stringsAsFactors = FALSE) %>%
    # Map RMA sub-type crop names to the whole-crop names used in fsaArcPlcData
    # (mirrors proj-base-vs-planted-acres/data-raw/build_dataset.R:172-182).
    mutate(crop = case_when(
      grepl("^chickpeas_", crop) ~ "chickpeas",
      grepl("^rice_", crop)      ~ "rice",
      TRUE                        ~ crop
    )) %>%
    group_by(fips, crop) %>%
    summarise(additional_base_acres = sum(additional_base_acres, na.rm = TRUE),
              .groups = "drop") %>%
    mutate(scenario = sid, fips = as.numeric(fips)) %>%
    select(fips, crop, scenario, additional_base_acres)
})

# s1_bench: S1 benchmarked to FSA's announced 2026 state totals (default
# scenario from 2026-12-01). Built by s1_bench/build_s1_bench.R, which reads s1
# and the 2026 fsaArcPlcData panel from the package data. If either changes,
# rerun in two passes: (1) this script, so s1 is current; (2) build_s1_bench.R;
# (3) this script again to pick up the new s1_bench CSV.
s1_bench <- read.csv(file.path(base_dir, "s1_bench", "s1_bench_county_crop.csv"),
                     colClasses = c(fips = "character"), stringsAsFactors = FALSE) %>%
  transmute(fips = as.numeric(fips), crop, scenario = "s1_bench", additional_base_acres)
stopifnot(!anyNA(s1_bench), all(s1_bench$additional_base_acres > 0),
          !anyDuplicated(s1_bench[c("fips", "crop")]),
          abs(sum(s1_bench$additional_base_acres) - 30e6) < 1e-3)
fsaUpdatedBaseAcres <- dplyr::bind_rows(fsaUpdatedBaseAcres, s1_bench)

# Quick sanity report
message("fsaUpdatedBaseAcres: ", nrow(fsaUpdatedBaseAcres), " rows across ",
        dplyr::n_distinct(fsaUpdatedBaseAcres$scenario), " scenarios")
print(fsaUpdatedBaseAcres %>%
        group_by(scenario) %>%
        summarise(total_additional_base = sum(additional_base_acres, na.rm = TRUE),
                  .groups = "drop"))

usethis::use_data(fsaUpdatedBaseAcres, overwrite = TRUE)
