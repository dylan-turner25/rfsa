# s1_bench: S1 (ARPC White Paper 2026-03) benchmarked to FSA's announced
# state totals of 2026 additional base acres.
#
# Run from the rfsa package root:
#   Rscript --vanilla data-raw/fsaUpdatedBaseAcres/s1_bench/build_s1_bench.R
#
# Decision (Dylan, 2026-12-01): keep the white paper formula. S1 treats each
# county as one farm while FSA applies the formula farm by farm, so state
# misses are treated as aggregation bias. Each state's S1 county x crop
# distribution is kept and scaled by one factor per state. Rounded FSA figures
# absorb the national slack (option B, see step 2).
# Spec: BUG_REPORT_2026_additional_base_acres_2026-12-01.md
#
# Writes only to this folder. No package data are changed.

suppressMessages({
  devtools::load_all(".", quiet = TRUE)
  library(dplyr)
  library(tidyr)
})

out <- "data-raw/fsaUpdatedBaseAcres/s1_bench"
target_path <- "data-raw/fsaUpdatedBaseAcres/fsa_state_releases/fsa_state_additional_base_2026.csv"
national_cap <- 30e6
pad5 <- function(x) sprintf("%05d", as.integer(x))

# ---- inputs ------------------------------------------------------------------
s1 <- rfsa::fsaUpdatedBaseAcres %>%
  filter(scenario == "s1") %>%
  transmute(fips = pad5(fips), state_fips = substr(fips, 1, 2), crop,
            s1_acres = additional_base_acres)
stopifnot(!anyNA(s1), all(s1$s1_acres >= 0), anyDuplicated(s1[c("fips", "crop")]) == 0,
          abs(sum(s1$s1_acres) - national_cap) < 1)

panel_keys <- rfsa::fsaArcPlcData %>%
  filter(program_year == 2026, !is.na(fips), !is.na(crop)) %>%
  distinct(fips = pad5(fips), crop)

targets <- read.csv(target_path, colClasses = c(state_fips = "character"))
stopifnot(nrow(targets) == 44, !anyDuplicated(targets$state_fips),
          all(targets$precision %in% c("exact", "rounded", "lower_bound")),
          all(targets$fsa_new_base_acres > 0))
fixed <- targets %>% filter(precision %in% c("exact", "rounded"))
bounds <- targets %>% filter(precision == "lower_bound")

# State abbreviations for reporting, including FSA territory codes
# (FSA uses 14 for Guam and 52 for the U.S. Virgin Islands).
state_lookup <- tibble(
  state_fips = c(sprintf("%02d", c(1, 2, 4, 5, 6, 8, 9, 10, 11, 12, 13, 15, 16, 17, 18, 19, 20,
                                   21, 22, 23, 24, 25, 26, 27, 28, 29, 30, 31, 32, 33, 34,
                                   35, 36, 37, 38, 39, 40, 41, 42, 44, 45, 46, 47, 48, 49,
                                   50, 51, 53, 54, 55, 56)), "14", "52", "72"),
  state_abb = c("AL", "AK", "AZ", "AR", "CA", "CO", "CT", "DE", "DC", "FL", "GA", "HI", "ID",
                "IL", "IN", "IA", "KS", "KY", "LA", "ME", "MD", "MA", "MI", "MN", "MS", "MO",
                "MT", "NE", "NV", "NH", "NJ", "NM", "NY", "NC", "ND", "OH", "OK", "OR", "PA",
                "RI", "SC", "SD", "TN", "TX", "UT", "VT", "VA", "WA", "WV", "WI", "WY",
                "GU", "VI", "PR"))
unknown <- setdiff(unique(s1$state_fips), state_lookup$state_fips)
if (length(unknown)) stop("Unknown state FIPS in S1: ", paste(unknown, collapse = ", "))
chk <- inner_join(targets, state_lookup, by = "state_fips", suffix = c("", ".lk"))
stopifnot(nrow(chk) == nrow(targets), all(chk$state_abb == chk$state_abb.lk))

# ---- step 1: place S1 on the 2026 panel --------------------------------------
# calc_arc_plc_payments() drops additional base whose county x crop has no 2026
# panel row. Move those acres, in order of preference:
#   a. same state, same crop: pro rata to that crop's placed S1 acres;
#   b. same state, any crop: pro rata to the state's placed S1 acres;
#   c. otherwise (no placed S1 acres in the state) the acres leave the state;
#      the rounded-figure adjustment in step 2 makes up the national total.
# For states with an FSA figure, step 2 rescales the state total anyway, so
# placement only affects the within-state county and crop mix.
s1_pos <- s1 %>% filter(s1_acres > 0)
on_panel <- semi_join(s1_pos, panel_keys, by = c("fips", "crop"))
off_panel <- anti_join(s1_pos, panel_keys, by = c("fips", "crop"))

empty_moves <- tibble(src_fips = character(), src_crop = character(), method = character(),
                      fips = character(), crop = character(), moved_acres = numeric())
moves <- list(empty_moves)
placed <- on_panel %>% mutate(moved_in = 0)
for (i in seq_len(nrow(off_panel))) {
  src <- off_panel[i, ]
  dest <- on_panel %>% filter(state_fips == src$state_fips, crop == src$crop)
  method <- "same_state_same_crop"
  if (!nrow(dest)) {
    dest <- on_panel %>% filter(state_fips == src$state_fips)
    method <- "same_state_any_crop"
  }
  if (!nrow(dest)) {
    moves[[i + 1]] <- tibble(src_fips = src$fips, src_crop = src$crop, method = "leaves_state",
                         fips = NA_character_, crop = NA_character_, moved_acres = src$s1_acres)
    next
  }
  share <- dest$s1_acres / sum(dest$s1_acres)
  moves[[i + 1]] <- tibble(src_fips = src$fips, src_crop = src$crop, method = method,
                       fips = dest$fips, crop = dest$crop, moved_acres = src$s1_acres * share)
}
moves <- bind_rows(moves)
if (nrow(moves)) {
  inflow <- moves %>% filter(!is.na(fips)) %>% group_by(fips, crop) %>%
    summarise(moved_in = sum(moved_acres), .groups = "drop")
  placed <- placed %>% select(-moved_in) %>% left_join(inflow, by = c("fips", "crop")) %>%
    mutate(moved_in = replace_na(moved_in, 0))
}
placed <- placed %>% mutate(placed_acres = s1_acres + moved_in)
stopifnot(abs(sum(placed$placed_acres) + sum(moves$moved_acres[moves$method == "leaves_state"]) -
                sum(s1_pos$s1_acres)) < 1e-6)

# ---- step 2: benchmark state totals ------------------------------------------
state <- placed %>% group_by(state_fips) %>%
  summarise(s1_placed = sum(placed_acres), .groups = "drop") %>%
  full_join(s1 %>% group_by(state_fips) %>% summarise(s1_total = sum(s1_acres), .groups = "drop"),
            by = "state_fips") %>%
  full_join(targets %>% select(state_fips, fsa_new_base_acres, precision, coarse_figure, as_printed, source_url),
            by = "state_fips") %>%
  mutate(s1_placed = replace_na(s1_placed, 0), s1_total = replace_na(s1_total, 0),
         precision = replace_na(precision, "no_figure")) %>%
  left_join(state_lookup, by = "state_fips")

bad <- state %>% filter(precision %in% c("exact", "rounded"), s1_placed <= 0)
if (nrow(bad)) stop("FSA figure but no placed S1 acres to scale: ", paste(bad$state_abb, collapse = ", "))

# Option B (Dylan, 2026-12-01). Rounded FSA figures absorb the slack so that
# states without a usable figure are not squeezed into a tiny remainder.
#   a. Exact figure: hard target.
#   b. No figure: placed S1 x the average benchmark factor of the 42 states
#      with an exact or rounded figure (sum of figures / sum of placed S1).
#   c. Lower bound: the larger of the bound and placed S1 x that factor.
#   d. Rounded figure: the figure, times one common adjustment so the national
#      total is exactly 30,000,000. Each rounded state's deviation from its
#      figure is reported against the rounding band implied by the printed text.
avg_factor <- with(state %>% filter(precision %in% c("exact", "rounded")),
                   sum(fsa_new_base_acres) / sum(s1_placed))
bad_bound <- state %>% filter(precision == "lower_bound", s1_placed <= 0)
if (nrow(bad_bound)) stop("Lower-bound state with no placed S1 acres: ", paste(bad_bound$state_abb, collapse = ", "))

state <- state %>% mutate(
  bench_total = case_when(
    precision == "exact" ~ fsa_new_base_acres,
    precision == "no_figure" ~ s1_placed * avg_factor,
    precision == "lower_bound" ~ pmax(fsa_new_base_acres, s1_placed * avg_factor),
    TRUE ~ NA_real_),
  rule = case_when(
    precision == "exact" ~ "fsa_figure_exact",
    precision == "no_figure" & s1_placed > 0 ~ "s1_times_avg_factor",
    precision == "no_figure" ~ "no_placed_s1_acres",
    precision == "lower_bound" & fsa_new_base_acres >= s1_placed * avg_factor ~ "set_to_lower_bound",
    precision == "lower_bound" ~ "s1_times_avg_factor_above_bound",
    precision == "rounded" ~ "fsa_figure_rounded_adjusted"))

rounded_sum <- sum(state$fsa_new_base_acres[state$precision == "rounded"])
non_rounded_sum <- sum(state$bench_total[state$precision != "rounded"])
rounded_adjust <- (national_cap - non_rounded_sum) / rounded_sum
if (!is.finite(rounded_adjust) || rounded_adjust <= 0) stop("Rounded states cannot absorb the national residual.")
state <- state %>% mutate(
  bench_total = ifelse(precision == "rounded", fsa_new_base_acres * rounded_adjust, bench_total),
  scale_factor = ifelse(s1_placed > 0, bench_total / s1_placed, NA_real_))

# Half the last printed unit, from the text FSA printed: "1.7 million" -> 50,000;
# "1.49 million" -> 5,000; "2 million" -> 500,000; "nearly 220,000" -> 5,000.
rounding_band <- function(txt) {
  if (!grepl("[0-9]", txt)) return(NA_real_)
  num <- sub(".*?([0-9][0-9,.]*).*", "\\1", txt, perl = TRUE)
  if (grepl("million", txt, ignore.case = TRUE)) {
    dec <- if (grepl("\\.", num)) nchar(sub(".*\\.", "", num)) else 0
    return(0.5 * 10^(6 - dec))
  }
  if (grepl("\\.", num)) return(NA_real_)  # decimals outside "million" are not expected
  digits <- gsub("[^0-9]", "", num)
  tz <- nchar(digits) - nchar(sub("0+$", "", digits))
  0.5 * 10^tz
}
state$rounding_band <- ifelse(state$precision == "rounded",
                              vapply(ifelse(is.na(state$as_printed), "", state$as_printed), rounding_band, numeric(1)),
                              NA_real_)
if (!all(is.finite(state$bench_total) & state$bench_total >= 0)) stop("Non-finite or negative state benchmark total.")
if (any(state$bench_total > 0 & state$s1_placed <= 0)) stop("Benchmark total assigned to a state with no S1 acres.")

scaled <- placed %>%
  left_join(state %>% select(state_fips, state_abb, scale_factor, bench_total), by = "state_fips") %>%
  transmute(fips, state_fips, state_abb, crop, s1_acres, placed_acres, bench_total,
            additional_base_acres = ifelse(bench_total > 0, placed_acres * scale_factor, 0))
stopifnot(nrow(scaled) == nrow(placed))
# Every scaled value must be finite and non-negative BEFORE zero rows are dropped.
if (!all(is.finite(scaled$additional_base_acres) & scaled$additional_base_acres >= 0))
  stop("Non-finite or negative scaled acres.")
final <- scaled %>% filter(additional_base_acres > 0) %>%
  select(fips, state_fips, state_abb, crop, s1_acres, placed_acres, additional_base_acres) %>%
  arrange(fips, crop)

# ---- diagnostics -------------------------------------------------------------
state <- state %>%
  left_join(final %>% group_by(state_fips) %>% summarise(final_total = sum(additional_base_acres), .groups = "drop"),
            by = "state_fips") %>%
  mutate(final_total = replace_na(final_total, 0),
         target_error = ifelse(precision %in% c("exact", "rounded"), final_total - fsa_new_base_acres, NA_real_),
         within_rounding_band = ifelse(precision == "rounded", abs(target_error) <= rounding_band, NA),
         bench_check_error = final_total - bench_total,
         bound_margin = ifelse(precision == "lower_bound", final_total - fsa_new_base_acres, NA_real_),
         pct_change_vs_s1 = ifelse(s1_total > 0, 100 * (final_total / s1_total - 1), NA_real_)) %>%
  select(state_abb, state_fips, precision, coarse_figure, as_printed, fsa_new_base_acres, s1_total, s1_placed,
         scale_factor, bench_total, final_total, pct_change_vs_s1, rule, target_error, rounding_band,
         within_rounding_band, bench_check_error, bound_margin, source_url) %>%
  arrange(state_abb)

fit <- state %>% filter(precision %in% c("exact", "rounded")) %>%
  summarise(n_states = n(),
            s1_sum = sum(s1_total), fsa_sum = sum(fsa_new_base_acres),
            rmse_acres = sqrt(mean((s1_total - fsa_new_base_acres)^2)),
            correlation = cor(s1_total, fsa_new_base_acres),
            mean_abs_log_ratio = mean(abs(log(fsa_new_base_acres / s1_total))))

crop_mix <- final %>% group_by(crop) %>%
  summarise(s1_bench_acres = sum(additional_base_acres), .groups = "drop") %>%
  full_join(s1 %>% group_by(crop) %>% summarise(s1_all = sum(s1_acres), .groups = "drop"), by = "crop") %>%
  transmute(crop, s1_acres = replace_na(s1_all, 0), s1_bench_acres = replace_na(s1_bench_acres, 0),
            s1_share = s1_acres / sum(s1_acres), s1_bench_share = s1_bench_acres / sum(s1_bench_acres),
            pct_change = 100 * (s1_bench_acres / s1_acres - 1)) %>%
  arrange(desc(s1_bench_acres))

# Within-state shares are S1's (after placement). Compare over ALL placed rows
# in states that receive acres, so a dropped row would show up as a gap.
share_cmp <- scaled %>% filter(bench_total > 0) %>%
  left_join(final %>% select(fips, crop, final_acres = additional_base_acres), by = c("fips", "crop")) %>%
  mutate(final_acres = replace_na(final_acres, 0)) %>%
  group_by(state_fips) %>%
  mutate(placed_share = placed_acres / sum(placed_acres), final_share = final_acres / sum(final_acres)) %>%
  ungroup()
exact_states <- state %>% filter(precision == "exact")
rounded_states <- state %>% filter(precision == "rounded")
nofig_states <- state %>% filter(precision == "no_figure")
bound_states <- state %>% filter(precision == "lower_bound")

checks <- tibble(
  check = c("national_total_30M_within_1e-6",
            "every_exact_target_within_1e-6",
            "rounded_targets_one_common_adjustment",
            "no_figure_states_equal_s1_times_avg_factor",
            "lower_bounds_equal_max_of_bound_and_s1_times_avg_factor",
            "every_state_final_equals_bench_total",
            "no_NA_nonfinite_or_negative_acres",
            "all_keys_in_2026_panel",
            "unique_county_crop_keys",
            "within_state_shares_equal_placed_s1"),
  passed = c(abs(sum(final$additional_base_acres) - national_cap) <= 1e-6,
             nrow(exact_states) == sum(fixed$precision == "exact") && all(abs(exact_states$target_error) <= 1e-6),
             nrow(rounded_states) == sum(fixed$precision == "rounded") &&
               all(abs(rounded_states$final_total - rounded_states$fsa_new_base_acres * rounded_adjust) <= 1e-6),
             all(abs(nofig_states$final_total - nofig_states$s1_placed * avg_factor) <= 1e-6),
             nrow(bound_states) == nrow(bounds) &&
               all(abs(bound_states$final_total - pmax(bound_states$fsa_new_base_acres,
                                                       bound_states$s1_placed * avg_factor)) <= 1e-6),
             all(abs(state$bench_check_error) <= 1e-6),
             all(is.finite(final$additional_base_acres) & final$additional_base_acres > 0) &&
               !anyNA(final[c("fips", "state_abb", "crop")]),
             nrow(anti_join(final, panel_keys, by = c("fips", "crop"))) == 0,
             anyDuplicated(final[c("fips", "crop")]) == 0,
             nrow(share_cmp) == nrow(final) && all(share_cmp$final_acres > 0) && max(abs(share_cmp$final_share - share_cmp$placed_share)) < 1e-12))

write.csv(final %>% select(fips, state_abb, crop, additional_base_acres),
          file.path(out, "s1_bench_county_crop.csv"), row.names = FALSE)
write.csv(state, file.path(out, "state_diagnostics.csv"), row.names = FALSE, na = "")
write.csv(fit, file.path(out, "s1_fit_before_benchmark.csv"), row.names = FALSE)
write.csv(crop_mix, file.path(out, "national_crop_mix.csv"), row.names = FALSE)
write.csv(moves, file.path(out, "placement_moves.csv"), row.names = FALSE, na = "")
write.csv(checks, file.path(out, "validation_checks.csv"), row.names = FALSE)

summary <- capture.output({
  options(width = 200)
  cat("S1_BENCH BUILD", format(Sys.time(), tz = "UTC", usetz = TRUE), "\n")
  cat("rfsa", as.character(packageVersion("rfsa")), "\n")
  cat("S1 rows:", nrow(s1), " positive:", nrow(s1_pos), " total:", format(sum(s1$s1_acres), big.mark = ","), "\n")
  cat("Targets:", nrow(fixed), "exact/rounded totaling", format(sum(fixed$fsa_new_base_acres), big.mark = ",", nsmall = 2),
      "; lower bounds:", paste0(bounds$state_abb, ">=", bounds$fsa_new_base_acres, collapse = ", "),
      "\n")
  cat("Average benchmark factor (42 states):", format(avg_factor, digits = 8),
      "; common adjustment to rounded figures:", format(rounded_adjust, digits = 8),
      sprintf("(%+.3f%%)", 100 * (rounded_adjust - 1)), "\n\n")
  cat("Placement: ", nrow(off_panel), " S1 keys off the 2026 panel, ",
      format(round(sum(off_panel$s1_acres), 1), big.mark = ","), " acres\n", sep = "")
  if (nrow(moves)) print(as.data.frame(moves %>% distinct(src_fips, src_crop, method) %>%
          left_join(off_panel %>% select(src_fips = fips, src_crop = crop, s1_acres), by = c("src_fips", "src_crop")) %>%
          group_by(method) %>% summarise(keys = n(), acres = sum(s1_acres), .groups = "drop")), row.names = FALSE)
  cat("\nS1 fit to the 42 fixed targets before benchmarking:\n")
  print(as.data.frame(fit), row.names = FALSE)
  cat("\nPer state:\n")
  print(as.data.frame(state %>% select(state_abb, precision, fsa_new_base_acres, s1_total, s1_placed,
                                       scale_factor, final_total, pct_change_vs_s1, rule)),
        row.names = FALSE, digits = 6)
  cat("\nRounded figures after the common adjustment:\n")
  print(as.data.frame(state %>% filter(precision == "rounded") %>%
          select(state_abb, as_printed, fsa_new_base_acres, final_total, target_error, rounding_band,
                 within_rounding_band)),
        row.names = FALSE, digits = 6)
  cat("\nNational crop mix:\n")
  print(as.data.frame(crop_mix), row.names = FALSE, digits = 6)
  cat("\nFinal: rows", nrow(final), " total", format(sum(final$additional_base_acres), nsmall = 3), "\n\n")
  print(as.data.frame(checks), row.names = FALSE)
})
writeLines(summary, file.path(out, "build_summary.txt"))
cat(summary, sep = "\n")
if (!isTRUE(all(checks$passed))) stop("Validation failed: ", paste(checks$check[!checks$passed], collapse = ", "))
