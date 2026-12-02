# OFFLINE ENTRY POINT. The two comparison tables are local snapshots only.
source("data-raw/fsaUpdatedBaseAcres/fsa_state_releases/state_release_helpers.R")

source_intervals <- function(rows, value_column, printed_column = "as_printed",
                             precision_column = NULL, halfwidth_column = NULL) {
  if (!nrow(rows)) return(data.frame(value = numeric(), lower = numeric(), upper = numeric()))
  out <- lapply(seq_len(nrow(rows)), function(i) {
    if (is.na(rows[[value_column]][i])) return(c(value = NA_real_, lower = NA_real_, upper = NA_real_))
    precision <- if (is.null(precision_column)) NULL else rows[[precision_column]][i]
    halfwidth <- if (is.null(halfwidth_column)) NULL else as.numeric(rows[[halfwidth_column]][i])
    number <- parse_printed_number(rows[[printed_column]][i], precision, halfwidth)
    value <- as.numeric(rows[[value_column]][i])
    if (!is.finite(value) || value < 0 || abs(value - number$value) > 1e-6) {
      stop("Numeric value disagrees with printed text for ", rows$state[i])
    }
    c(value = value, lower = number$lower, upper = number$upper)
  })
  as.data.frame(do.call(rbind, out))
}

in_interval <- function(value, lower, upper) {
  ifelse(is.na(value) | is.na(lower) | is.na(upper), NA,
         value >= lower - 1e-6 & value <= upper + 1e-6)
}

intervals_overlap <- function(a_lower, a_upper, b_lower, b_upper) {
  ifelse(is.na(a_lower) | is.na(a_upper) | is.na(b_lower) | is.na(b_upper), NA,
         pmax(a_lower, b_lower) <= pmin(a_upper, b_upper) + 1e-6)
}

validate_states <- function(rows, label) {
  if (anyNA(rows$state) || any(!rows$state %in% state_lookup$state)) stop("Unknown state in ", label)
  if (anyDuplicated(rows$state)) stop("Duplicate state in ", label)
}

crosscheck <- function(directory = state_release_dir) {
  parsed <- read_csv_text(file.path(directory, "fsa_state_additional_base_2026.csv"))
  arpc <- read_csv_text(file.path(directory, "crosscheck_arpc_26_states.csv"))
  ifft <- read_csv_text(file.path(directory, "crosscheck_ifft_45_states.csv"))
  if (anyNA(ifft$state_abb) || any(!ifft$state_abb %in% state_lookup$state_abb) || anyDuplicated(ifft$state_abb)) {
    stop("Unknown or duplicate state abbreviation in Ifft snapshot")
  }
  ifft$state <- state_lookup$state[match(ifft$state_abb, state_lookup$state_abb)]
  ifft$value <- vapply(ifft$as_printed, function(x) {
    if (is.na(x) || x == "n/a") NA_real_ else parse_printed_number(x)$value
  }, numeric(1))
  validate_states(parsed, "parsed file")
  validate_states(arpc, "ARPC snapshot")
  validate_states(ifft, "Ifft snapshot")
  if (anyNA(parsed$state_fips) || any(parsed$state_fips != state_lookup$state_fips[match(parsed$state, state_lookup$state)])) {
    stop("Parsed state FIPS disagrees with state name")
  }
  if (anyNA(parsed$fsa_new_base_acres) || anyNA(arpc$fsa_new_base_acres)) stop("Missing numeric acreage in parsed/ARPC table")
  p <- source_intervals(parsed, "fsa_new_base_acres", precision_column = "precision")
  a <- source_intervals(arpc, "fsa_new_base_acres", precision_column = "precision",
                        halfwidth_column = "rounding_halfwidth")
  f <- source_intervals(ifft, "value")
  out <- state_lookup[order(state_lookup$state_fips), ]
  sources <- list(parsed = list(rows = parsed, interval = p), arpc = list(rows = arpc, interval = a),
                  ifft = list(rows = ifft, interval = f))
  for (name in names(sources)) {
    source <- sources[[name]]
    ix <- match(out$state, source$rows$state)
    out[[paste0(name, "_as_printed")]] <- source$rows$as_printed[ix]
    for (column in c("value", "lower", "upper")) {
      out[[paste0(name, "_", if (column == "value") "acres" else column)]] <- source$interval[[column]][ix]
    }
    out[[paste0(name, "_present")]] <- !is.na(out[[paste0(name, "_acres")]])
  }
  out$parsed_precision <- parsed$precision[match(out$state, parsed$state)]
  out$arpc_precision <- arpc$precision[match(out$state, arpc$state)]
  out$parsed_coarse_figure <- as.logical(parsed$coarse_figure[match(out$state, parsed$state)])
  out$parsed_arpc_precision_disagrees <- ifelse(out$parsed_present & out$arpc_present,
    out$parsed_precision != out$arpc_precision, NA)
  for (pair in list(c("parsed", "arpc"), c("parsed", "ifft"), c("arpc", "ifft"))) {
    x <- pair[1]; y <- pair[2]
    out[[paste0(x, "_minus_", y)]] <- out[[paste0(x, "_acres")]] - out[[paste0(y, "_acres")]]
    out[[paste0(x, "_within_", y)]] <- in_interval(out[[paste0(x, "_acres")]], out[[paste0(y, "_lower")]], out[[paste0(y, "_upper")]])
    out[[paste0(y, "_within_", x)]] <- in_interval(out[[paste0(y, "_acres")]], out[[paste0(x, "_lower")]], out[[paste0(x, "_upper")]])
    out[[paste0(x, "_", y, "_intervals_overlap")]] <- intervals_overlap(
      out[[paste0(x, "_lower")]], out[[paste0(x, "_upper")]],
      out[[paste0(y, "_lower")]], out[[paste0(y, "_upper")]])
  }
  # Totals are sums over each source's available states, not matched coverage.
  # Keep interval tests blank on that row; lower bounds make totals uncertain.
  total <- out[1, , drop = FALSE]
  total[1, ] <- NA
  total$state <- "TOTAL"
  for (name in names(sources)) {
    total[[paste0(name, "_acres")]] <- sum(out[[paste0(name, "_acres")]], na.rm = TRUE)
    total[[paste0(name, "_lower")]] <- sum(out[[paste0(name, "_lower")]], na.rm = TRUE)
    total[[paste0(name, "_upper")]] <- sum(out[[paste0(name, "_upper")]], na.rm = TRUE)
  }
  for (pair in list(c("parsed", "arpc"), c("parsed", "ifft"), c("arpc", "ifft"))) {
    x <- pair[1]; y <- pair[2]
    total[[paste0(x, "_minus_", y)]] <- total[[paste0(x, "_acres")]] - total[[paste0(y, "_acres")]]
  }
  report <- rbind(out, total)
  write_csv(report, file.path(directory, "crosscheck_report.csv"))
  for (name in names(sources)) {
    present <- out[[paste0(name, "_present")]]
    missing <- out$state[!present]
    cat(sprintf("%s: %d states; printed figures total %.2f acres.\n", name, sum(present),
                total[[paste0(name, "_acres")]]))
    cat("  Missing:", if (length(missing)) paste(missing, collapse = ", ") else "none", "\n")
  }
  for (other in c("arpc", "ifft")) {
    matched <- out$parsed_present & out[[paste0(other, "_present")]]
    mismatch <- out$state[which(out[[paste0("parsed_", other, "_intervals_overlap")]] == FALSE)]
    cat(sprintf("Parsed vs %s: %d shared states; shared-state difference %.2f acres; %d non-overlapping intervals.\n",
                other, sum(matched), sum(out[[paste0("parsed_minus_", other)]][matched]), length(mismatch)))
    if (length(mismatch)) cat("  Check:", paste(mismatch, collapse = ", "), "\n")
  }
  precision_mismatch <- which(out$parsed_arpc_precision_disagrees %in% TRUE)
  cat(sprintf("Parsed vs arpc: %d precision disagreements (independent of numeric differences).\n",
              length(precision_mismatch)))
  for (i in precision_mismatch) {
    cat(sprintf("  %s: parsed %s; ARPC %s.\n", out$state[i], out$parsed_precision[i], out$arpc_precision[i]))
  }
  coarse <- out$state[which(out$parsed_coarse_figure %in% TRUE)]
  cat("Parsed coarse figures for precision review:", if (length(coarse)) paste(coarse, collapse = ", ") else "none", "\n")
  cat("Totals include rounded figures/lower bounds; they are not exact national totals.\n")
  invisible(report)
}

if (sys.nframe() == 0L) crosscheck()
