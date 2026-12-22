# File precipQC_scprec4sa.R
# Part of the hydroTSM R package, https://github.com/hzambran/hydroTSM ;
#                                 https://CRAN.R-project.org/package=hydroTSM
# Copyright 2026 Mauricio Zambrano-Bigiarini
# Distributed under GPL 2 or later

################################################################################
# SC-PREC4SA daily precipitation QC tests and reference-value gap filling       #
################################################################################

.precipQC_daily_input <- function(x) {

  # Keep standalone daily tests strict about duplicated calendar days.
  values <- .precipQC_matrix(x)
  dates <- as.Date(zoo::index(x))
  if (anyNA(dates) || anyDuplicated(dates) || any(diff(dates) <= 0))
    stop("Invalid argument: 'x' must have a strictly increasing daily index !")

  list(values=values, dates=dates)

} # '.precipQC_daily_input' END


.precipQC_fraction <- function(values, threshold) {

  # Return a finite-data fraction without producing NaN for empty stations.
  finite <- is.finite(values)
  denominator <- sum(finite)
  if (denominator == 0L) return(NA_real_)

  sum(finite & values >= threshold) / denominator

} # '.precipQC_fraction' END


.precipQC_year_days <- function(years) {

  # Return the actual number of days in each named calendar year.
  vapply(as.character(years), function(year) {
    as.integer(as.Date(paste0(as.integer(year) + 1L, "-01-01")) -
                 as.Date(paste0(year, "-01-01")))
  }, integer(1))

} # '.precipQC_year_days' END


.precipQC_check_unit <- function(x, name, include.zero=TRUE) {

  # Validate fractions while allowing test-specific treatment of zero.
  if (!is.numeric(x) || length(x) != 1L || is.na(x) || !is.finite(x) ||
      (include.zero && x < 0) || (!include.zero && x <= 0) || x > 1)
    stop("Invalid argument: '", name, "' must be ",
         if (include.zero) "in [0, 1]" else "in (0, 1]", " !")

  x

} # '.precipQC_check_unit' END


.precipQC_check_depth <- function(x, name) {

  # Precipitation thresholds are finite and non-negative.
  if (!is.numeric(x) || length(x) != 1L || is.na(x) || !is.finite(x) ||
      x < 0)
    stop("Invalid argument: '", name, "' must be non-negative !")

  x

} # '.precipQC_check_depth' END


precipQC_zero_repetition <- function(
  x, completeness=0.85, iqr.factor=6, wet.threshold=0.1,
  min.wet.fraction=0.05) {

  # Validate the annual zero-frequency controls from SC-PREC4SA SQC-02.
  input <- .precipQC_daily_input(x)
  for (argument in c("completeness", "min.wet.fraction")) {
    value <- get(argument)
    if (!is.numeric(value) || length(value) != 1L || is.na(value) ||
        !is.finite(value) || value < 0 || value > 1)
      stop("Invalid argument: '", argument, "' must be in [0, 1] !")
  }
  .precipQC_check_depth(wet.threshold, "wet.threshold")
  if (!is.numeric(iqr.factor) || length(iqr.factor) != 1L ||
      is.na(iqr.factor) || !is.finite(iqr.factor) || iqr.factor <= 0)
    stop("Invalid argument: 'iqr.factor' must be a positive number !")

  values <- input$values
  years <- format(input$dates, "%Y")
  groups <- split(seq_along(input$dates), years)
  expected <- .precipQC_year_days(names(groups))
  flags <- matrix(FALSE, nrow=NROW(values), ncol=NCOL(values),
                  dimnames=dimnames(values))

  # Compare complete station-years with the station climatological distribution.
  for (j in seq_len(NCOL(values))) {
    if (!is.finite(.precipQC_fraction(values[, j], wet.threshold)) ||
        .precipQC_fraction(values[, j], wet.threshold) <= min.wet.fraction)
      next
    observed <- vapply(groups, function(rows)
      sum(is.finite(values[rows, j])), integer(1))
    zero.frequency <- vapply(groups, function(rows) {
      z <- values[rows, j]
      z <- z[is.finite(z)]
      if (length(z) == 0L) NA_real_ else mean(z == 0)
    }, numeric(1))
    eligible <- observed / expected >= completeness &
                is.finite(zero.frequency)
    if (sum(eligible) < 2L) next
    centre <- stats::median(zero.frequency[eligible])
    spread <- stats::IQR(zero.frequency[eligible])
    anomalous <- eligible &
                 (zero.frequency < centre - iqr.factor * spread |
                  zero.frequency > centre + iqr.factor * spread)
    for (year in names(groups)[anomalous]) {
      rows <- groups[[year]]
      flags[rows, j] <- is.finite(values[rows, j])
    }
  }

  .precipQC_zoo(flags, x)

} # 'precipQC_zero_repetition' END


precipQC_duplicate_sequence <- function(
  x, mode=c("subsequent_month", "subsequent_year_month"),
  max.lag=11L, min.equal=10L, min.correlation=0.3,
  dry.threshold=0.5) {

  # Validate the paired-month sequence controls from SQC-03 and SQC-04.
  input <- .precipQC_daily_input(x)
  mode <- match.arg(mode)
  max.lag <- .precipQC_check_positive_integer(max.lag, "max.lag")
  min.equal <- .precipQC_check_positive_integer(min.equal, "min.equal")
  if (!is.numeric(min.correlation) || length(min.correlation) != 1L ||
      is.na(min.correlation) || !is.finite(min.correlation) ||
      min.correlation < -1 || min.correlation > 1)
    stop("Invalid argument: 'min.correlation' must be in [-1, 1] !")
  if (!is.numeric(dry.threshold) || length(dry.threshold) != 1L ||
      is.na(dry.threshold) || !is.finite(dry.threshold) || dry.threshold < 0)
    stop("Invalid argument: 'dry.threshold' must be non-negative !")

  values <- input$values
  dates <- input$dates
  month.key <- format(dates, "%Y-%m")
  month.groups <- split(seq_along(dates), month.key)
  month.names <- names(month.groups)
  month.number <- as.integer(substr(month.names, 1L, 4L)) * 12L +
                  as.integer(substr(month.names, 6L, 7L))
  flags <- matrix(FALSE, nrow=NROW(values), ncol=NCOL(values),
                  dimnames=dimnames(values))

  # Build candidate pairs in chronological order, never comparing beyond 11 units.
  candidate.pairs <- list()
  for (a in seq_along(month.groups)) {
    if (mode == "subsequent_month") {
      lag <- month.number - month.number[a]
      candidates <- which(lag >= 1L & lag <= max.lag)
    } else {
      target.year <- as.integer(substr(month.names[a], 1L, 4L))
      target.month <- substr(month.names[a], 6L, 7L)
      years <- as.integer(substr(month.names, 1L, 4L))
      candidates <- which(substr(month.names, 6L, 7L) == target.month &
                          years > target.year &
                          years <= target.year + max.lag)
    }
    if (length(candidates) > 0L)
      candidate.pairs <- c(candidate.pairs,
                           lapply(candidates, function(b) c(a, b)))
  }

  # Require correlated blocks and at least ten equal non-dry paired values.
  for (j in seq_len(NCOL(values))) {
    for (pair in candidate.pairs) {
      a <- month.groups[[pair[1L]]]
      b <- month.groups[[pair[2L]]]
      common <- intersect(format(dates[a], "%d"), format(dates[b], "%d"))
      if (length(common) < min.equal) next
      ia <- a[match(common, format(dates[a], "%d"))]
      ib <- b[match(common, format(dates[b], "%d"))]
      va <- values[ia, j]
      vb <- values[ib, j]
      complete <- is.finite(va) & is.finite(vb)
      if (sum(complete) < min.equal) next
      correlation <- suppressWarnings(stats::cor(va[complete], vb[complete]))
      if (!is.finite(correlation) || correlation < min.correlation) next
      ca <- va
      cb <- vb
      ca[ca < dry.threshold] <- 0
      cb[cb < dry.threshold] <- 0
      equal <- complete & ca == cb & !(ca == 0 & cb == 0)
      if (sum(equal) >= min.equal) {
        flags[ia[equal], j] <- TRUE
        flags[ib[equal], j] <- TRUE
      }
    }
  }

  .precipQC_zoo(flags, x)

} # 'precipQC_duplicate_sequence' END


precipQC_zscore <- function(x, window=15L, z=9, min.years=10L,
                            iterations=3L, wet.threshold=0.1,
                            arid.wet.fraction=0.05,
                            arid.multiplier=3) {

  # Validate the iterative day-of-year z-score controls from SQC-05.
  input <- .precipQC_daily_input(x)
  window <- .precipQC_check_positive_integer(window, "window")
  min.years <- .precipQC_check_positive_integer(min.years, "min.years")
  iterations <- .precipQC_check_positive_integer(iterations, "iterations")
  for (argument in c("z", "arid.multiplier")) {
    value <- get(argument)
    if (!is.numeric(value) || length(value) != 1L || is.na(value) ||
        !is.finite(value) || value <= 0)
      stop("Invalid argument: '", argument, "' must be positive !")
  }
  if (!is.numeric(arid.wet.fraction) || length(arid.wet.fraction) != 1L ||
      is.na(arid.wet.fraction) || arid.wet.fraction < 0 ||
      arid.wet.fraction > 1)
    stop("Invalid argument: 'arid.wet.fraction' must be in [0, 1] !")
  .precipQC_check_depth(wet.threshold, "wet.threshold")

  values <- input$values
  day <- as.integer(format(input$dates, "%j"))
  year <- format(input$dates, "%Y")
  flags <- matrix(FALSE, nrow=NROW(values), ncol=NCOL(values),
                  dimnames=dimnames(values))

  # Recompute the climatology after each pass so gross errors do not mask others.
  for (j in seq_len(NCOL(values))) {
    wet.fraction <- .precipQC_fraction(values[, j], wet.threshold)
    multiplier <- if (is.finite(wet.fraction) &&
                      wet.fraction <= arid.wet.fraction)
      arid.multiplier else 1
    for (iteration in seq_len(iterations)) {
      new.flags <- rep(FALSE, NROW(values))
      for (target.day in sort(unique(day))) {
        distance <- abs(day - target.day)
        distance <- pmin(distance, 366L - distance)
        reference <- distance <= window & is.finite(values[, j]) &
                     !flags[, j]
        if (length(unique(year[reference])) < min.years) next
        spread <- stats::sd(values[reference, j])
        if (!is.finite(spread) || spread <= 0) next
        limit <- mean(values[reference, j]) + z * multiplier * spread
        target <- day == target.day & is.finite(values[, j]) &
                  !flags[, j]
        new.flags[target] <- values[target, j] > limit
      }
      flags[, j] <- flags[, j] | new.flags
      if (!any(new.flags)) break
    }
  }

  .precipQC_zoo(flags, x)

} # 'precipQC_zscore' END


precipQC_unique_dry <- function(x, min.unique=15L, dry.fraction=0.995,
                                dry.threshold=0.5, wet.threshold=0.1,
                                min.wet.fraction=0.05) {

  # Flag pathological stations only in climates wet enough for SQC-07.
  input <- .precipQC_daily_input(x)
  min.unique <- .precipQC_check_positive_integer(min.unique, "min.unique")
  for (argument in c("dry.fraction", "min.wet.fraction")) {
    value <- get(argument)
    if (!is.numeric(value) || length(value) != 1L || is.na(value) ||
        !is.finite(value) || value < 0 || value > 1)
      stop("Invalid argument: '", argument, "' must be in [0, 1] !")
  }
  .precipQC_check_depth(dry.threshold, "dry.threshold")
  .precipQC_check_depth(wet.threshold, "wet.threshold")
  values <- input$values
  flags <- matrix(FALSE, nrow=NROW(values), ncol=NCOL(values),
                  dimnames=dimnames(values))

  # A triggered station contributes hard evidence at every finite observation.
  for (j in seq_len(NCOL(values))) {
    finite <- is.finite(values[, j])
    if (!any(finite)) next
    wet.fraction <- .precipQC_fraction(values[, j], wet.threshold)
    pathological <- is.finite(wet.fraction) &
      wet.fraction > min.wet.fraction &
      (length(unique(values[finite, j])) < min.unique ||
       mean(values[finite, j] < dry.threshold) > dry.fraction)
    if (pathological) flags[finite, j] <- TRUE
  }

  .precipQC_zoo(flags, x)

} # 'precipQC_unique_dry' END


.precipQC_station_diagnostic <- function(stations, level, assessed, ...) {

  # Standardize enhanced-QC tables for workflow merging and auditing.
  data.frame(station=stations, level=as.integer(level),
             assessed=as.logical(assessed), ...,
             stringsAsFactors=FALSE, check.names=FALSE)

} # '.precipQC_station_diagnostic' END


precipQC_truncation <- function(
  x, max.windows=c(180L, 90L), median.window=180L, rounding=10,
  level1.years=3L, level2.years=5L, wet.threshold=0.1,
  arid.wet.fraction=0.15) {

  # Diagnose stable upper borders using annual modes of moving maxima (EQC-01).
  input <- .precipQC_daily_input(x)
  if (!is.numeric(max.windows) || length(max.windows) == 0L ||
      anyNA(max.windows) || any(max.windows < 1) ||
      any(abs(max.windows - round(max.windows)) > sqrt(.Machine$double.eps)))
    stop("Invalid argument: 'max.windows' must contain positive integers !")
  max.windows <- as.integer(round(max.windows))
  median.window <- .precipQC_check_positive_integer(median.window,
                                                     "median.window")
  level1.years <- .precipQC_check_positive_integer(level1.years,
                                                    "level1.years")
  level2.years <- .precipQC_check_positive_integer(level2.years,
                                                    "level2.years")
  if (level2.years <= level1.years)
    stop("Invalid arguments: 'level2.years' must exceed 'level1.years' !")
  if (!is.numeric(rounding) || length(rounding) != 1L || is.na(rounding) ||
      !is.finite(rounding) || rounding <= 0)
    stop("Invalid argument: 'rounding' must be positive !")
  .precipQC_check_depth(wet.threshold, "wet.threshold")
  .precipQC_check_unit(arid.wet.fraction, "arid.wet.fraction")

  values <- input$values
  years <- as.integer(format(input$dates, "%Y"))
  levels <- longest <- rep(0L, NCOL(values))
  assessed <- rep(FALSE, NCOL(values))
  border <- rep(NA_real_, NCOL(values))

  # Consecutive years with the same dominant rounded moving maximum imply truncation.
  for (j in seq_len(NCOL(values))) {
    finite <- is.finite(values[, j])
    if (!any(finite) || .precipQC_fraction(values[, j], wet.threshold) <
        arid.wet.fraction) next
    moving <- values[finite, j]
    moving.years <- years[finite]
    for (width in max.windows)
      moving <- zoo::rollapply(moving, width=width, align="center",
                               fill=NA_real_, partial=TRUE, FUN=max,
                               na.rm=TRUE)
    moving <- zoo::rollapply(moving, width=median.window, align="center",
                             fill=NA_real_, partial=TRUE, FUN=stats::median,
                             na.rm=TRUE)
    moving <- round(moving / rounding) * rounding
    annual <- tapply(moving, moving.years, function(z) {
      z <- unique(z[is.finite(z)])
      if (length(z) == 1L) z else NA_real_
    })
    all.years <- seq(min(years), max(years))
    annual <- as.numeric(annual[match(all.years,
                                      as.integer(names(annual)))])
    ok <- is.finite(annual) & annual > 0
    if (sum(ok) < 2L) next
    assessed[j] <- TRUE
    runs <- rle(ifelse(ok, as.character(annual), NA_character_))
    valid <- !is.na(runs$values)
    longest[j] <- if (any(valid)) max(runs$lengths[valid]) else 0L
    if (longest[j] >= level2.years) levels[j] <- 2L else
      if (longest[j] >= level1.years) levels[j] <- 1L
    border[j] <- as.numeric(runs$values[which.max(ifelse(valid,
                                                         runs$lengths, -1L))])
  }

  .precipQC_station_diagnostic(colnames(values), levels, assessed,
                                longest.years=longest,
                                border=border)

} # 'precipQC_truncation' END


.precipQC_digit_patterns <- function(values, dates, completeness=0.8) {

  # Summarize the set of observed tenths digits in sufficiently complete years.
  years <- format(dates, "%Y")
  groups <- split(seq_along(dates), years)
  expected <- .precipQC_year_days(names(groups))
  patterns <- vapply(groups, function(rows) {
    z <- values[rows]
    year <- format(dates[rows[1L]], "%Y")
    if (sum(is.finite(z)) < completeness * expected[year])
      return(NA_character_)
    digit <- abs(round(z[is.finite(z)], 1) * 10) %% 10
    paste(sort(unique(as.integer(round(digit)))), collapse=".")
  }, character(1))

  patterns[!is.na(patterns) & nzchar(patterns)]

} # '.precipQC_digit_patterns' END


precipQC_small_gaps <- function(x, completeness=0.8,
                                wet.threshold=0.1,
                                arid.wet.fraction=0.15) {

  # Diagnose absent small-value bins among complete years (EQC-02).
  input <- .precipQC_daily_input(x)
  .precipQC_check_unit(completeness, "completeness", include.zero=FALSE)
  .precipQC_check_depth(wet.threshold, "wet.threshold")
  .precipQC_check_unit(arid.wet.fraction, "arid.wet.fraction")
  values <- input$values
  years <- format(input$dates, "%Y")
  groups <- split(seq_along(input$dates), years)
  expected <- .precipQC_year_days(names(groups))
  level <- rep(0L, NCOL(values))
  assessed <- rep(FALSE, NCOL(values))
  missing.percent <- rep(NA_real_, NCOL(values))

  for (j in seq_len(NCOL(values))) {
    eligible <- vapply(groups, function(rows)
      sum(is.finite(values[rows, j])) >= completeness *
        expected[format(input$dates[rows[1L]], "%Y")],
      logical(1))
    if (!any(eligible)) next
    assessed[j] <- TRUE
    absent <- vapply(groups[eligible], function(rows) {
      z <- values[rows, j]
      vapply(0:4, function(lower)
        !any(z > lower & z < lower + 1, na.rm=TRUE), logical(1))
    }, logical(5))
    absent <- if (is.null(dim(absent))) matrix(absent, ncol=1L) else absent
    missing.percent[j] <- 100 * max(rowMeans(absent))
    patterns <- .precipQC_digit_patterns(values[, j], input$dates,
                                          completeness)
    limited.precision <- length(patterns) > 0L &&
      mean(vapply(strsplit(patterns, ".", fixed=TRUE), length,
                  integer(1)) <= 5L) > 0.25
    arid <- .precipQC_fraction(values[, j], wet.threshold) <
            arid.wet.fraction
    if (arid || limited.precision) {
      level[j] <- 0L
    } else if (missing.percent[j] >= 20) {
      level[j] <- 2L
    } else if (missing.percent[j] >= 1) {
      level[j] <- 1L
    }
  }

  .precipQC_station_diagnostic(colnames(values), level, assessed,
                                max.missing.bin.percent=missing.percent)

} # 'precipQC_small_gaps' END


precipQC_weekly_cycle <- function(x, wet.threshold=0.1, alpha=0.05,
                                  max.significant=2L,
                                  max.difference=0.1,
                                  arid.wet.fraction=0.05) {

  # Compare each weekday occurrence probability with the overall rate (EQC-03).
  input <- .precipQC_daily_input(x)
  alpha <- .precipQC_check_probability(alpha, "alpha")
  max.significant <- .precipQC_check_positive_integer(max.significant,
                                                       "max.significant")
  .precipQC_check_depth(wet.threshold, "wet.threshold")
  .precipQC_check_unit(max.difference, "max.difference")
  .precipQC_check_unit(arid.wet.fraction, "arid.wet.fraction")
  values <- input$values
  weekdays <- as.POSIXlt(input$dates)$wday + 1L
  level <- significant <- rep(0L, NCOL(values))
  assessed <- rep(FALSE, NCOL(values))
  difference <- rep(NA_real_, NCOL(values))

  for (j in seq_len(NCOL(values))) {
    finite <- is.finite(values[, j])
    if (sum(finite) == 0L) next
    wet.rate <- mean(values[finite, j] >= wet.threshold)
    if (wet.rate < arid.wet.fraction) {
      assessed[j] <- TRUE
      next
    }
    exposure <- tabulate(weekdays[finite], nbins=7L)
    wet <- tabulate(weekdays[finite & values[, j] >= wet.threshold],
                    nbins=7L)
    if (any(exposure == 0L)) next
    assessed[j] <- TRUE
    p.values <- vapply(seq_len(7L), function(day)
      stats::binom.test(wet[day], exposure[day], p=wet.rate,
                        alternative="two.sided")$p.value, numeric(1))
    probabilities <- wet / exposure
    rejected <- p.values < alpha
    significant[j] <- sum(rejected)
    if (any(rejected)) {
      comparison <- if (any(!rejected)) probabilities[!rejected] else wet.rate
      difference[j] <- max(abs(outer(probabilities[rejected], comparison,
                                      "-")))
      level[j] <- if (significant[j] > max.significant ||
                      difference[j] >= max.difference) 2L else 1L
    } else {
      difference[j] <- 0
    }
  }

  .precipQC_station_diagnostic(colnames(values), level, assessed,
                                significant.weekdays=significant,
                                max.probability.difference=difference)

} # 'precipQC_weekly_cycle' END


precipQC_precision <- function(x, completeness=0.8,
                               wet.threshold=0.1,
                               arid.wet.fraction=0.15) {

  # Diagnose changes in annual tenths-digit patterns (EQC-04).
  input <- .precipQC_daily_input(x)
  .precipQC_check_unit(completeness, "completeness", include.zero=FALSE)
  .precipQC_check_depth(wet.threshold, "wet.threshold")
  .precipQC_check_unit(arid.wet.fraction, "arid.wet.fraction")
  values <- input$values
  level <- rep(0L, NCOL(values))
  assessed <- rep(FALSE, NCOL(values))
  dominance <- rep(NA_real_, NCOL(values))

  for (j in seq_len(NCOL(values))) {
    patterns <- .precipQC_digit_patterns(values[, j], input$dates,
                                          completeness)
    if (length(patterns) == 0L) next
    assessed[j] <- TRUE
    dominance[j] <- max(table(patterns)) / length(patterns)
    arid <- .precipQC_fraction(values[, j], wet.threshold) <
            arid.wet.fraction
    if (arid || dominance[j] >= 0.7) {
      level[j] <- 0L
    } else if (dominance[j] >= 0.5) {
      level[j] <- 1L
    } else {
      level[j] <- 2L
    }
  }

  .precipQC_station_diagnostic(colnames(values), level, assessed,
                                dominant.pattern.fraction=dominance)

} # 'precipQC_precision' END


.precipQC_spatiotemporal_chunk <- function(targets, values, neighbour.index,
                                            probability) {

  # Evaluate SQC-06 independently for each target station.
  flags <- matrix(FALSE, nrow=NROW(values), ncol=length(targets),
                  dimnames=list(rownames(values), colnames(values)[targets]))
  for (position in seq_along(targets)) {
    j <- targets[position]
    neighbours <- neighbour.index[[j]]
    if (length(neighbours) == 0L) next
    pair.exceed <- matrix(FALSE, nrow=NROW(values),
                          ncol=length(neighbours))
    for (k in seq_along(neighbours)) {
      difference <- values[, j] - values[, neighbours[k]]
      limit <- stats::quantile(difference, probability, na.rm=TRUE,
                               names=FALSE, type=8)
      if (is.finite(limit))
        pair.exceed[, k] <- is.finite(difference) & difference >= limit
    }
    temporal <- abs(diff(values[, j]))
    temporal.limit <- stats::quantile(temporal, probability, na.rm=TRUE,
                                      names=FALSE, type=8)
    previous <- c(FALSE, is.finite(temporal) & temporal > temporal.limit)
    following <- c(is.finite(temporal) & temporal > temporal.limit, FALSE)
    flags[, position] <- rowSums(pair.exceed) == length(neighbours) &
                         previous & following & is.finite(values[, j])
  }

  flags

} # '.precipQC_spatiotemporal_chunk' END


.precipQC_spatiotemporal_core <- function(
  x, metadata, station.id, coords, n.neighbours, max.distance,
  probability, backend) {

  # Select the requested nearest located stations within the paper's radius.
  input <- .precipQC_daily_input(x)
  if (is.null(metadata))
    stop("Invalid argument: 'metadata' is required for the spatiotemporal test !")
  meta <- .precipQC_metadata(colnames(input$values), metadata, station.id,
                             coords)
  n.neighbours <- .precipQC_check_positive_integer(n.neighbours,
                                                    "n.neighbours")
  if (!is.numeric(max.distance) || length(max.distance) != 1L ||
      is.na(max.distance) || !is.finite(max.distance) || max.distance <= 0)
    stop("Invalid argument: 'max.distance' must be a positive finite number !")
  probability <- .precipQC_check_probability(probability, "probability")
  distance <- .precipQC_haversine(meta$metadata[[coords[1L]]],
                                  meta$metadata[[coords[2L]]])
  neighbours <- lapply(seq_len(NCOL(input$values)), function(j) {
    candidates <- which(is.finite(distance[j, ]) & distance[j, ] > 0 &
                        distance[j, ] <= max.distance)
    candidates <- candidates[order(distance[j, candidates])]
    if (length(candidates) < n.neighbours) integer() else
      utils::head(candidates, n.neighbours)
  })
  chunks <- .QC_parallel_chunks(NCOL(input$values), backend$nworkers)
  parts <- .QC_parallel_apply_shared(
    backend, chunks, ".precipQC_spatiotemporal_chunk",
    shared=list(values=input$values, neighbour.index=neighbours),
    probability=probability
  )
  flags <- do.call(cbind, parts)

  list(flags=.precipQC_zoo(flags, x),
       neighbours=stats::setNames(lapply(neighbours,
         function(index) colnames(input$values)[index]),
         colnames(input$values)))

} # '.precipQC_spatiotemporal_core' END


precipQC_spatiotemporal <- function(
  x, metadata, station.id="station", coords=c("lon", "lat"),
  n.neighbours=5L, max.distance=400, probability=0.9999,
  ncores=1L, parallel.type=c("socket", "fork", "serial"),
  cluster.nodes=NULL) {

  # Reuse the package parallel backend for standalone SQC-06 calls.
  backend <- .QC_parallel_setup(ncores, parallel.type, cluster.nodes,
                                NCOL(.precipQC_matrix(x)))
  on.exit(.QC_parallel_stop(backend), add=TRUE)
  .precipQC_spatiotemporal_core(
    x, metadata, station.id, coords, n.neighbours, max.distance,
    probability, backend
  )

} # 'precipQC_spatiotemporal' END


precipQC_enhanced_eligibility <- function(
  x, flags=NULL, min.calendar.years=10L, min.consecutive.years=5L,
  annual.days=255L) {

  # Apply the two record-length criteria used before SC-PREC4SA enhanced QC.
  input <- .precipQC_daily_input(x)
  min.calendar.years <- .precipQC_check_positive_integer(
    min.calendar.years, "min.calendar.years")
  min.consecutive.years <- .precipQC_check_positive_integer(
    min.consecutive.years, "min.consecutive.years")
  annual.days <- .precipQC_check_positive_integer(annual.days, "annual.days")
  values <- input$values
  if (!is.null(flags)) {
    if (!is.list(flags)) flags <- list(flags)
    for (flag in flags) {
      flag <- .precipQC_matrix(flag, allow.logical=TRUE)
      if (!identical(dim(flag), dim(values)))
        stop("Invalid argument: every element of 'flags' must match 'x' !")
      values[flag] <- NA_real_
    }
  }

  month.day <- format(input$dates, "%m-%d")
  year <- as.integer(format(input$dates, "%Y"))
  all.years <- seq(min(year), max(year))
  eligible <- rep(FALSE, NCOL(values))
  calendar.days <- longest <- rep(0L, NCOL(values))
  for (j in seq_len(NCOL(values))) {
    daily.years <- tapply(is.finite(values[, j]), month.day, sum)
    daily.years <- daily.years[names(daily.years) != "02-29"]
    calendar.days[j] <- sum(daily.years >= min.calendar.years)
    annual <- vapply(all.years, function(target)
      sum(is.finite(values[year == target, j])), integer(1))
    runs <- rle(annual >= annual.days)
    longest[j] <- if (any(runs$values)) max(runs$lengths[runs$values]) else 0L
    eligible[j] <- calendar.days[j] >= 365L &&
                   longest[j] >= min.consecutive.years
  }

  data.frame(station=colnames(values), eligible=eligible,
             calendar.days=calendar.days, longest.complete.run=longest,
             stringsAsFactors=FALSE)

} # 'precipQC_enhanced_eligibility' END


.precipQC_rv_predict <- function(reference, predictors, candidate,
                                 wet.threshold, wet.probability) {

  # Handle constant reference fields before fitting local GLMs.
  finite <- is.finite(reference) & stats::complete.cases(predictors)
  reference <- reference[finite]
  predictors <- predictors[finite, , drop=FALSE]
  n.reference <- length(reference)
  if (n.reference == 0L)
    return(c(prediction=NA_real_, standard.error=NA_real_,
             wet.probability=NA_real_, n.references=0))
  if (stats::var(reference) == 0)
    return(c(prediction=reference[1L], standard.error=0,
             wet.probability=as.numeric(reference[1L] >= wet.threshold),
             n.references=n.reference))

  # Standardize covariates to improve numerical stability in small daily fits.
  centre <- colMeans(predictors)
  scale <- apply(predictors, 2L, stats::sd)
  keep <- is.finite(scale) & scale > sqrt(.Machine$double.eps)
  design <- cbind(1, sweep(sweep(predictors[, keep, drop=FALSE], 2L,
                                centre[keep]), 2L, scale[keep], "/"))
  target <- c(1, (candidate[keep] - centre[keep]) / scale[keep])
  wet <- as.numeric(reference >= wet.threshold)
  occurrence <- mean(wet)
  if (length(unique(wet)) > 1L && NROW(design) > NCOL(design)) {
    fit <- try(suppressWarnings(stats::glm.fit(
      design, wet, family=stats::binomial())), silent=TRUE)
    if (!inherits(fit, "try-error")) {
      coefficient <- fit$coefficients
      if (all(is.finite(coefficient)))
        occurrence <- stats::plogis(sum(target * coefficient))
    }
  }

  # Fit magnitude only to wet references, with a stable weighted-mean fallback.
  wet.rows <- wet == 1L
  magnitude <- if (any(wet.rows)) mean(reference[wet.rows]) else 0
  standard.error <- if (sum(wet.rows) > 1L)
    stats::sd(reference[wet.rows]) else 0
  if (sum(wet.rows) > NCOL(design)) {
    fit <- try(stats::lm.fit(design[wet.rows, , drop=FALSE],
                             log1p(reference[wet.rows])), silent=TRUE)
    if (!inherits(fit, "try-error") && all(is.finite(fit$coefficients))) {
      magnitude <- expm1(sum(target * fit$coefficients))
      residual <- fit$residuals
      degrees <- max(1L, length(residual) - NCOL(design))
      standard.error <- expm1(sqrt(sum(residual^2) / degrees))
    }
  }
  prediction <- if (occurrence > wet.probability)
    max(0, magnitude) else 0

  c(prediction=prediction, standard.error=max(0, standard.error),
    wet.probability=occurrence, n.references=n.reference)

} # '.precipQC_rv_predict' END


.precipQC_rv_chunk <- function(targets, values, fill.mask, distance,
                               predictors, radius, min.neighbours,
                               max.neighbours, wet.threshold,
                               wet.probability) {

  # Estimate all eligible target-day RVs for one station chunk and one cycle.
  output <- vector("list", length(targets))
  for (position in seq_along(targets)) {
    j <- targets[position]
    result <- matrix(NA_real_, nrow=NROW(values), ncol=4L,
                     dimnames=list(NULL, c("prediction", "standard.error",
                                           "wet.probability", "n.references")))
    if (!all(is.finite(predictors[j, ]))) {
      output[[position]] <- result
      next
    }
    neighbours <- which(is.finite(distance[j, ]) & distance[j, ] > 0 &
                        distance[j, ] <= radius &
                        stats::complete.cases(predictors))
    neighbours <- neighbours[order(distance[j, neighbours])]
    neighbours <- utils::head(neighbours, max.neighbours)
    if (length(neighbours) < min.neighbours) {
      output[[position]] <- result
      next
    }
    for (row in which(fill.mask[, j])) {
      available <- neighbours[is.finite(values[row, neighbours])]
      if (length(available) < min.neighbours) next
      available <- utils::head(available, max.neighbours)
      result[row, ] <- .precipQC_rv_predict(
        values[row, available], predictors[available, , drop=FALSE],
        predictors[j, ], wet.threshold, wet.probability
      )
    }
    output[[position]] <- result
  }

  output

} # '.precipQC_rv_chunk' END


.precipQC_rv_core <- function(
  x, metadata, station.id, coords, elevation, covariates, radii,
  min.neighbours, max.neighbours, wet.threshold, wet.probability,
  fill.mask, backend) {

  # Validate metadata and construct the selected numeric topographic predictors.
  input <- .precipQC_daily_input(x)
  meta <- .precipQC_metadata(colnames(input$values), metadata, station.id,
                             coords, elevation)
  if (is.null(metadata))
    stop("Invalid argument: 'metadata' is required for RV gap filling !")
  if (is.null(covariates))
    covariates <- c(coords, elevation)
  covariates <- unique(covariates[!is.na(covariates) & nzchar(covariates)])
  if (length(covariates) == 0L || !all(covariates %in% names(meta$metadata)) ||
      !all(vapply(meta$metadata[covariates], is.numeric, logical(1))))
    stop("Invalid argument: 'covariates' must select numeric metadata columns !")
  predictors <- as.matrix(meta$metadata[covariates])
  distance <- .precipQC_haversine(meta$metadata[[coords[1L]]],
                                  meta$metadata[[coords[2L]]])
  min.neighbours <- .precipQC_check_positive_integer(min.neighbours,
                                                      "min.neighbours")
  max.neighbours <- .precipQC_check_positive_integer(max.neighbours,
                                                      "max.neighbours")
  if (max.neighbours < min.neighbours)
    stop("Invalid arguments: 'max.neighbours' must be at least 'min.neighbours' !")
  if (!is.numeric(radii) || length(radii) == 0L || anyNA(radii) ||
      any(!is.finite(radii)) || any(radii <= 0))
    stop("Invalid argument: 'radii' must contain positive finite distances !")
  if (!is.numeric(wet.threshold) || length(wet.threshold) != 1L ||
      is.na(wet.threshold) || !is.finite(wet.threshold) || wet.threshold < 0)
    stop("Invalid argument: 'wet.threshold' must be non-negative !")
  wet.probability <- .precipQC_check_probability(wet.probability,
                                                  "wet.probability")
  if (is.null(fill.mask)) fill.mask <- is.na(input$values)
  if (zoo::is.zoo(fill.mask)) fill.mask <- zoo::coredata(fill.mask)
  fill.mask <- as.matrix(fill.mask)
  if (!is.logical(fill.mask) || !identical(dim(fill.mask), dim(input$values)) ||
      anyNA(fill.mask))
    stop("Invalid argument: 'fill.mask' must be a non-missing logical matrix matching 'x' !")

  # Preserve observed values and add predictions sequentially over widening radii.
  filled <- input$values
  prediction <- standard.error <- probability <-
    matrix(NA_real_, nrow=NROW(filled), ncol=NCOL(filled),
           dimnames=dimnames(filled))
  references <- cycle <- matrix(NA_integer_, nrow=NROW(filled),
                                ncol=NCOL(filled), dimnames=dimnames(filled))
  remaining <- fill.mask
  chunks <- .QC_parallel_chunks(NCOL(filled), backend$nworkers)
  for (cycle.number in seq_along(radii)) {
    parts <- .QC_parallel_apply_shared(
      backend, chunks, ".precipQC_rv_chunk",
      shared=list(values=filled, fill.mask=remaining, distance=distance,
                  predictors=predictors), radius=radii[cycle.number],
      min.neighbours=min.neighbours, max.neighbours=max.neighbours,
      wet.threshold=wet.threshold, wet.probability=wet.probability
    )
    station.results <- unlist(parts, recursive=FALSE)
    for (j in seq_len(NCOL(filled))) {
      result <- station.results[[j]]
      rows <- which(remaining[, j] & is.finite(result[, "prediction"]))
      if (length(rows) == 0L) next
      filled[rows, j] <- prediction[rows, j] <- result[rows, "prediction"]
      standard.error[rows, j] <- result[rows, "standard.error"]
      probability[rows, j] <- result[rows, "wet.probability"]
      references[rows, j] <- as.integer(result[rows, "n.references"])
      cycle[rows, j] <- cycle.number
      remaining[rows, j] <- FALSE
    }
  }

  list(
    filled=.precipQC_zoo(filled, x),
    prediction=.precipQC_zoo(prediction, x),
    standard.error=.precipQC_zoo(standard.error, x),
    wet.probability=.precipQC_zoo(probability, x),
    n.references=.precipQC_zoo(references, x),
    cycle=.precipQC_zoo(cycle, x),
    unfilled=.precipQC_zoo(remaining, x),
    settings=list(method="SC-PREC4SA reference-value GLM adaptation",
                  radii=radii, min.neighbours=min.neighbours,
                  max.neighbours=max.neighbours,
                  wet.threshold=wet.threshold,
                  wet.probability=wet.probability,
                  covariates=covariates)
  )

} # '.precipQC_rv_core' END


precipQC_rv <- function(
  x, metadata, station.id="station", coords=c("lon", "lat"),
  elevation=NULL, covariates=NULL, radii=c(175, 275, 650),
  min.neighbours=8L, max.neighbours=16L, wet.threshold=0.1,
  wet.probability=0.5, fill.mask=NULL, ncores=1L,
  parallel.type=c("socket", "fork", "serial"), cluster.nodes=NULL) {

  # Create one reusable backend for the three widening reference-value cycles.
  backend <- .QC_parallel_setup(ncores, parallel.type, cluster.nodes,
                                NCOL(.precipQC_matrix(x)))
  on.exit(.QC_parallel_stop(backend), add=TRUE)
  output <- .precipQC_rv_core(
    x, metadata, station.id, coords, elevation, covariates, radii,
    min.neighbours, max.neighbours, wet.threshold, wet.probability,
    fill.mask, backend
  )
  class(output) <- c("precipQC_rv", "list")
  output

} # 'precipQC_rv' END
