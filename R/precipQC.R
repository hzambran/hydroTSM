# File precipQC.R
# Part of the hydroTSM R package, https://github.com/hzambran/hydroTSM ;
#                                 https://CRAN.R-project.org/package=hydroTSM
# Copyright 2026 Mauricio Zambrano-Bigiarini
# Distributed under GPL 2 or later

################################################################################
# Daily and sub-daily precipitation quality-control workflows                  #
################################################################################

.precipQC_validate_logical <- function(x, name) {

  if (!is.logical(x) || length(x) != 1L || is.na(x))
    stop("Invalid argument: '", name, "' must be a logical value !")

  x

} # '.precipQC_validate_logical' END


.precipQC_progress <- function(verbose, ...) {

  # Use message() so progress can be captured independently of results.
  if (verbose)
    message("[precipQC] ", ...)

  invisible(NULL)

} # '.precipQC_progress' END


.precipQC_checks <- function(checks, defaults) {

  if (!is.logical(checks) || is.null(names(checks)) || anyNA(checks) ||
      any(!nzchar(names(checks))) || anyDuplicated(names(checks)))
    stop("Invalid argument: 'checks' must be a named logical vector !")

  unknown <- setdiff(names(checks), names(defaults))
  if (length(unknown) > 0L)
    stop("Invalid argument: unknown checks: ", paste(unknown, collapse=", "),
         " !")

  defaults[names(checks)] <- checks
  defaults

} # '.precipQC_checks' END


.precipQC_validate_common <- function(x, metadata, station.id, coords,
                                      resolution, elevation=NULL) {

  values <- .precipQC_matrix(x)
  datetimes <- zoo::index(x)

  if (NROW(values) < 2L)
    stop("Invalid argument: 'x' must contain at least two time steps !")
  if (length(datetimes) != NROW(values))
    stop("Invalid argument: the time index and values in 'x' must have the same length !")

  if (resolution == "subdaily") {
    if (!inherits(datetimes, "POSIXt"))
      stop("Invalid argument: sub-daily 'x' must have a POSIXt time index !")
    delta <- as.numeric(diff(as.POSIXct(datetimes)), units="secs")
    if (any(!is.finite(delta)) || any(delta <= 0))
      stop("Invalid argument: 'time(x)' must be strictly increasing and must not contain duplicated values !")

    rounded <- as.character(round(delta))
    interval.seconds <- as.numeric(names(sort(table(rounded),
                                               decreasing=TRUE))[1L])
    if (!is.finite(interval.seconds) || interval.seconds >= 86400)
      stop("Invalid argument: 'x' must have a sub-daily temporal resolution !")

    ratio <- delta / interval.seconds
    if (any(abs(ratio - round(ratio)) > 1e-6))
      stop("Invalid argument: all time steps in 'x' must be integer multiples of the modal temporal resolution !")
    expected <- floor(as.numeric(difftime(max(datetimes), min(datetimes),
                                          units="secs")) /
                      interval.seconds) + 1L
    interval.hours <- interval.seconds / 3600
  } else {
    if (!(inherits(datetimes, "Date") || inherits(datetimes, "POSIXt")))
      stop("Invalid argument: daily 'x' must have a Date or POSIXt time index !")
    date.index <- as.Date(datetimes)
    delta <- as.numeric(diff(date.index))
    if (any(!is.finite(delta)) || any(delta <= 0))
      stop("Invalid argument: 'time(x)' must be strictly increasing and must not contain duplicated days !")
    expected <- as.integer(max(date.index) - min(date.index)) + 1L
    interval.hours <- 24
  }

  stations <- colnames(values)
  if (anyNA(stations) || any(!nzchar(stations)) || anyDuplicated(stations))
    stop("Invalid argument: every column in 'x' must have a unique, non-empty station name !")

  meta <- .precipQC_metadata(stations, metadata, station.id, coords,
                             elevation)
  x <- zoo::zoo(values, datetimes)

  list(x=x, values=values, datetimes=datetimes, stations=stations,
       metadata=meta$metadata, station.id=meta$station.id,
       coords=meta$coords, elevation=meta$elevation,
       has.coords=meta$has.coords, has.elevation=meta$has.elevation,
       coordinate.available=meta$coordinate.available,
       expected=expected,
       interval.hours=interval.hours)

} # '.precipQC_validate_common' END


.precipQC_rollsum <- function(x, width) {

  width <- .precipQC_check_positive_integer(width, "width")
  if (width == 1L)
    return(x)

  zoo::rollapply(x, width=width, align="right", fill=NA_real_,
                 by.column=TRUE,
                 FUN=function(z) {
                   if (anyNA(z)) NA_real_ else sum(z)
                 })

} # '.precipQC_rollsum' END


.precipQC_expand_aggregate_flags <- function(flags, width, x) {

  aggregated <- .precipQC_matrix(flags, allow.logical=TRUE)
  expanded <- matrix(FALSE, nrow=NROW(aggregated), ncol=NCOL(aggregated),
                     dimnames=dimnames(aggregated))
  flagged <- which(aggregated, arr.ind=TRUE)

  if (NROW(flagged) > 0L) {
    for (k in seq_len(NROW(flagged))) {
      row <- flagged[k, "row"]
      column <- flagged[k, "col"]
      expanded[max(1L, row - width + 1L):row, column] <- TRUE
    }
  }

  .precipQC_zoo(expanded, x)

} # '.precipQC_expand_aggregate_flags' END


.precipQC_weekday_subdaily <- function(x, interval.hours, min.coverage,
                                       wet.threshold, min.wet.days,
                                       alpha, underreporting.ratio) {

  if (!is.numeric(min.coverage) || length(min.coverage) != 1L ||
      is.na(min.coverage) || !is.finite(min.coverage) ||
      min.coverage <= 0 || min.coverage > 1)
    stop("Invalid argument: 'weekday.min.coverage' must be in (0, 1] !")

  values <- .precipQC_matrix(x)
  dates <- as.Date(zoo::index(x))
  all.dates <- seq(min(dates), max(dates), by="day")
  day.index <- match(dates, all.dates)
  expected <- max(1L, as.integer(round(24 / interval.hours)))
  daily.values <- matrix(NA_real_, nrow=length(all.dates),
                         ncol=NCOL(values),
                         dimnames=list(NULL, colnames(values)))

  for (j in seq_len(NCOL(values))) {
    daily.values[, j] <- vapply(seq_along(all.dates), function(i) {
      z <- values[day.index == i, j]
      observed <- sum(is.finite(z))
      if (observed / expected < min.coverage) NA_real_ else
        sum(z[is.finite(z)])
    }, numeric(1))
  }

  daily <- zoo::zoo(daily.values, all.dates)
  daily.flags <- .precipQC_matrix(precipQC_weekday(
    daily, wet.threshold=wet.threshold, min.wet.days=min.wet.days,
    alpha=alpha, underreporting.ratio=underreporting.ratio
  ), allow.logical=TRUE)

  flags <- matrix(FALSE, nrow=NROW(values), ncol=NCOL(values),
                  dimnames=dimnames(values))
  for (j in seq_len(NCOL(values)))
    flags[, j] <- daily.flags[day.index, j] &
                  is.finite(values[, j]) & values[, j] < wet.threshold

  .precipQC_zoo(flags, x)

} # '.precipQC_weekday_subdaily' END


.precipQC_add_spatial <- function(flags, x, widths, labels, metadata,
                                  station.id, coords, n.neighbours,
                                  max.distance, min.neighbours,
                                  min.overlap, min.correlation,
                                  cr.threshold, wet.threshold,
                                  elevation=NULL, elevation.scale=500,
                                  max.candidates=200L,
                                  selection.samples=2048L,
                                  verbose=FALSE, backend) {

  native.estimate <- NULL
  native.score <- NULL
  neighbours <- NULL

  # Build geometry and select neighbours once for all accumulation scales.
  values <- .precipQC_matrix(x)
  context <- .QC_spatial_context(
    values, metadata=metadata, station.id=station.id, coords=coords,
    max.distance=max.distance, n.neighbours=n.neighbours,
    max.candidates=max.candidates, elevation=elevation,
    elevation.scale=elevation.scale, screen.method="spearman"
  )
  neighbour.selection <- .precipQC_neighbours(
    values, n.neighbours=n.neighbours, min.overlap=min.overlap,
    min.correlation=min.correlation, selection.samples=selection.samples,
    context=context, backend=backend
  )
  neighbour.names <- lapply(neighbour.selection$index,
                            function(i) colnames(values)[i])

  for (i in seq_along(widths)) {
    # Report each scale because spatial checks are usually the slowest stage.
    .precipQC_progress(verbose, "Running ", labels[i],
                       " spatial-consistency check ...")
    width <- widths[i]
    aggregated <- .precipQC_rollsum(x, width)
    result <- .precipQC_spatial_core(
      aggregated, metadata=metadata, station.id=station.id, coords=coords,
      n.neighbours=n.neighbours, max.distance=max.distance,
      min.neighbours=min.neighbours, min.overlap=min.overlap,
      min.correlation=min.correlation, cr.threshold=cr.threshold,
      wet.threshold=wet.threshold, elevation=elevation,
      elevation.scale=elevation.scale, max.candidates=max.candidates,
      selection.samples=selection.samples, context=context,
      neighbours=neighbour.selection, keep.diagnostics=width == 1L,
      backend=backend
    )
    flags[[labels[i]]] <- .precipQC_expand_aggregate_flags(result$flags,
                                                            width, x)
    if (width == 1L) {
      native.estimate <- result$estimate
      native.score <- result$scores
      neighbours <- neighbour.names
    }
  }

  list(flags=flags, estimate=native.estimate, score=native.score,
       neighbours=neighbours, context=context,
       neighbour.selection=neighbour.selection)

} # '.precipQC_add_spatial' END


.precipQC_empty_breakpoint <- function(stations) {

  data.frame(station=stations, breakpoint.year=NA_integer_,
             indicator=NA_character_, p.value=NA_real_,
             relative.change=NA_real_, n.indicators=0L, flagged=FALSE,
             stringsAsFactors=FALSE)

} # '.precipQC_empty_breakpoint' END


.precipQC_finish <- function(prepared, flags, breakpoint,
                             correction, max.missing, max.suspicious,
                             min.years, min.evidence, hard.tests,
                             discard.breakpoint, spatial.estimate,
                             spatial.score, neighbours, resolution,
                             settings, object.class="precipQC",
                             report.suspicious.tests=TRUE,
                             station.tests=NULL,
                             discard.station.tests=character()) {

  correction <- match.arg(correction, c("none", "set_na", "spatial"))
  min.evidence <- .precipQC_check_positive_integer(min.evidence,
                                                    "min.evidence")
  discard.breakpoint <- .precipQC_validate_logical(discard.breakpoint,
                                                    "discard.breakpoint")

  for (arg in c("max.missing", "max.suspicious")) {
    value <- get(arg)
    if (!is.numeric(value) || length(value) != 1L || is.na(value) ||
        !is.finite(value) || value < 0 || value > 1)
      stop("Invalid argument: '", arg, "' must be in [0, 1] !")
  }
  if (!is.numeric(min.years) || length(min.years) != 1L ||
      is.na(min.years) || !is.finite(min.years) || min.years < 0)
    stop("Invalid argument: 'min.years' must be a non-negative number !")

  values <- prepared$values
  flag.matrices <- lapply(flags, .precipQC_matrix, allow.logical=TRUE)
  ntests <- if (length(flag.matrices) == 0L) {
    matrix(0L, nrow=NROW(values), ncol=NCOL(values),
           dimnames=dimnames(values))
  } else {
    Reduce(`+`, lapply(flag.matrices, function(z) z * 1L))
  }
  any.flag <- ntests > 0L

  hard <- matrix(FALSE, nrow=NROW(values), ncol=NCOL(values),
                 dimnames=dimnames(values))
  active.hard <- intersect(hard.tests, names(flag.matrices))
  if (length(active.hard) > 0L)
    hard <- Reduce(`|`, flag.matrices[active.hard])

  confirmed <- hard | ntests >= min.evidence
  corrected <- values
  correction.method <- matrix("none", nrow=NROW(values), ncol=NCOL(values),
                              dimnames=dimnames(values))

  spatial.values <- if (is.null(spatial.estimate)) {
    matrix(NA_real_, nrow=NROW(values), ncol=NCOL(values),
           dimnames=dimnames(values))
  } else {
    .precipQC_matrix(spatial.estimate)
  }

  if (correction == "set_na") {
    corrected[confirmed] <- NA_real_
    correction.method[confirmed] <- "set_na"
  } else if (correction == "spatial") {
    replace.spatial <- confirmed & is.finite(spatial.values)
    corrected[replace.spatial] <- spatial.values[replace.spatial]
    correction.method[replace.spatial] <- "spatial"
    replace.na <- confirmed & !replace.spatial
    corrected[replace.na] <- NA_real_
    correction.method[replace.na] <- "set_na"
  }

  observed <- colSums(is.finite(values))
  missing.percent <- pmax(0, 1 - observed / prepared$expected)
  review.count <- colSums(any.flag)
  suspicious.count <- colSums(confirmed)
  denominator <- pmax(1, observed)
  review.percent <- review.count / denominator
  suspicious.percent <- suspicious.count / denominator

  # Identify tests that flagged observations retained as confirmed rejections.
  suspicious.tests <- rep(NA_character_, NCOL(values))
  if (report.suspicious.tests && length(flag.matrices) > 0L) {
    for (j in seq_len(NCOL(values))) {
      contributing.tests <- character()
      for (test.name in names(flag.matrices)) {
        contributes <- flag.matrices[[test.name]][, j] & confirmed[, j]
        if (any(contributes, na.rm=TRUE))
          contributing.tests <- c(contributing.tests, test.name)
      } # FOR test.name end
      if (length(contributing.tests) > 0L)
        suspicious.tests[j] <- paste(contributing.tests, collapse=", ")
    } # FOR j end
  }
  record.years <- if (resolution == "daily") {
    prepared$expected / 365.25
  } else {
    prepared$expected * prepared$interval.hours / (24 * 365.25)
  }

  bp <- breakpoint[match(prepared$stations, breakpoint$station),,
                   drop=FALSE]
  station.diagnostics <- NULL
  station.level2.tests <- rep(NA_character_, length(prepared$stations))
  station.discard <- rep(FALSE, length(prepared$stations))
  if (!is.null(station.tests)) {
    if (!is.list(station.tests) || is.null(names(station.tests)) ||
        any(!nzchar(names(station.tests))) || anyDuplicated(names(station.tests)))
      stop("Invalid internal argument: 'station.tests' must be a named list !")
    diagnostics <- vector("list", length(station.tests))
    for (i in seq_along(station.tests)) {
      test.name <- names(station.tests)[i]
      diagnostic <- station.tests[[i]]
      if (!is.data.frame(diagnostic) ||
          !all(c("station", "level") %in% names(diagnostic)))
        stop("Invalid internal station diagnostic: '", test.name, "' !")
      diagnostic <- diagnostic[match(prepared$stations,
                                     diagnostic$station), , drop=FALSE]
      if (anyNA(diagnostic$station))
        stop("Invalid internal station diagnostic alignment: '",
             test.name, "' !")
      level2 <- diagnostic$level == 2L
      for (j in which(level2)) {
        station.level2.tests[j] <- paste(
          c(if (!is.na(station.level2.tests[j])) station.level2.tests[j],
            test.name), collapse=", "
        )
      }
      if (test.name %in% discard.station.tests)
        station.discard <- station.discard | level2
      keep <- setdiff(names(diagnostic), "station")
      diagnostics[[i]] <- diagnostic[, keep, drop=FALSE]
      names(diagnostics[[i]]) <- paste0(test.name, ".", keep)
    }
    station.diagnostics <- do.call(cbind, diagnostics)
  }
  accept <- missing.percent <= max.missing &
            suspicious.percent <= max.suspicious &
            record.years >= min.years & !station.discard
  if (discard.breakpoint)
    accept <- accept & !bp$flagged

  reasons <- character(length(accept))
  for (j in seq_along(accept)) {
    why <- character()
    if (missing.percent[j] > max.missing)
      why <- c(why, "missing fraction exceeds limit")
    if (suspicious.percent[j] > max.suspicious) {
      suspicious.reason <- "suspicious fraction exceeds limit"
      if (report.suspicious.tests && !is.na(suspicious.tests[j]))
        suspicious.reason <- paste0(suspicious.reason, " (tests: ",
                                    suspicious.tests[j], ")")
      why <- c(why, suspicious.reason)
    }
    if (record.years < min.years)
      why <- c(why, "record is shorter than required")
    if (discard.breakpoint && isTRUE(bp$flagged[j]))
      why <- c(why, "large statistically significant breakpoint")
    if (station.discard[j])
      why <- c(why, paste0("SC-PREC4SA enhanced QC level 2 (tests: ",
                          station.level2.tests[j], ")"))
    reasons[j] <- if (length(why) == 0L) "within acceptance limits" else
                  paste(why, collapse="; ")
  }

  station.summary <- data.frame(
    station=prepared$stations,
    expected=rep(prepared$expected, length(prepared$stations)),
    observed=observed,
    missing.percent=missing.percent,
    review.count=review.count,
    review.percent=review.percent,
    suspicious.count=suspicious.count,
    suspicious.percent=suspicious.percent,
    breakpoint.year=bp$breakpoint.year,
    breakpoint.indicator=bp$indicator,
    breakpoint.p.value=bp$p.value,
    breakpoint.relative.change=bp$relative.change,
    breakpoint.n.indicators=bp$n.indicators,
    breakpoint.flag=bp$flagged,
    record.years=rep(record.years, length(prepared$stations)),
    recommendation=ifelse(accept, "accept", "discard"),
    reason=reasons,
    stringsAsFactors=FALSE
  )
  if (report.suspicious.tests)
    station.summary$suspicious.tests <- suspicious.tests
  if (!is.null(station.diagnostics))
    station.summary <- cbind(station.summary, station.diagnostics)
  if (!is.null(station.tests))
    station.summary$enhanced.level2.tests <- station.level2.tests

  metadata <- prepared$metadata
  diagnostics <- station.summary[, setdiff(names(station.summary), "station"),
                                 drop=FALSE]
  metadata <- cbind(metadata, diagnostics)
  accepted.metadata <- metadata[accept, , drop=FALSE]
  discarded.metadata <- metadata[!accept, , drop=FALSE]

  flagged <- which(any.flag, arr.ind=TRUE)
  if (NROW(flagged) == 0L) {
    suspicious <- data.frame(
      time=prepared$datetimes[integer()], station=character(),
      original=numeric(), spatial.estimate=numeric(),
      spatial.score=numeric(), n.tests=integer(), tests=character(),
      action=character(), corrected=numeric(), correction=character(),
      stringsAsFactors=FALSE
    )
  } else {
    test.names <- vapply(seq_len(NROW(flagged)), function(k) {
      row <- flagged[k, "row"]
      column <- flagged[k, "col"]
      paste(names(flag.matrices)[vapply(flag.matrices,
        function(z) isTRUE(z[row, column]), logical(1))], collapse=", ")
    }, character(1))

    score.values <- if (is.null(spatial.score)) {
      matrix(NA_real_, nrow=NROW(values), ncol=NCOL(values))
    } else {
      .precipQC_matrix(spatial.score)
    }
    linear <- cbind(flagged[, "row"], flagged[, "col"])
    suspicious <- data.frame(
      time=prepared$datetimes[flagged[, "row"]],
      station=prepared$stations[flagged[, "col"]],
      original=values[linear],
      spatial.estimate=spatial.values[linear],
      spatial.score=score.values[linear],
      n.tests=ntests[linear],
      tests=test.names,
      action=ifelse(confirmed[linear], "reject", "review"),
      corrected=corrected[linear],
      correction=correction.method[linear],
      stringsAsFactors=FALSE
    )
  }

  changed <- which(correction.method != "none", arr.ind=TRUE)
  if (NROW(changed) == 0L) {
    corrections <- suspicious[FALSE,
      c("time", "station", "original", "corrected", "correction"),
      drop=FALSE]
  } else {
    linear <- cbind(changed[, "row"], changed[, "col"])
    corrections <- data.frame(
      time=prepared$datetimes[changed[, "row"]],
      station=prepared$stations[changed[, "col"]],
      original=values[linear], corrected=corrected[linear],
      correction=correction.method[linear], stringsAsFactors=FALSE
    )
  }

  accepted <- which(accept)
  accepted.data <- zoo::zoo(values[, accepted, drop=FALSE],
                            prepared$datetimes)
  accepted.corrected <- zoo::zoo(corrected[, accepted, drop=FALSE],
                                 prepared$datetimes)

  out <- list(
    accepted.metadata=accepted.metadata,
    discarded.metadata=discarded.metadata,
    accepted.data=accepted.data,
    accepted.corrected=accepted.corrected,
    suspicious=suspicious,
    corrections=corrections,
    flags=flags,
    flag.count=.precipQC_zoo(ntests, prepared$x),
    rejected=.precipQC_zoo(confirmed, prepared$x),
    station.summary=station.summary,
    breakpoint=breakpoint,
    spatial.estimate=spatial.estimate,
    spatial.score=spatial.score,
    neighbours=neighbours,
    settings=settings
  )
  class(out) <- c(object.class, "list")
  out

} # '.precipQC_finish' END


.precipQC_daily_station_part <- function(part, checks, parameters,
                                         nstations) {

  # Run station-local daily tests on one balanced column subset.
  x <- part$x
  flags <- list()
  if (checks["duplicate"])
    flags$duplicate <- precipQC_duplicate(
      x, min.month.values=parameters$duplicate.min.month,
      min.year.values=parameters$duplicate.min.year,
      min.nonzero=parameters$duplicate.min.nonzero,
      wet.threshold=parameters$wet.threshold
    )
  if (checks["frequency"])
    flags$frequency <- precipQC_frequency(
      x, window=parameters$frequency.window,
      min.samples=parameters$frequency.min.samples,
      wet.threshold=parameters$wet.threshold
    )
  if (checks["gap"])
    flags$gap <- precipQC_gap(
      x, gap=parameters$gap.threshold,
      min.samples=parameters$gap.min.samples,
      wet.threshold=parameters$wet.threshold
    )
  if (checks["climatology"])
    flags$climatology <- precipQC_climatology(
      x, group="dayofyear", window=parameters$climatology.window,
      prob=parameters$climatology.prob, z=parameters$climatology.z,
      min.samples=parameters$climatology.min.samples,
      wet.threshold=parameters$wet.threshold
    )
  if (checks["persistence"]) {
    threshold <- .QC_station_parameter(
      parameters$persistence.threshold, part$index, nstations,
      "persistence.threshold"
    )
    flags$persistence <- precipQC_persistence(
      x, high.threshold=threshold, high.run=parameters$persistence.run,
      long.run=Inf, wet.threshold=parameters$wet.threshold
    )
  }
  if (checks["accumulation"])
    flags$accumulation <- precipQC_accumulation(
      x, interval.hours=24, preceding.hours=24, following.hours=0,
      threshold.factor=2, wet.threshold=parameters$wet.threshold,
      missing.only=TRUE
    )
  if (checks["weekday"])
    flags$weekday <- precipQC_weekday(
      x, wet.threshold=parameters$wet.threshold,
      min.wet.days=parameters$weekday.min.wet,
      alpha=parameters$weekday.alpha,
      underreporting.ratio=parameters$weekday.ratio
    )
  if (checks["zero.repetition"])
    flags$zero_repetition <- precipQC_zero_repetition(
      x, completeness=parameters$zero.completeness,
      iqr.factor=parameters$zero.iqr,
      wet.threshold=parameters$wet.threshold
    )
  if (checks["duplicate.month"])
    flags$duplicate_month <- precipQC_duplicate_sequence(
      x, mode="subsequent_month", max.lag=parameters$sequence.max.lag,
      min.equal=parameters$sequence.min.equal,
      min.correlation=parameters$sequence.min.correlation,
      dry.threshold=parameters$sequence.dry.threshold
    )
  if (checks["duplicate.yearmonth"])
    flags$duplicate_yearmonth <- precipQC_duplicate_sequence(
      x, mode="subsequent_year_month",
      max.lag=parameters$sequence.max.lag,
      min.equal=parameters$sequence.min.equal,
      min.correlation=parameters$sequence.min.correlation,
      dry.threshold=parameters$sequence.dry.threshold
    )
  if (checks["zscore"])
    flags$zscore <- precipQC_zscore(
      x, window=parameters$zscore.window, z=parameters$zscore.z,
      min.years=parameters$zscore.min.years,
      iterations=parameters$zscore.iterations,
      wet.threshold=parameters$wet.threshold
    )
  if (checks["unique.dry"])
    flags$unique_dry <- precipQC_unique_dry(
      x, min.unique=parameters$unique.min,
      dry.fraction=parameters$unique.dry.fraction,
      wet.threshold=parameters$wet.threshold
    )

  # Keep enhanced checks as station-level levels rather than point flags.
  enhanced <- list()
  if (checks["truncation"])
    enhanced$truncation <- precipQC_truncation(
      x, wet.threshold=parameters$wet.threshold
    )
  if (checks["small.gaps"])
    enhanced$small_gaps <- precipQC_small_gaps(
      x, completeness=parameters$enhanced.completeness,
      wet.threshold=parameters$wet.threshold
    )
  if (checks["weekly.cycle"])
    enhanced$weekly_cycle <- precipQC_weekly_cycle(
      x, wet.threshold=parameters$wet.threshold
    )
  if (checks["precision"])
    enhanced$precision <- precipQC_precision(
      x, completeness=parameters$enhanced.completeness,
      wet.threshold=parameters$wet.threshold
    )
  if (length(enhanced) == 0L) enhanced <- NULL

  # Keep homogeneity diagnostics aligned with the same station subset.
  breakpoint <- if (checks["breakpoint"]) {
    precipQC_breakpoint(x, wet.threshold=parameters$wet.threshold)
  } else {
    .precipQC_empty_breakpoint(colnames(x))
  }

  list(flags=flags, breakpoint=breakpoint, enhanced=enhanced)

} # '.precipQC_daily_station_part' END


.precipQC_subdaily_station_part <- function(part, checks, parameters,
                                            nstations) {

  # Run station-local sub-daily tests on one balanced column subset.
  x <- part$x
  flags <- list()
  if (checks["climatology"])
    flags$climatology <- precipQC_climatology(
      x, group="month", window=1L, prob=parameters$climatology.prob,
      z=parameters$climatology.z,
      min.samples=parameters$climatology.min.samples,
      wet.threshold=parameters$wet.threshold
    )
  if (checks["persistence"]) {
    threshold <- .QC_station_parameter(
      parameters$persistence.threshold, part$index, nstations,
      "persistence.threshold"
    )
    if (is.null(threshold)) {
      threshold <- 2 * .precipQC_wet_day_mean(x,
                                               parameters$wet.threshold)
      threshold[!is.finite(threshold)] <- parameters$upper
    }
    flags$persistence <- precipQC_persistence(
      x, high.threshold=threshold,
      high.run=parameters$persistence.high.run,
      long.run=parameters$long.run,
      wet.threshold=parameters$wet.threshold
    )
  }
  if (checks["daily.accumulation"])
    flags$daily_accumulation <- precipQC_accumulation(
      x, interval.hours=parameters$interval.hours,
      preceding.hours=23, following.hours=23,
      threshold.factor=parameters$accumulation.factor,
      wet.threshold=parameters$wet.threshold, missing.only=FALSE
    )
  if (checks["monthly.accumulation"])
    flags$monthly_accumulation <- precipQC_accumulation(
      x, interval.hours=parameters$interval.hours,
      preceding.hours=24 * 28, following.hours=23,
      threshold.factor=parameters$accumulation.factor,
      wet.threshold=parameters$wet.threshold, missing.only=FALSE
    )
  if (checks["weekday"])
    flags$weekday <- .precipQC_weekday_subdaily(
      x, interval.hours=parameters$interval.hours,
      min.coverage=parameters$weekday.min.coverage,
      wet.threshold=parameters$wet.threshold,
      min.wet.days=parameters$weekday.min.wet,
      alpha=parameters$weekday.alpha,
      underreporting.ratio=parameters$weekday.ratio
    )

  # Keep homogeneity diagnostics aligned with the same station subset.
  breakpoint <- if (checks["breakpoint"]) {
    precipQC_breakpoint(x, wet.threshold=parameters$wet.threshold)
  } else {
    .precipQC_empty_breakpoint(colnames(x))
  }

  list(flags=flags, breakpoint=breakpoint)

} # '.precipQC_subdaily_station_part' END


precipQC_daily <- function(
  x, metadata=NULL, station.id="station", coords=c("lon", "lat"),
  checks=c(range=TRUE, duplicate=TRUE, frequency=TRUE, gap=TRUE,
           climatology=TRUE, persistence=TRUE, accumulation=TRUE,
           weekday=TRUE, spatial=!is.null(metadata), dryspell=TRUE,
           breakpoint=TRUE, zero.repetition=TRUE,
           duplicate.month=TRUE, duplicate.yearmonth=TRUE, zscore=TRUE,
           spatiotemporal=!is.null(metadata), unique.dry=TRUE,
           truncation=TRUE, small.gaps=TRUE, weekly.cycle=TRUE,
           precision=TRUE),
  lower=0, upper=1825, wet.threshold=0.1,
  duplicate.min.month=20L, duplicate.min.year=300L,
  duplicate.min.nonzero=3L,
  frequency.window=10L, frequency.min.samples=20L,
  gap.threshold=300, gap.min.samples=30L,
  climatology.window=15L, climatology.prob=0.999,
  climatology.z=8, climatology.min.samples=30L,
  persistence.threshold=10, persistence.run=5L,
  weekday.min.wet=20L, weekday.alpha=0.001,
  weekday.ratio=0.5,
  zero.completeness=0.85, zero.iqr=6,
  sequence.max.lag=11L, sequence.min.equal=10L,
  sequence.min.correlation=0.3, sequence.dry.threshold=0.5,
  zscore.window=15L, zscore.z=9, zscore.min.years=10L,
  zscore.iterations=3L, unique.min=15L,
  unique.dry.fraction=0.995, enhanced.completeness=0.8,
  enhanced.min.calendar.years=10L,
  enhanced.min.consecutive.years=5L, enhanced.annual.days=255L,
  spatiotemporal.prob=0.9999,
  spatial.days=c(1L, 3L, 7L), spatial.cr=3,
  n.neighbours=10L, max.distance=400, min.neighbours=2L,
  min.overlap=30L, min.correlation=0,
  dryspell.days=15L, neighbour.wet.days=3L,
  neighbour.fraction=1,
  correction=c("none", "set_na", "spatial"),
  min.evidence=2L, max.missing=0.2, max.suspicious=0.05,
  min.years=1, discard.breakpoint=FALSE,
  elevation=NULL, elevation.scale=500, max.candidates=200L,
  selection.samples=2048L, verbose=TRUE, ncores=1L,
  parallel.type=c("socket", "fork", "serial"), cluster.nodes=NULL,
  gap.fill=FALSE, rv.radii=c(175, 275, 650),
  rv.min.neighbours=8L, rv.max.neighbours=16L,
  rv.wet.probability=0.5, rv.covariates=NULL,
  rv.fill.rejected=TRUE,
  from=start(x), to=end(x)) {

  # Validate controls before emitting any informational output.
  verbose <- .precipQC_validate_logical(verbose, "verbose")
  if (!zoo::is.zoo(x))
    stop("Invalid argument: 'x' must be a zoo object !")
  x <- check_from_and_to_and_subset(x, from=from, to=to)
  defaults <- c(range=TRUE, duplicate=TRUE, frequency=TRUE, gap=TRUE,
                climatology=TRUE, persistence=TRUE, accumulation=TRUE,
                weekday=TRUE, spatial=!is.null(metadata), dryspell=TRUE,
                breakpoint=TRUE, zero.repetition=TRUE,
                duplicate.month=TRUE, duplicate.yearmonth=TRUE, zscore=TRUE,
                spatiotemporal=!is.null(metadata), unique.dry=TRUE,
                truncation=TRUE, small.gaps=TRUE, weekly.cycle=TRUE,
                precision=TRUE)
  checks <- .precipQC_checks(checks, defaults)
  prepared <- .precipQC_validate_common(
    x, metadata, station.id, coords, "daily", elevation=elevation
  )
  backend <- .QC_parallel_setup(ncores, parallel.type, cluster.nodes,
                                NCOL(prepared$values))
  on.exit(.QC_parallel_stop(backend), add=TRUE)
  flags <- list()
  breakpoint <- .precipQC_empty_breakpoint(prepared$stations)
  spatial.estimate <- spatial.score <- neighbours <- spatial.context <-
    spatial.neighbours <- NULL

  # Run each enabled test and announce it immediately before computation.
  .precipQC_progress(verbose, "Starting daily QC for ",
                     NROW(prepared$values), " observations at ",
                     NCOL(prepared$values), " station(s) ...")
  .precipQC_progress(verbose, .QC_parallel_description(backend))
  if (checks["spatial"] || checks["dryspell"])
    .precipQC_progress(verbose, .QC_spatial_description(
      max.candidates, selection.samples))
  if (checks["range"]) {
    .precipQC_progress(verbose, "Running physical-range check ...")
    flags$range <- precipQC_range(prepared$x, lower=lower, upper=upper)
  }
  if (checks["duplicate"])
    .precipQC_progress(verbose, "Running copied-block check ...")
  if (checks["frequency"])
    .precipQC_progress(verbose, "Running frequent-value check ...")
  if (checks["gap"])
    .precipQC_progress(verbose, "Running distribution-gap check ...")
  if (checks["climatology"])
    .precipQC_progress(verbose, "Running climatological-plausibility check ...")
  if (checks["persistence"])
    .precipQC_progress(verbose, "Running persistence check ...")
  if (checks["accumulation"])
    .precipQC_progress(verbose, "Running accumulated-total check ...")
  if (checks["weekday"])
    .precipQC_progress(verbose, "Running weekday false-zero check ...")
  if (checks["breakpoint"])
    .precipQC_progress(verbose, "Running homogeneity-breakpoint check ...")
  if (checks["zero.repetition"])
    .precipQC_progress(verbose, "Running SC-PREC4SA zero-repetition check ...")
  if (checks["duplicate.month"])
    .precipQC_progress(verbose, "Running SC-PREC4SA subsequent-month duplicate check ...")
  if (checks["duplicate.yearmonth"])
    .precipQC_progress(verbose, "Running SC-PREC4SA year-month duplicate check ...")
  if (checks["zscore"])
    .precipQC_progress(verbose, "Running SC-PREC4SA iterative z-score check ...")
  if (checks["unique.dry"])
    .precipQC_progress(verbose, "Running SC-PREC4SA unique/dry-value check ...")
  if (any(checks[c("truncation", "small.gaps", "weekly.cycle",
                   "precision")]))
    .precipQC_progress(verbose, "Running SC-PREC4SA enhanced station diagnostics ...")

  # Distribute all station-local checks in balanced column chunks.
  parameters <- list(
    wet.threshold=wet.threshold,
    duplicate.min.month=duplicate.min.month,
    duplicate.min.year=duplicate.min.year,
    duplicate.min.nonzero=duplicate.min.nonzero,
    frequency.window=frequency.window,
    frequency.min.samples=frequency.min.samples,
    gap.threshold=gap.threshold, gap.min.samples=gap.min.samples,
    climatology.window=climatology.window,
    climatology.prob=climatology.prob, climatology.z=climatology.z,
    climatology.min.samples=climatology.min.samples,
    persistence.threshold=persistence.threshold,
    persistence.run=persistence.run,
    weekday.min.wet=weekday.min.wet, weekday.alpha=weekday.alpha,
    weekday.ratio=weekday.ratio,
    zero.completeness=zero.completeness, zero.iqr=zero.iqr,
    sequence.max.lag=sequence.max.lag,
    sequence.min.equal=sequence.min.equal,
    sequence.min.correlation=sequence.min.correlation,
    sequence.dry.threshold=sequence.dry.threshold,
    zscore.window=zscore.window, zscore.z=zscore.z,
    zscore.min.years=zscore.min.years,
    zscore.iterations=zscore.iterations, unique.min=unique.min,
    unique.dry.fraction=unique.dry.fraction,
    enhanced.completeness=enhanced.completeness
  )
  parts <- .QC_parallel_parts(prepared$x, backend)
  local <- .QC_parallel_apply(
    backend, parts, ".precipQC_daily_station_part", checks=checks,
    parameters=parameters, nstations=NCOL(prepared$values)
  )
  local <- .QC_combine_station_results(local, prepared$x)
  flags <- c(flags, local$flags)
  breakpoint <- local$breakpoint
  enhanced <- local$enhanced
  if (checks["spatial"]) {
    if (NCOL(prepared$values) < 3L) {
      warning("Spatial checks require at least three station columns; the spatial check was skipped.")
    } else {
      if (!is.numeric(spatial.days) || anyNA(spatial.days) ||
          any(spatial.days < 1) ||
          any(abs(spatial.days - round(spatial.days)) >
              sqrt(.Machine$double.eps)))
        stop("Invalid argument: 'spatial.days' must contain positive integers !")
      widths <- unique(as.integer(round(spatial.days)))
      labels <- paste0("spatial_", widths, "d")
      spatial <- .precipQC_add_spatial(
        flags, prepared$x, widths, labels, metadata,
        prepared$station.id, coords, n.neighbours, max.distance,
        min.neighbours, min.overlap, min.correlation, spatial.cr,
        wet.threshold, elevation, elevation.scale, max.candidates,
        selection.samples, verbose, backend
      )
      flags <- spatial$flags
      spatial.estimate <- spatial$estimate
      spatial.score <- spatial$score
      neighbours <- spatial$neighbours
      spatial.context <- spatial$context
      spatial.neighbours <- spatial$neighbour.selection
    }
  }
  if (checks["dryspell"] && NCOL(prepared$values) >= 2L) {
    .precipQC_progress(verbose, "Running spatial dry-spell check ...")
    flags$dryspell <- .precipQC_dryspell_core(
      prepared$x, metadata=metadata,
      station.id=prepared$station.id, coords=coords,
      n.neighbours=n.neighbours, max.distance=max.distance,
      window.days=dryspell.days, neighbour.wet.days=neighbour.wet.days,
      neighbour.fraction=neighbour.fraction,
      wet.threshold=wet.threshold, elevation=elevation,
      elevation.scale=elevation.scale, max.candidates=max.candidates,
      selection.samples=selection.samples, context=spatial.context,
      neighbours=spatial.neighbours, backend=backend
    )
  }
  if (checks["spatiotemporal"]) {
    .precipQC_progress(verbose,
                       "Running SC-PREC4SA spatiotemporal-isolation check ...")
    isolated <- .precipQC_spatiotemporal_core(
      prepared$x, metadata, prepared$station.id, coords, 5L, max.distance,
      spatiotemporal.prob, backend
    )
    flags$spatiotemporal <- isolated$flags
  }
  if (!is.null(enhanced)) {
    # Apply enhanced QC only to records meeting the paper's two length criteria.
    standard.names <- c("persistence", "zero_repetition",
                        "duplicate_month", "duplicate_yearmonth", "zscore",
                        "spatiotemporal", "unique_dry")
    standard.flags <- flags[intersect(standard.names, names(flags))]
    eligibility <- precipQC_enhanced_eligibility(
      prepared$x, flags=standard.flags,
      min.calendar.years=enhanced.min.calendar.years,
      min.consecutive.years=enhanced.min.consecutive.years,
      annual.days=enhanced.annual.days
    )
    for (name in names(enhanced)) {
      eligible <- eligibility$eligible[
        match(enhanced[[name]]$station, eligibility$station)]
      enhanced[[name]]$eligible <- eligible
      enhanced[[name]]$level[!eligible] <- 0L
      enhanced[[name]]$assessed[!eligible] <- FALSE
    }
    enhanced$eligibility <- data.frame(
      station=eligibility$station, level=0L, assessed=TRUE,
      eligible=eligibility$eligible,
      calendar.days=eligibility$calendar.days,
      longest.complete.run=eligibility$longest.complete.run,
      stringsAsFactors=FALSE
    )
  }
  gap.fill <- .precipQC_validate_logical(gap.fill, "gap.fill")
  rv.fill.rejected <- .precipQC_validate_logical(rv.fill.rejected,
                                                  "rv.fill.rejected")
  settings <- list(resolution="daily", checks=checks, lower=lower,
                   upper=upper, wet.threshold=wet.threshold,
                   duplicate.min.month=duplicate.min.month,
                   duplicate.min.year=duplicate.min.year,
                   duplicate.min.nonzero=duplicate.min.nonzero,
                   frequency.window=frequency.window,
                   frequency.min.samples=frequency.min.samples,
                   gap.threshold=gap.threshold,
                   gap.min.samples=gap.min.samples,
                   zero.completeness=zero.completeness, zero.iqr=zero.iqr,
                   sequence.max.lag=sequence.max.lag,
                   sequence.min.equal=sequence.min.equal,
                   sequence.min.correlation=sequence.min.correlation,
                   sequence.dry.threshold=sequence.dry.threshold,
                   zscore.window=zscore.window, zscore.z=zscore.z,
                   zscore.min.years=zscore.min.years,
                   zscore.iterations=zscore.iterations,
                   unique.min=unique.min,
                   unique.dry.fraction=unique.dry.fraction,
                   enhanced.completeness=enhanced.completeness,
                   enhanced.min.calendar.years=enhanced.min.calendar.years,
                   enhanced.min.consecutive.years=
                     enhanced.min.consecutive.years,
                   enhanced.annual.days=enhanced.annual.days,
                   spatiotemporal.prob=spatiotemporal.prob,
                   weekday.min.wet=weekday.min.wet,
                   weekday.alpha=weekday.alpha,
                   weekday.ratio=weekday.ratio,
                   station.id=prepared$station.id, coords=coords,
                   elevation=elevation, elevation.scale=elevation.scale,
                   max.candidates=max.candidates,
                   selection.samples=selection.samples,
                   spatial.days=spatial.days, correction=match.arg(correction),
                   min.evidence=min.evidence, max.missing=max.missing,
                   max.suspicious=max.suspicious, min.years=min.years,
                   verbose=verbose, ncores=backend$nworkers,
                   parallel.type=backend$type,
                   cluster.nodes=backend$nodes,
                   gap.fill=gap.fill, rv.radii=rv.radii,
                   rv.min.neighbours=rv.min.neighbours,
                   rv.max.neighbours=rv.max.neighbours,
                   rv.wet.probability=rv.wet.probability,
                   rv.covariates=rv.covariates,
                   rv.fill.rejected=rv.fill.rejected,
                   from=start(prepared$x), to=end(prepared$x))

  # Combine test evidence only after all enabled checks have completed.
  .precipQC_progress(verbose,
                     "Combining evidence and station recommendations ...")
  out <- .precipQC_finish(
    prepared, flags, breakpoint, correction, max.missing, max.suspicious,
    min.years, min.evidence,
    hard.tests=c("range", "duplicate", "frequency", "gap",
                 "persistence", "accumulation", "dryspell",
                 "zero_repetition", "duplicate_month",
                 "duplicate_yearmonth", "zscore", "spatiotemporal",
                 "unique_dry"),
    discard.breakpoint, spatial.estimate, spatial.score, neighbours,
    "daily", settings, station.tests=enhanced,
    discard.station.tests=c("truncation", "small_gaps", "weekly_cycle")
  )

  # Optionally fill original gaps and confirmed rejected observations with RVs.
  out[c("enhanced", "gapfill", "accepted.gapfilled")] <-
    list(enhanced, NULL, NULL)
  if (gap.fill) {
    if (is.null(metadata))
      stop("Invalid argument: 'metadata' is required when 'gap.fill=TRUE' !")
    .precipQC_progress(verbose,
                       "Gap-filling with SC-PREC4SA reference values ...")
    rv.values <- prepared$values
    if (rv.fill.rejected)
      rv.values[.precipQC_matrix(out$rejected, allow.logical=TRUE)] <- NA_real_
    rv.input <- zoo::zoo(rv.values, prepared$datetimes)
    rv <- .precipQC_rv_core(
      rv.input, metadata, prepared$station.id, coords, elevation,
      rv.covariates, rv.radii, rv.min.neighbours, rv.max.neighbours,
      wet.threshold, rv.wet.probability, is.na(rv.values), backend
    )
    class(rv) <- c("precipQC_rv", "list")
    accepted <- which(out$station.summary$recommendation == "accept")
    out$gapfill <- rv
    out$accepted.gapfilled <- rv$filled[, accepted, drop=FALSE]
  }

  # Close with a concise summary useful in interactive and batch logs.
  .precipQC_progress(
    verbose, "Completed daily QC: ",
    sum(out$station.summary$recommendation == "accept"), " accepted, ",
    sum(out$station.summary$recommendation == "discard"), " discarded; ",
    NROW(out$suspicious), " flagged observation(s), ",
    sum(out$suspicious$action == "reject"), " confirmed rejection(s)."
  )
  out

} # 'precipQC_daily' END


precipQC_subdaily <- function(
  x, metadata=NULL, station.id="station", coords=c("lon", "lat"),
  checks=c(range=TRUE, climatology=TRUE, persistence=TRUE,
           daily.accumulation=TRUE, monthly.accumulation=TRUE,
           weekday=TRUE, spatial=!is.null(metadata), dryspell=TRUE,
           breakpoint=TRUE),
  lower=0, max.rate=401, wet.threshold=0.1,
  climatology.prob=0.999, climatology.z=8,
  climatology.min.samples=100L,
  persistence.threshold=NULL, persistence.high.run=2L,
  persistence.long.hours=24,
  accumulation.factor=2,
  weekday.min.wet=20L, weekday.alpha=0.001,
  weekday.ratio=0.5, weekday.min.coverage=0.9,
  spatial.hours=c(0, 1, 3, 6, 24), spatial.cr=3,
  n.neighbours=10L, max.distance=50, min.neighbours=2L,
  min.overlap=100L, min.correlation=0,
  dryspell.days=15L, neighbour.wet.days=3L,
  neighbour.fraction=1,
  correction=c("none", "set_na", "spatial"),
  min.evidence=2L, max.missing=0.2, max.suspicious=0.05,
  min.years=1, discard.breakpoint=FALSE,
  elevation=NULL, elevation.scale=500, max.candidates=200L,
  selection.samples=2048L, verbose=TRUE, ncores=1L,
  parallel.type=c("socket", "fork", "serial"), cluster.nodes=NULL,
  from=start(x), to=end(x)) {

  # Validate controls before emitting any informational output.
  verbose <- .precipQC_validate_logical(verbose, "verbose")
  if (!zoo::is.zoo(x))
    stop("Invalid argument: 'x' must be a zoo object !")
  x <- check_from_and_to_and_subset(x, from=from, to=to)
  defaults <- c(range=TRUE, climatology=TRUE, persistence=TRUE,
                daily.accumulation=TRUE, monthly.accumulation=TRUE,
                weekday=TRUE, spatial=!is.null(metadata), dryspell=TRUE,
                breakpoint=TRUE)
  checks <- .precipQC_checks(checks, defaults)
  prepared <- .precipQC_validate_common(
    x, metadata, station.id, coords, "subdaily", elevation=elevation
  )
  backend <- .QC_parallel_setup(ncores, parallel.type, cluster.nodes,
                                NCOL(prepared$values))
  on.exit(.QC_parallel_stop(backend), add=TRUE)
  flags <- list()
  breakpoint <- .precipQC_empty_breakpoint(prepared$stations)
  spatial.estimate <- spatial.score <- neighbours <- spatial.context <-
    spatial.neighbours <- NULL

  if (!is.numeric(max.rate) || length(max.rate) != 1L || is.na(max.rate) ||
      !is.finite(max.rate) || max.rate <= 0)
    stop("Invalid argument: 'max.rate' must be a positive number !")
  upper <- max.rate * prepared$interval.hours
  long.run <- max(1L, ceiling(persistence.long.hours /
                              prepared$interval.hours))

  # Run each enabled test and announce it immediately before computation.
  .precipQC_progress(verbose, "Starting sub-daily QC for ",
                     NROW(prepared$values), " observations at ",
                     NCOL(prepared$values), " station(s) ...")
  .precipQC_progress(verbose, .QC_parallel_description(backend))
  if (checks["spatial"] || checks["dryspell"])
    .precipQC_progress(verbose, .QC_spatial_description(
      max.candidates, selection.samples))
  if (checks["range"]) {
    .precipQC_progress(verbose, "Running physical-range check ...")
    flags$range <- precipQC_range(prepared$x, lower=lower, upper=upper)
  }
  if (checks["climatology"])
    .precipQC_progress(verbose, "Running climatological-plausibility check ...")
  if (checks["persistence"])
    .precipQC_progress(verbose, "Running persistence check ...")
  if (checks["daily.accumulation"])
    .precipQC_progress(verbose, "Running daily-accumulation check ...")
  if (checks["monthly.accumulation"])
    .precipQC_progress(verbose, "Running monthly-accumulation check ...")
  if (checks["weekday"])
    .precipQC_progress(verbose, "Running weekday false-zero check ...")
  if (checks["breakpoint"])
    .precipQC_progress(verbose, "Running homogeneity-breakpoint check ...")

  # Distribute all station-local checks in balanced column chunks.
  parameters <- list(
    climatology.prob=climatology.prob, climatology.z=climatology.z,
    climatology.min.samples=climatology.min.samples,
    persistence.threshold=persistence.threshold,
    persistence.high.run=persistence.high.run, long.run=long.run,
    interval.hours=prepared$interval.hours,
    accumulation.factor=accumulation.factor,
    weekday.min.coverage=weekday.min.coverage,
    weekday.min.wet=weekday.min.wet, weekday.alpha=weekday.alpha,
    weekday.ratio=weekday.ratio, wet.threshold=wet.threshold, upper=upper
  )
  parts <- .QC_parallel_parts(prepared$x, backend)
  local <- .QC_parallel_apply(
    backend, parts, ".precipQC_subdaily_station_part", checks=checks,
    parameters=parameters, nstations=NCOL(prepared$values)
  )
  local <- .QC_combine_station_results(local, prepared$x)
  flags <- c(flags, local$flags)
  breakpoint <- local$breakpoint
  if (checks["spatial"]) {
    if (NCOL(prepared$values) < 3L) {
      warning("Spatial checks require at least three station columns; the spatial check was skipped.")
    } else {
      if (!is.numeric(spatial.hours) || anyNA(spatial.hours) ||
          any(spatial.hours < 0))
        stop("Invalid argument: 'spatial.hours' must contain non-negative numbers !")
      widths <- ifelse(spatial.hours == 0, 1L,
                       round(spatial.hours / prepared$interval.hours))
      valid <- widths >= 1L &
               abs(ifelse(spatial.hours == 0, 0,
                          widths * prepared$interval.hours - spatial.hours)) <
               1e-6
      if (!all(valid))
        stop("Invalid argument: positive values in 'spatial.hours' must be integer multiples of the temporal resolution of 'x' !")
      keep <- !duplicated(widths)
      widths <- as.integer(widths[keep])
      hours <- spatial.hours[keep]
      labels <- ifelse(hours == 0, "spatial_native",
                       paste0("spatial_", format(hours, trim=TRUE), "h"))
      spatial <- .precipQC_add_spatial(
        flags, prepared$x, widths, labels, metadata,
        prepared$station.id, coords, n.neighbours, max.distance,
        min.neighbours, min.overlap, min.correlation, spatial.cr,
        wet.threshold, elevation, elevation.scale, max.candidates,
        selection.samples, verbose, backend
      )
      flags <- spatial$flags
      spatial.estimate <- spatial$estimate
      spatial.score <- spatial$score
      neighbours <- spatial$neighbours
      spatial.context <- spatial$context
      spatial.neighbours <- spatial$neighbour.selection
    }
  }
  if (checks["dryspell"] && NCOL(prepared$values) >= 2L) {
    .precipQC_progress(verbose, "Running spatial dry-spell check ...")
    flags$dryspell <- .precipQC_dryspell_core(
      prepared$x, metadata=metadata,
      station.id=prepared$station.id, coords=coords,
      n.neighbours=n.neighbours, max.distance=max.distance,
      window.days=dryspell.days, neighbour.wet.days=neighbour.wet.days,
      neighbour.fraction=neighbour.fraction,
      wet.threshold=wet.threshold, elevation=elevation,
      elevation.scale=elevation.scale, max.candidates=max.candidates,
      selection.samples=selection.samples, context=spatial.context,
      neighbours=spatial.neighbours, backend=backend
    )
  }
  settings <- list(resolution="subdaily", checks=checks, lower=lower,
                   max.rate=max.rate, interval.hours=prepared$interval.hours,
                   wet.threshold=wet.threshold,
                   weekday.min.wet=weekday.min.wet,
                   weekday.alpha=weekday.alpha,
                   weekday.ratio=weekday.ratio,
                   weekday.min.coverage=weekday.min.coverage,
                   station.id=prepared$station.id, coords=coords,
                   elevation=elevation, elevation.scale=elevation.scale,
                   max.candidates=max.candidates,
                   selection.samples=selection.samples,
                   spatial.hours=spatial.hours,
                   correction=match.arg(correction),
                   min.evidence=min.evidence, max.missing=max.missing,
                   max.suspicious=max.suspicious, min.years=min.years,
                   verbose=verbose, ncores=backend$nworkers,
                   parallel.type=backend$type,
                   cluster.nodes=backend$nodes,
                   from=start(prepared$x), to=end(prepared$x))

  # Combine test evidence only after all enabled checks have completed.
  .precipQC_progress(verbose,
                     "Combining evidence and station recommendations ...")
  out <- .precipQC_finish(
    prepared, flags, breakpoint, correction, max.missing, max.suspicious,
    min.years, min.evidence,
    hard.tests=c("range", "persistence", "daily_accumulation",
                 "monthly_accumulation", "dryspell"),
    discard.breakpoint, spatial.estimate, spatial.score, neighbours,
    "subdaily", settings
  )

  # Close with a concise summary useful in interactive and batch logs.
  .precipQC_progress(
    verbose, "Completed sub-daily QC: ",
    sum(out$station.summary$recommendation == "accept"), " accepted, ",
    sum(out$station.summary$recommendation == "discard"), " discarded; ",
    NROW(out$suspicious), " flagged observation(s), ",
    sum(out$suspicious$action == "reject"), " confirmed rejection(s)."
  )
  out

} # 'precipQC_subdaily' END


precipQC <- function(x, metadata=NULL, station.id="station",
                     coords=c("lon", "lat"), ...,
                   elevation=NULL, elevation.scale=500,
                   max.candidates=200L, selection.samples=2048L,
                   gap.fill=FALSE, verbose=TRUE,
                     ncores=1L,
                     parallel.type=c("socket", "fork", "serial"),
                     cluster.nodes=NULL, from=start(x), to=end(x)) {

  # Validate verbosity at the dispatch boundary for consistent errors.
  verbose <- .precipQC_validate_logical(verbose, "verbose")
  gap.fill <- .precipQC_validate_logical(gap.fill, "gap.fill")
  if (!zoo::is.zoo(x))
    stop("Invalid argument: 'x' must be a zoo object !")

  # Reject unsupported index classes before Date/POSIXct subsetting.
  index <- zoo::index(x)
  if (!(inherits(index, "Date") || inherits(index, "POSIXt"))) {
    frequency <- sfreq(x)
    stop("Invalid sampling frequency: sfreq(x) returned '", frequency,
         "'; only minute, hourly, and daily precipitation are supported !")
  }
  x <- check_from_and_to_and_subset(x, from=from, to=to)
  frequency <- sfreq(x)
  if (identical(frequency, "daily")) {
    .precipQC_progress(verbose,
                       "Detected daily data; dispatching to precipQC_daily() ...")
    return(precipQC_daily(
      x, metadata=metadata, station.id=station.id, coords=coords, ...,
      elevation=elevation, elevation.scale=elevation.scale,
      max.candidates=max.candidates, selection.samples=selection.samples,
      gap.fill=gap.fill, verbose=verbose,
      ncores=ncores, parallel.type=parallel.type,
      cluster.nodes=cluster.nodes
    ))
  }
  if (frequency %in% c("minute", "hourly")) {
    if (gap.fill)
      stop("Invalid argument: RV gap filling is currently available only for daily precipitation; use 'gap.fill=FALSE' for sub-daily data !")
    .precipQC_progress(verbose, "Detected ", frequency,
                       " data; dispatching to precipQC_subdaily() ...")
    return(precipQC_subdaily(
      x, metadata=metadata, station.id=station.id, coords=coords, ...,
      elevation=elevation, elevation.scale=elevation.scale,
      max.candidates=max.candidates, selection.samples=selection.samples,
      verbose=verbose,
      ncores=ncores, parallel.type=parallel.type,
      cluster.nodes=cluster.nodes
    ))
  }

  stop("Invalid sampling frequency after applying 'from' and 'to': '",
       frequency, "' !")
} # 'precipQC' END


print.precipQC <- function(x, ...) {

  if (!inherits(x, "precipQC"))
    stop("Invalid argument: 'x' must inherit from class 'precipQC' !")

  summary <- x$station.summary
  cat("Precipitation quality-control result\n")
  cat("  resolution :", x$settings$resolution, "\n")
  cat("  stations   :", NROW(summary), "\n")
  cat("  accepted   :", sum(summary$recommendation == "accept"), "\n")
  cat("  discarded  :", sum(summary$recommendation == "discard"), "\n")
  cat("  review data:", sum(summary$review.count), "\n")
  cat("  rejected   :", sum(summary$suspicious.count), "\n")
  invisible(x)

} # 'print.precipQC' END


plot.precipQC <- function(x, max.stations=20L,
                          col=c("#2878B5", "#D55E00", "#E69F00"), ...) {

  if (!inherits(x, "precipQC"))
    stop("Invalid argument: 'x' must inherit from class 'precipQC' !")
  max.stations <- .precipQC_check_positive_integer(max.stations,
                                                    "max.stations")
  if (!is.character(col) || length(col) < 3L)
    stop("Invalid argument: 'col' must contain at least three colours !")

  station.summary <- x$station.summary
  old.par <- graphics::par(no.readonly=TRUE)
  on.exit(graphics::par(old.par), add=TRUE)
  graphics::par(mfrow=c(2, 2), mar=c(4, 4, 3, 1))

  decision <- table(factor(station.summary$recommendation,
                           levels=c("accept", "discard")))
  graphics::barplot(decision, col=col[1:2], ylab="Stations",
                    main="Station recommendations")

  order.stations <- order(station.summary$suspicious.percent,
                          station.summary$missing.percent,
                          decreasing=TRUE)
  order.stations <- utils::head(order.stations, max.stations)
  station.values <- rbind(
    missing=100 * station.summary$missing.percent[order.stations],
    suspicious=100 * station.summary$suspicious.percent[order.stations]
  )
  graphics::barplot(station.values, beside=TRUE, col=col[c(3, 2)],
                    names.arg=station.summary$station[order.stations],
                    las=2, cex.names=0.7, ylab="Percent",
                    main="Most affected stations")
  graphics::legend("topright", legend=rownames(station.values),
                   fill=col[c(3, 2)], bty="n", cex=0.8)

  flag.counts <- vapply(x$flags, function(z)
    sum(.precipQC_matrix(z, allow.logical=TRUE)),
                        numeric(1))
  if (length(flag.counts) == 0L) {
    graphics::plot.new()
    graphics::title("Flags by test")
    graphics::text(0.5, 0.5, "No active point-level tests")
  } else {
    graphics::barplot(flag.counts, horiz=TRUE, las=1, col=col[3],
                      xlab="Flagged values", main="Flags by test")
  }

  rejected <- .precipQC_matrix(x$rejected, allow.logical=TRUE)
  rejected.by.time <- rowSums(rejected)
  graphics::plot(zoo::index(x$rejected), rejected.by.time, type="h",
                 col=col[2], xlab="Time", ylab="Rejected values",
                 main="Confirmed suspicious data", ...)

  invisible(x)

} # 'plot.precipQC' END
