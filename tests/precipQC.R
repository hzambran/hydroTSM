library(hydroTSM)

set.seed(123)

################################################################################
# Daily precipitation QC                                                      #
################################################################################

daily.dates <- seq(as.Date("2019-01-01"), by="day", length.out=730)
daily.base <- stats::rgamma(length(daily.dates), shape=0.6, rate=0.5)
daily.base[daily.base < 1] <- 0
daily.values <- cbind(
  S1=daily.base,
  S2=pmax(0, daily.base + stats::rnorm(length(daily.base), 0, 0.1)),
  S3=pmax(0, daily.base + stats::rnorm(length(daily.base), 0, 0.1)),
  S4=daily.base
)
daily.values[10, "S1"] <- -1
daily.values[100:104, "S2"] <- 20
daily.values[1:200, "S4"] <- NA_real_
daily <- zoo::zoo(daily.values, daily.dates)

metadata <- data.frame(
  station=colnames(daily),
  lon=c(-71.3, -71.2, -71.1, -71.0),
  lat=c(-33.3, -33.2, -33.1, -33.0),
  elevation=c(100, 150, 200, 250),
  stringsAsFactors=FALSE
)

daily.qc <- precipQC_daily(
  daily, metadata=metadata, min.years=0, max.suspicious=1,
  max.distance=1000, correction="set_na", elevation="elevation",
  checks=c(truncation=FALSE, small.gaps=FALSE,
           weekly.cycle=FALSE, precision=FALSE)
)

required.components <- c(
  "accepted.metadata", "discarded.metadata", "accepted.data",
  "accepted.corrected", "suspicious", "corrections", "flags",
  "flag.count", "rejected", "station.summary", "breakpoint",
  "spatial.estimate", "spatial.score", "neighbours", "settings",
  "enhanced", "gapfill", "accepted.gapfilled"
)

stopifnot(
  inherits(daily.qc, "precipQC"),
  identical(names(daily.qc), required.components),
  is.data.frame(daily.qc$accepted.metadata),
  is.data.frame(daily.qc$discarded.metadata),
  zoo::is.zoo(daily.qc$accepted.data),
  zoo::is.zoo(daily.qc$accepted.corrected),
  zoo::is.zoo(daily.qc$flag.count),
  zoo::is.zoo(daily.qc$rejected),
  "S4" %in% daily.qc$discarded.metadata$station,
  all(c("S1", "S2", "S3") %in% daily.qc$accepted.metadata$station),
  daily.qc$accepted.data[10, "S1"] == -1,
  is.na(daily.qc$accepted.corrected[10, "S1"]),
  isTRUE(daily.qc$flags$range[10, "S1"]),
  all(daily.qc$flags$persistence[100:104, "S2"]),
  any(daily.qc$suspicious$station == "S1" &
      daily.qc$suspicious$original == -1 &
      daily.qc$suspicious$action == "reject"),
  any(daily.qc$corrections$station == "S1")
)

no.checks <- c(
  range=FALSE, duplicate=FALSE, frequency=FALSE, gap=FALSE,
  climatology=FALSE, persistence=FALSE,
  accumulation=FALSE, weekday=FALSE, spatial=FALSE, dryspell=FALSE,
  breakpoint=FALSE, zero.repetition=FALSE, duplicate.month=FALSE,
  duplicate.yearmonth=FALSE, zscore=FALSE, spatiotemporal=FALSE,
  unique.dry=FALSE, truncation=FALSE, small.gaps=FALSE,
  weekly.cycle=FALSE, precision=FALSE
)
daily.none <- precipQC_daily(
  daily[, 1:2], metadata=metadata[1:2, ], checks=no.checks,
  min.years=0, max.missing=1, max.suspicious=1
)
stopifnot(
  length(daily.none$flags) == 0L,
  NROW(daily.none$suspicious) == 0L,
  all(daily.none$station.summary$recommendation == "accept")
)

# Report the tests behind a suspicious-fraction station discard.
discard.checks <- no.checks
discard.checks["range"] <- TRUE
daily.discard <- precipQC_daily(
  daily[, "S1", drop=FALSE], checks=discard.checks,
  min.years=0, max.missing=1, max.suspicious=0, verbose=FALSE
)
stopifnot(
  identical(daily.discard$station.summary$recommendation, "discard"),
  identical(daily.discard$station.summary$suspicious.tests, "range"),
  identical(daily.discard$discarded.metadata$suspicious.tests, "range"),
  grepl("suspicious fraction exceeds limit (tests: range)",
        daily.discard$station.summary$reason, fixed=TRUE)
)

custom.metadata <- data.frame(
  gauge_id=rev(colnames(daily)[1:3]),
  longitude=rev(metadata$lon[1:3]),
  latitude=rev(metadata$lat[1:3]),
  height_m=rev(metadata$elevation[1:3]),
  stringsAsFactors=FALSE
)
daily.custom <- precipQC_daily(
  daily[, 1:3], metadata=custom.metadata, station.id="gauge_id",
  coords=c("longitude", "latitude"), elevation="height_m",
  checks=no.checks, min.years=0, max.missing=1, max.suspicious=1
)
daily.nometa <- precipQC_daily(
  daily[, 1:2], checks=no.checks, min.years=0,
  max.missing=1, max.suspicious=1
)
invalid.coords <- try(precipQC_daily(
  daily[, 1:2], metadata=custom.metadata[2:3, ],
  station.id="gauge_id", coords=c("x", "latitude"), checks=no.checks
), silent=TRUE)
stopifnot(
  identical(daily.custom$accepted.metadata$gauge_id,
            colnames(daily)[1:3]),
  identical(daily.custom$settings$station.id, "gauge_id"),
  identical(daily.custom$settings$coords,
            c("longitude", "latitude")),
  identical(daily.custom$settings$elevation, "height_m"),
  identical(daily.nometa$accepted.metadata$station,
            colnames(daily)[1:2]),
  inherits(invalid.coords, "try-error")
)

partial.metadata <- custom.metadata
partial.metadata$longitude[1] <- NA_real_
partial.metadata$latitude[2] <- NA_real_
partial.checks <- no.checks
partial.checks["spatial"] <- TRUE
daily.partial <- precipQC(
  daily[, 1:3], metadata=partial.metadata, station.id="gauge_id",
  coords=c("longitude", "latitude"), elevation="height_m",
  checks=partial.checks, spatial.days=1L, max.distance=1000,
  min.overlap=30, min.years=0, max.missing=1, max.suspicious=1
)
stopifnot(
  identical(daily.partial$settings$resolution, "daily"),
  is.na(daily.partial$accepted.metadata$longitude[
    daily.partial$accepted.metadata$gauge_id == "S3"
  ]),
  is.na(daily.partial$accepted.metadata$latitude[
    daily.partial$accepted.metadata$gauge_id == "S2"
  ]),
  setequal(daily.partial$neighbours$S1, c("S2", "S3")),
  length(daily.partial$neighbours$S2) == 2L,
  length(daily.partial$neighbours$S3) == 2L
)

range.flags <- precipQC_range(daily, upper=1825)
persistence.flags <- precipQC_persistence(
  daily, high.threshold=10, high.run=5
)
climatology.flags <- precipQC_climatology(
  daily, min.samples=20, z=6
)
weekday.dates <- seq(as.Date("2020-01-01"), as.Date("2021-12-31"),
                     by="day")
weekday.values <- cbind(A=rep(1, length(weekday.dates)),
                        B=rep(1, length(weekday.dates)))
mondays <- as.POSIXlt(weekday.dates)$wday == 1L
weekday.values[mondays, "A"] <- 0
weekday.data <- zoo::zoo(weekday.values, weekday.dates)
weekday.flags <- precipQC_weekday(weekday.data)
spatial.flags <- precipQC_spatial(
  daily, metadata=metadata, max.distance=1000,
  min.overlap=30, min.correlation=-1, elevation="elevation"
)
dry.flags <- precipQC_dryspell(
  daily, metadata=metadata, max.distance=1000,
  window.days=15, neighbour.fraction=0.5
)
breakpoints <- precipQC_breakpoint(daily, min.years=2)

duplicate.dates <- seq(as.Date("2020-01-01"),
                       as.Date("2020-02-29"), by="day")
duplicate.values <- seq_along(duplicate.dates)
duplicate.values[32:60] <- duplicate.values[1:29]
duplicate.data <- zoo::zoo(duplicate.values, duplicate.dates)
duplicate.flags <- precipQC_duplicate(duplicate.data)

gap.values <- c(seq_len(30), 700)
gap.data <- zoo::zoo(gap.values,
                     seq(as.Date("2020-01-01"), by="day", length.out=31))
gap.flags <- precipQC_gap(gap.data)

frequency.values <- seq_len(31)
frequency.values[1:5] <- 100
frequency.data <- zoo::zoo(
  frequency.values,
  seq(as.Date("2020-01-01"), by="day", length.out=31)
)
frequency.flags <- precipQC_frequency(frequency.data)

stopifnot(
  zoo::is.zoo(range.flags),
  zoo::is.zoo(persistence.flags),
  zoo::is.zoo(climatology.flags),
  all(duplicate.flags[c(1:29, 32:60), 1]),
  isTRUE(gap.flags[31, 1]),
  all(frequency.flags[1:5, 1]),
  zoo::is.zoo(weekday.flags),
  all(weekday.flags[mondays, "A"]),
  !any(weekday.flags[!mondays, "A"]),
  !any(weekday.flags[, "B"]),
  inherits(spatial.flags, "precipQC_spatial"),
  zoo::is.zoo(spatial.flags$flags),
  zoo::is.zoo(spatial.flags$estimate),
  zoo::is.zoo(dry.flags),
  is.data.frame(breakpoints),
  all(c("indicator", "n.indicators") %in% names(breakpoints)),
  NROW(breakpoints) == NCOL(daily)
)

# SC-PREC4SA standard and enhanced tests remain independently auditable.
sc.dates <- seq(as.Date("2016-01-01"), as.Date("2020-12-31"), by="day")
sc.values <- rep(c(0, 1), length.out=length(sc.dates))
sc.values[format(sc.dates, "%Y") == "2020"] <- 0
sc.data <- zoo::zoo(sc.values, sc.dates)
zero.repetition <- precipQC_zero_repetition(sc.data)
stopifnot(
  any(zero.repetition[format(sc.dates, "%Y") == "2020", 1]),
  !any(zero.repetition[format(sc.dates, "%Y") == "2019", 1])
)

sequence.dates <- seq(as.Date("2020-01-01"),
                      as.Date("2020-02-29"), by="day")
sequence.values <- c(seq_len(31), seq_len(29))
sequence.data <- zoo::zoo(sequence.values, sequence.dates)
sequence.flags <- precipQC_duplicate_sequence(
  sequence.data, mode="subsequent_month"
)
stopifnot(sum(sequence.flags) == 58L)

zscore.dates <- seq(as.Date("2000-01-01"),
                    as.Date("2011-12-31"), by="day")
zscore.values <- rep(1, length(zscore.dates))
zscore.target <- which(zscore.dates == as.Date("2011-07-15"))
zscore.values[zscore.target] <- 1000
zscore.flags <- precipQC_zscore(zoo::zoo(zscore.values, zscore.dates))
unique.flags <- precipQC_unique_dry(
  zoo::zoo(rep(1, length(zscore.dates)), zscore.dates)
)
enhanced.tests <- list(
  truncation=precipQC_truncation(zoo::zoo(zscore.values, zscore.dates)),
  small.gaps=precipQC_small_gaps(zoo::zoo(zscore.values, zscore.dates)),
  weekly=precipQC_weekly_cycle(zoo::zoo(zscore.values, zscore.dates)),
  precision=precipQC_precision(zoo::zoo(zscore.values, zscore.dates))
)
stopifnot(
  isTRUE(zscore.flags[zscore.target, 1]), all(unique.flags),
  all(vapply(enhanced.tests, is.data.frame, logical(1))),
  all(vapply(enhanced.tests, function(z)
    all(c("station", "level", "assessed") %in% names(z)), logical(1)))
)

# RV filling preserves observations and returns complete provenance.
rv.dates <- seq(as.Date("2020-01-01"), by="day", length.out=60)
rv.values <- outer(seq_along(rv.dates), seq_len(9), function(day, station)
  pmax(0, day / 20 + station / 10))
colnames(rv.values) <- paste0("R", seq_len(9))
rv.values[20, "R1"] <- NA_real_
rv.data <- zoo::zoo(rv.values, rv.dates)
rv.metadata <- data.frame(
  station=colnames(rv.data), lon=seq(-71, -70.2, length.out=9),
  lat=rep(-33, 9), elevation=seq(100, 900, by=100)
)
rv <- precipQC_rv(
  rv.data, rv.metadata, elevation="elevation", radii=100,
  min.neighbours=3L, max.neighbours=8L
)
rv.qc <- precipQC(
  rv.data, metadata=rv.metadata, elevation="elevation",
  checks=no.checks, gap.fill=TRUE, rv.radii=100,
  rv.min.neighbours=3L, rv.max.neighbours=8L,
  min.years=0, max.missing=1, max.suspicious=1, verbose=FALSE
)
stopifnot(
  inherits(rv, "precipQC_rv"), is.finite(rv$filled[20, "R1"]),
  is.finite(rv$prediction[20, "R1"]), rv$n.references[20, "R1"] >= 3L,
  identical(rv$filled[-20, "R1"], rv.data[-20, "R1"]),
  inherits(rv.qc$gapfill, "precipQC_rv"),
  is.finite(rv.qc$accepted.gapfilled[20, "R1"]),
  is.null(rv.qc$enhanced)
)

rank.dates <- seq(as.Date("2020-01-01"), by="day", length.out=90)
rank.base <- 2 + sin(seq_along(rank.dates) / 6)
rank.precip <- zoo::zoo(
  cbind(S1=rank.base, S2=rank.base, S3=rank.base, S4=rank.base),
  rank.dates
)
rank.metadata <- data.frame(
  code=colnames(rank.precip), longitude=c(0, 0.01, 0.02, 0.03),
  latitude=rep(0, 4), height_m=c(100, 2100, 100, 100)
)
rank.horizontal <- precipQC_spatial(
  rank.precip, metadata=rank.metadata, station.id="code",
  coords=c("longitude", "latitude"), n.neighbours=2,
  max.distance=10, min.overlap=30, min.correlation=-1
)
rank.elevation <- precipQC_spatial(
  rank.precip, metadata=rank.metadata, station.id="code",
  coords=c("longitude", "latitude"), n.neighbours=2,
  max.distance=10, min.overlap=30, min.correlation=-1,
  elevation="height_m", elevation.scale=100
)
stopifnot(
  identical(rank.horizontal$neighbours$S1, c("S2", "S3")),
  identical(rank.elevation$neighbours$S1, c("S3", "S4"))
)

daily.wrapper <- precipQC(
  daily[, 1:2], metadata=metadata[1:2, ], checks=no.checks,
  min.years=0, max.missing=1, max.suspicious=1
)
stopifnot(identical(daily.wrapper$settings$resolution, "daily"))

# Verify daily progress output and the fully quiet mode.
progress.checks <- no.checks
progress.checks["range"] <- TRUE
quiet.messages <- capture.output(
  quiet.qc <- precipQC(
    daily[, 1:2], metadata=metadata[1:2, ], checks=progress.checks,
    min.years=0, max.missing=1, max.suspicious=1, verbose=FALSE
  ),
  type="message"
)
daily.messages <- capture.output(
  verbose.qc <- precipQC(
    daily[, 1:2], metadata=metadata[1:2, ], checks=progress.checks,
    min.years=0, max.missing=1, max.suspicious=1, verbose=TRUE
  ),
  type="message"
)
invalid.verbose <- try(precipQC(
  daily[, 1:2], checks=no.checks, min.years=0,
  max.missing=1, max.suspicious=1, verbose=NA
), silent=TRUE)
stopifnot(
  identical(formals(precipQC)$verbose, TRUE),
  identical(formals(precipQC_daily)$verbose, TRUE),
  identical(formals(precipQC_subdaily)$verbose, TRUE),
  identical(formals(precipQC)$from, quote(start(x))),
  identical(formals(precipQC)$to, quote(end(x))),
  length(quiet.messages) == 0L,
  inherits(quiet.qc, "precipQC"), inherits(verbose.qc, "precipQC"),
  any(grepl("Detected daily data", daily.messages, fixed=TRUE)),
  any(grepl("Starting daily QC", daily.messages, fixed=TRUE)),
  any(grepl("Running physical-range check", daily.messages, fixed=TRUE)),
  any(grepl("Completed daily QC", daily.messages, fixed=TRUE)),
  inherits(invalid.verbose, "try-error")
)

# Time bounds are applied before dispatch and retained in the audit settings.
daily.subset <- precipQC(
  daily[, 1:2], metadata=metadata[1:2, ], checks=no.checks,
  from=daily.dates[101], to=daily.dates[200], min.years=0,
  max.missing=1, max.suspicious=1, verbose=FALSE
)
invalid.period <- try(
  precipQC(daily[, 1:2], checks=no.checks,
           from=daily.dates[200], to=daily.dates[101]), silent=TRUE
)
stopifnot(
  identical(start(daily.subset$accepted.data), daily.dates[101]),
  identical(end(daily.subset$accepted.data), daily.dates[200]),
  identical(daily.subset$settings$from, daily.dates[101]),
  identical(daily.subset$settings$to, daily.dates[200]),
  inherits(invalid.period, "try-error")
)

# Spatial QC defaults to metadata-aware activation but remains overridable.
implicit.checks <- no.checks[names(no.checks) != "spatial"]
implicit.no.metadata <- precipQC_daily(
  daily[1:120, 1:3], checks=implicit.checks,
  min.years=0, max.missing=1, max.suspicious=1, verbose=FALSE
)
implicit.metadata <- precipQC_daily(
  daily[1:120, 1:3], metadata=metadata[1:3, ],
  checks=implicit.checks, spatial.days=1L, min.overlap=30,
  min.years=0, max.missing=1, max.suspicious=1, verbose=FALSE
)
stopifnot(
  identical(unname(implicit.no.metadata$settings$checks["spatial"]), FALSE),
  is.null(implicit.no.metadata$neighbours),
  identical(unname(implicit.metadata$settings$checks["spatial"]), TRUE),
  is.list(implicit.metadata$neighbours),
  length(utils::help("precipQC-class", package="hydroTSM")) > 0L,
  length(utils::help("precipQC_class", package="hydroTSM")) > 0L
)

################################################################################
# Sub-daily precipitation QC                                                  #
################################################################################

subdaily.times <- seq(
  as.POSIXct("2021-01-01 00:00:00", tz="UTC"),
  by="hour", length.out=24 * 30
)
subdaily.base <- stats::rexp(length(subdaily.times), rate=1)
subdaily.base[subdaily.base < 1.5] <- 0
subdaily.values <- cbind(
  S1=subdaily.base,
  S2=pmax(0, subdaily.base + stats::rnorm(length(subdaily.base), 0, 0.05)),
  S3=pmax(0, subdaily.base + stats::rnorm(length(subdaily.base), 0, 0.05)),
  S4=subdaily.base
)
subdaily.values[20, "S1"] <- -1
subdaily.values[200:201, "S2"] <- 30
subdaily <- zoo::zoo(subdaily.values, subdaily.times)

subdaily.qc <- precipQC_subdaily(
  subdaily, metadata=metadata, min.years=0, max.suspicious=1,
  max.distance=1000, min.overlap=30, spatial.hours=c(0, 3, 6),
  checks=c(monthly.accumulation=FALSE, breakpoint=FALSE),
  elevation="elevation"
)

stopifnot(
  inherits(subdaily.qc, "precipQC"),
  identical(subdaily.qc$settings$resolution, "subdaily"),
  identical(subdaily.qc$settings$interval.hours, 1),
  isTRUE(subdaily.qc$flags$range[20, "S1"]),
  all(subdaily.qc$flags$persistence[200:201, "S2"]),
  all(subdaily.qc$station.summary$recommendation == "accept"),
  inherits(zoo::index(subdaily.qc$accepted.data), "POSIXt")
)

weekday.subdaily.times <- seq(
  as.POSIXct("2020-01-01 00:00:00", tz="UTC"),
  as.POSIXct("2020-12-31 23:00:00", tz="UTC"), by="hour"
)
weekday.subdaily.dates <- as.Date(weekday.subdaily.times)
weekday.subdaily.mondays <- as.POSIXlt(weekday.subdaily.dates)$wday == 1L
weekday.subdaily.noon <- format(weekday.subdaily.times, "%H") == "12"
weekday.subdaily.values <- matrix(
  0, nrow=length(weekday.subdaily.times), ncol=2,
  dimnames=list(NULL, c("S1", "S2"))
)
weekday.subdaily.values[
  weekday.subdaily.noon & !weekday.subdaily.mondays, "S1"
] <- 1
weekday.subdaily.values[weekday.subdaily.noon, "S2"] <- 1
weekday.subdaily <- zoo::zoo(weekday.subdaily.values,
                             weekday.subdaily.times)
weekday.only <- c(
  range=FALSE, climatology=FALSE, persistence=FALSE,
  daily.accumulation=FALSE, monthly.accumulation=FALSE,
  weekday=TRUE, spatial=FALSE, dryspell=FALSE, breakpoint=FALSE
)
weekday.subdaily.qc <- precipQC_subdaily(
  weekday.subdaily, metadata=metadata[1:2, ], checks=weekday.only,
  min.years=0, max.missing=1, max.suspicious=1
)
stopifnot(
  all(weekday.subdaily.qc$flags$weekday[
    weekday.subdaily.mondays, "S1"
  ]),
  !any(weekday.subdaily.qc$flags$weekday[
    !weekday.subdaily.mondays, "S1"
  ]),
  !any(weekday.subdaily.qc$flags$weekday[, "S2"]),
  all(weekday.subdaily.qc$suspicious$action == "review")
)

subdaily.no.checks <- c(
  range=FALSE, climatology=FALSE, persistence=FALSE,
  daily.accumulation=FALSE, monthly.accumulation=FALSE,
  weekday=FALSE, spatial=FALSE, dryspell=FALSE, breakpoint=FALSE
)
partial.subdaily.checks <- subdaily.no.checks
partial.subdaily.checks["spatial"] <- TRUE
subdaily.partial <- precipQC_subdaily(
  subdaily[, 1:3], metadata=partial.metadata, station.id="gauge_id",
  coords=c("longitude", "latitude"), elevation="height_m",
  checks=partial.subdaily.checks, spatial.hours=0,
  max.distance=1000, min.overlap=30, min.years=0,
  max.missing=1, max.suspicious=1
)
stopifnot(
  identical(subdaily.partial$settings$resolution, "subdaily"),
  setequal(subdaily.partial$neighbours$S1, c("S2", "S3")),
  length(subdaily.partial$neighbours$S2) == 2L,
  length(subdaily.partial$neighbours$S3) == 2L
)
subdaily.wrapper <- precipQC(
  subdaily[, 1:2], metadata=metadata[1:2, ],
  checks=subdaily.no.checks, min.years=0,
  max.missing=1, max.suspicious=1,
  from=subdaily.times[25], to=subdaily.times[120]
)
invalid.subdaily.gapfill <- try(
  precipQC(subdaily[, 1:2], metadata=metadata[1:2, ],
           checks=subdaily.no.checks, gap.fill=TRUE), silent=TRUE
)
stopifnot(
  identical(subdaily.wrapper$settings$resolution, "subdaily"),
  identical(start(subdaily.wrapper$accepted.data), subdaily.times[25]),
  identical(end(subdaily.wrapper$accepted.data), subdaily.times[120]),
  inherits(invalid.subdaily.gapfill, "try-error")
)

# Verify sub-daily dispatch/stage messages and direct quiet execution.
subdaily.progress.checks <- subdaily.no.checks
subdaily.progress.checks["range"] <- TRUE
subdaily.quiet.messages <- capture.output(
  subdaily.quiet <- precipQC_subdaily(
    subdaily[, 1:2], metadata=metadata[1:2, ],
    checks=subdaily.progress.checks, min.years=0,
    max.missing=1, max.suspicious=1, verbose=FALSE
  ),
  type="message"
)
subdaily.messages <- capture.output(
  subdaily.verbose <- precipQC(
    subdaily[, 1:2], metadata=metadata[1:2, ],
    checks=subdaily.progress.checks, min.years=0,
    max.missing=1, max.suspicious=1, verbose=TRUE
  ),
  type="message"
)
stopifnot(
  length(subdaily.quiet.messages) == 0L,
  inherits(subdaily.quiet, "precipQC"),
  inherits(subdaily.verbose, "precipQC"),
  any(grepl("Detected hourly data", subdaily.messages, fixed=TRUE)),
  any(grepl("Starting sub-daily QC", subdaily.messages, fixed=TRUE)),
  any(grepl("Running physical-range check", subdaily.messages, fixed=TRUE)),
  any(grepl("Completed sub-daily QC", subdaily.messages, fixed=TRUE))
)

# The separate sub-daily station worker must also match serial execution.
subdaily.parallel.checks <- subdaily.no.checks
subdaily.parallel.checks["persistence"] <- TRUE
subdaily.serial <- precipQC_subdaily(
  subdaily[, 1:2], checks=subdaily.parallel.checks,
  min.years=0, max.missing=1, max.suspicious=1, verbose=FALSE
)
subdaily.socket <- precipQC_subdaily(
  subdaily[, 1:2], checks=subdaily.parallel.checks,
  min.years=0, max.missing=1, max.suspicious=1, verbose=FALSE,
  ncores=2L, parallel.type="socket"
)
stopifnot(identical(subdaily.serial$flags, subdaily.socket$flags),
          identical(subdaily.serial$station.summary,
                    subdaily.socket$station.summary))

monthly <- zoo::zoo(matrix(seq_len(12), ncol=1,
                           dimnames=list(NULL, "S1")),
                    zoo::as.yearmon(seq(as.Date("2020-01-01"),
                                        by="month", length.out=12)))
invalid.monthly <- try(precipQC(monthly), silent=TRUE)
stopifnot(inherits(invalid.monthly, "try-error"))

invalid.subdaily <- try(
  precipQC_subdaily(daily[, 1:2], metadata=metadata[1:2, ]),
  silent=TRUE
)
invalid.daily <- try(
  precipQC_daily(subdaily[, 1:2], metadata=metadata[1:2, ]),
  silent=TRUE
)
stopifnot(inherits(invalid.subdaily, "try-error"),
          inherits(invalid.daily, "try-error"))

# Parallel PSOCK execution must preserve serial flags and station order.
parallel.checks <- c(
  range=TRUE, duplicate=FALSE, frequency=FALSE, gap=FALSE,
  climatology=FALSE, persistence=TRUE, accumulation=FALSE,
  weekday=FALSE, spatial=TRUE, dryspell=FALSE, breakpoint=FALSE,
  zero.repetition=FALSE, duplicate.month=FALSE,
  duplicate.yearmonth=FALSE, zscore=FALSE, spatiotemporal=FALSE,
  unique.dry=FALSE, truncation=FALSE, small.gaps=FALSE,
  weekly.cycle=FALSE, precision=FALSE
)
parallel.serial <- precipQC_daily(
  daily[1:120, ], checks=parallel.checks, min.overlap=30,
  min.years=0, max.missing=1, max.suspicious=1, verbose=FALSE
)
parallel.messages <- capture.output(
  parallel.socket <- precipQC_daily(
    daily[1:120, ], checks=parallel.checks, min.overlap=30,
    min.years=0, max.missing=1, max.suspicious=1, verbose=TRUE,
    ncores=2L, parallel.type="socket", cluster.nodes="localhost"
  ), type="message"
)
stopifnot(
  identical(parallel.serial$flags, parallel.socket$flags),
  identical(parallel.serial$station.summary,
            parallel.socket$station.summary),
  identical(parallel.serial$neighbours, parallel.socket$neighbours),
  identical(parallel.socket$settings$ncores, 2L),
  identical(parallel.socket$settings$parallel.type, "socket"),
  any(grepl("Using socket backend with 2 worker(s) across 1 node(s)",
            parallel.messages, fixed=TRUE))
)

# Invalid backend controls fail before QC is started.
invalid.cores <- try(precipQC_daily(daily, ncores=0), silent=TRUE)
invalid.nodes <- try(
  precipQC_daily(daily, ncores=2, parallel.type="fork",
                 cluster.nodes="localhost"), silent=TRUE
)
stopifnot(inherits(invalid.cores, "try-error"),
          inherits(invalid.nodes, "try-error"))

plot.file <- tempfile(fileext=".pdf")
grDevices::pdf(plot.file)
plot(daily.qc)
grDevices::dev.off()
stopifnot(file.exists(plot.file), file.info(plot.file)$size > 0)
