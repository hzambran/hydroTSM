%%File precipQC_daily.Rd
%% Part of the hydroTSM R package, https://github.com/hzambran/hydroTSM
%% Copyright 2026 Mauricio Zambrano-Bigiarini
%% Distributed under GPL 2 or later

\name{precipQC_daily}
\Rdversion{1.1}
\alias{precipQC_daily}

\title{Quality control of daily precipitation time series}

\description{
Applies a conservative, multi-test quality-control workflow to one or more
daily precipitation series in a \code{zoo} object. Individual observations are
flagged for review or rejection, stations are recommended for acceptance or
discarding, and no files are written.
}

\usage{
precipQC_daily(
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
  from=start(x), to=end(x)
)
}

\arguments{
  \item{x}{
A \code{zoo} object with a daily \code{Date} or \code{POSIXt} index. Each
column is one precipitation station and must have a unique name. Values are
assumed to be precipitation depths in mm per day.
}
  \item{metadata}{
\code{NULL}, or a data.frame with one row per station. Extra columns are
preserved in the accepted and discarded metadata outputs. When supplied, it
must contain the identifier, longitude, and latitude fields selected by
\code{station.id} and \code{coords}. Rows may be in any order and extra
stations are allowed. When \code{NULL}, spatial tests retain the
correlation-only behaviour and generated station metadata are returned.
Reference-value gap filling requires supplied metadata and usable coordinates
for the target and its reference stations.
}
  \item{station.id}{
Character string naming the metadata column that contains the column names of
\code{x}.
}
  \item{coords}{
Two character strings naming longitude and latitude columns in
\code{metadata}, in that order. Both columns must be numeric and expressed
in decimal degrees. Individual entries may be \code{NA}; a station has a
usable location only when both entries are present. Non-missing longitude and
latitude values must be finite and lie in \code{[-180, 180]} and
\code{[-90, 90]}, respectively.
}
  \item{elevation}{
\code{NULL}, or a character string naming an optional numeric metadata column
of station elevations in metres. It is used only when explicitly selected.
}
  \item{elevation.scale}{
Positive elevation-decay scale in metres. With elevation metadata, candidate
neighbours and their spatial weights are penalized by
\code{exp(-abs(dz) / elevation.scale)}. A smaller value gives elevation
difference more influence. The argument has no effect when
\code{elevation=NULL}.
}
  \item{checks}{
Named logical vector. Any subset of \code{"range"}, \code{"climatology"},
\code{"duplicate"}, \code{"frequency"}, \code{"gap"},
\code{"persistence"}, \code{"accumulation"}, \code{"weekday"},
\code{"spatial"}, \code{"dryspell"}, \code{"breakpoint"},
\code{"zero.repetition"}, \code{"duplicate.month"},
\code{"duplicate.yearmonth"}, \code{"zscore"},
\code{"spatiotemporal"}, \code{"unique.dry"}, \code{"truncation"},
\code{"small.gaps"}, \code{"weekly.cycle"}, and \code{"precision"} can be
supplied to override the defaults. All checks except \code{"spatial"} and
\code{"spatiotemporal"} are active by default; those two default to
\code{!is.null(metadata)}.
}
  \item{duplicate.min.month, duplicate.min.year, duplicate.min.nonzero}{
Minimum complete paired month positions, complete paired year positions, and
non-zero totals in both blocks for copied-block detection.
}
  \item{frequency.window, frequency.min.samples}{
Number of consecutive non-zero reports examined for clustered identical values
and minimum calendar-month wet sample used for their percentile screen.
}
  \item{gap.threshold, gap.min.samples}{
Minimum adjacent separation in a sorted calendar-month wet distribution and
minimum wet sample required for that check.
}
  \item{lower, upper}{
Physical lower and upper limits, in mm/day. The default upper limit is the
historical 24-hour world record used by Hamada et al. (2011). Regional limits
should be supplied when authoritative values are available.
}
  \item{wet.threshold}{
Depth in mm separating dry and wet observations.
}
  \item{climatology.window}{
Odd or even positive integer giving the width, in calendar days, of the
moving day-of-year climatological window.
}
  \item{climatology.prob}{
Upper empirical probability used by the climatological test.
}
  \item{climatology.z}{
Number of robust standard deviations above the median on the
\code{log1p}-transformed scale.
}
  \item{climatology.min.samples}{
Minimum number of observations needed to estimate a climatological limit.
}
  \item{persistence.threshold}{
Minimum repeated non-zero value, in mm/day, to which
\code{persistence.run} is applied.
}
  \item{persistence.run}{
Minimum run length for repeated values at or above
\code{persistence.threshold}. The paper-based default flags five or more
identical values of at least 10 mm/day.
}
  \item{weekday.min.wet}{
Minimum number of wet days required in a station-year before the weekday
false-zero test is attempted.
}
  \item{weekday.alpha}{
Significance level for the exposure-adjusted chi-squared comparison of wet-day
occurrence among the seven weekdays.
}
  \item{weekday.ratio}{
Maximum ratio of observed to expected wet days used to identify an
under-recorded weekday after the overall weekday test is significant. It must
be in \code{(0, 1)}.
}
  \item{zero.completeness, zero.iqr}{
Minimum observed fraction for an annual zero-frequency assessment and the
number of interquartile ranges around the climatological median used by
SC-PREC4SA SQC-02.
}
  \item{sequence.max.lag, sequence.min.equal, sequence.min.correlation,
        sequence.dry.threshold}{
Maximum subsequent months or years examined, minimum equal paired non-dry
daily values, minimum paired-block correlation, and depth below which values
are treated as dry in SC-PREC4SA SQC-03 and SQC-04.
}
  \item{zscore.window, zscore.z, zscore.min.years, zscore.iterations}{
Calendar-day half-window, standard-deviation multiplier, minimum distinct
reference years, and iterative passes for SC-PREC4SA SQC-05. The paper's
multiplier of nine is tripled internally when no more than five percent of
finite observations are wet.
}
  \item{unique.min, unique.dry.fraction}{
Minimum distinct finite values and maximum fraction below 0.5 mm/day for the
SC-PREC4SA unique/full-dry station screen (SQC-07).
}
  \item{enhanced.completeness}{
Minimum finite fraction within a year used by the enhanced small-gap and
rounding/precision diagnostics.
}
  \item{enhanced.min.calendar.years, enhanced.min.consecutive.years,
        enhanced.annual.days}{
Eligibility controls applied before enhanced QC: required observations for
each of the 365 non-leap calendar days, required consecutive qualifying
years, and the number of finite days that makes a year qualify. The defaults
reproduce the article's 10-year-per-calendar-day and five consecutive years
with at least 255 days criteria.
}
  \item{spatiotemporal.prob}{
Upper empirical probability for target--neighbour and adjacent-day
differences in SC-PREC4SA SQC-06. Five located neighbours within
\code{max.distance} are required.
}
  \item{spatial.days}{
Positive integers giving the rolling accumulation durations, in days, at
which spatial consistency is tested. A flag at an accumulated endpoint is
expanded to every contributing daily value.
}
  \item{spatial.cr}{
Critical ratio for transformed observed-minus-neighbour-estimate residuals.
The default follows the initial value used by El Hachem et al. (2022).
}
  \item{n.neighbours}{
Maximum number of neighbours used for each target station.
}
  \item{max.distance}{
Maximum station-neighbour distance in km when coordinates are available.
}
  \item{min.neighbours}{
Minimum number of simultaneous valid neighbours needed for a spatial
estimate.
}
  \item{min.overlap}{
Minimum number of paired observations required when selecting neighbours.
}
  \item{min.correlation}{
Minimum Spearman correlation preferred when selecting neighbours. When too
few preferred neighbours remain, the best eligible neighbours are used.
}
  \item{max.candidates}{
Maximum candidate stations retained per target before exact neighbour
selection. Located targets retain the nearest candidates after distance and
elevation filtering; targets without usable coordinates use a deterministic
low-cost correlation screen. The default bounds work and memory for large
networks. Use \code{Inf} for exhaustive selection.
}
  \item{selection.samples}{
Maximum evenly spaced timestamps used for target--candidate correlation and
regression screening. All timestamps are used when the record is shorter.
The overlap threshold is scaled to the sample size. Use \code{Inf} for
exhaustive selection.
}
  \item{dryspell.days}{
Length of a target-station dry window to compare with neighbours.
}
  \item{neighbour.wet.days}{
Number of wet days a neighbour must have during a target-station dry window.
}
  \item{neighbour.fraction}{
Fraction of available neighbours that must corroborate a suspicious dry
window. It must be in \code{(0, 1]}.
}
  \item{correction}{
Correction policy. \code{"none"} (the default) preserves all observations;
\code{"set_na"} replaces confirmed suspicious observations by \code{NA};
\code{"spatial"} uses the native-scale spatial estimate when available and
\code{NA} otherwise.
}
  \item{min.evidence}{
Number of independent non-hard flags required to reject an observation.
Range, copied-block, clustered frequent-value, distribution-gap, persistence,
accumulated-total, and spatially corroborated dry-spell flags are treated as
hard evidence. A value with less evidence remains in the
\code{suspicious} table with action \code{"review"}.
}
  \item{max.missing}{
Maximum missing fraction allowed for a station recommendation of
\code{"accept"}. Missing timestamps inside the record span are included.
}
  \item{max.suspicious}{
Maximum proportion of a station's finite observations that may be confirmed as
suspicious while retaining a recommendation of \code{"accept"}. It must be a
single number in \code{[0, 1]}; the default \code{0.05} means 5 percent, not
0.05 percent. The proportion is calculated as the number of timestamps
classified as \code{"reject"} divided by the number of finite observed
values. Each timestamp is counted once even when several tests flag it, and
missing values are excluded because they are assessed separately by
\code{max.missing}.

An observation is confirmed when a hard test flags it or when at least
\code{min.evidence} active tests agree. Review-only flags therefore do not
contribute to this proportion. Exceeding \code{max.suspicious} changes the
station recommendation to \code{"discard"} and excludes that station from
\code{accepted.data} and \code{accepted.corrected}; it does not alter
individual flags, evidence classification, or corrections. In that case,
\code{station.summary$suspicious.tests} and the recommendation reason identify
the tests that flagged the confirmed suspicious observations. A value of zero
allows no confirmed suspicious observations, whereas one disables this
particular station-discard criterion.
}
  \item{min.years}{
Minimum record length in years required for a station recommendation of
\code{"accept"}. The default is intended for general QC; analyses of extremes
usually require substantially longer records.
}
  \item{discard.breakpoint}{
Logical. If \code{TRUE}, a large significant breakpoint also causes a station
recommendation of \code{"discard"}. It is \code{FALSE} by default because an
apparent change may be climatic rather than instrumental.
}
  \item{verbose}{
Logical. If \code{TRUE}, informative messages identify the workflow start,
the effective workers/nodes, each enabled test and spatial scale, evidence combination, and the final
station/observation summary. If \code{FALSE}, only these informational messages
are suppressed; warnings and errors remain visible.
}
  \item{ncores}{
Positive integer giving the total requested number of worker R processes over
all machines, not the number of workers per machine. The effective count is
\code{min(ncores, NCOL(x))}, so the function never creates more workers than
station columns. The effective count is recorded in
\code{result$settings$ncores}. The CRAN-safe default \code{ncores=1L} uses the
zero-overhead serial path and creates no socket or fork workers.
}
  \item{parallel.type}{
Parallel backend. \code{"socket"} uses portable PSOCK workers and supports
local or network hosts; \code{"fork"} uses copy-on-write workers on Unix-like
systems and is unavailable on Windows; \code{"serial"} explicitly requires
\code{ncores=1L}.
}
  \item{cluster.nodes}{
Worker locations for the \code{"socket"} backend. \code{NULL} places every
PSOCK worker on \code{"localhost"}; otherwise this must be a character vector
of non-empty host names. The host vector is recycled or truncated to the
effective worker count, so, for example, \code{ncores=8L} with
\code{cluster.nodes=c("node1", "node2")} requests eight workers distributed
alternately across the two hosts. Thus \code{ncores} determines the total
number of workers, whereas \code{cluster.nodes} determines where they run.
This argument is invalid with \code{parallel.type="fork"} or \code{"serial"}.
Remote hosts require non-interactive access, compatible R installations, and
the same hydroTSM version in a visible or shared library.
}
  \item{gap.fill}{
Logical. If \code{TRUE}, missing values are filled after QC with local
reference values (RVs). Confirmed rejected observations are also eligible
when \code{rv.fill.rejected=TRUE}. The default \code{FALSE} performs QC only.
}
  \item{rv.radii}{
Positive search radii in km used sequentially by RV gap filling. The defaults
are the SC-PREC4SA cycles of 175, 275, and 650 km.
}
  \item{rv.min.neighbours, rv.max.neighbours}{
Minimum and maximum simultaneously available reference stations for each
target day. SC-PREC4SA used 8 and 16, respectively.
}
  \item{rv.wet.probability}{
Wet-occurrence probability above which the fitted positive magnitude is used;
otherwise the RV is zero.
}
  \item{rv.covariates}{
\code{NULL} to use longitude, latitude, and the selected elevation field, or
a character vector selecting numeric metadata fields for the local RV models.
Rows with incomplete selected covariates cannot be targets or references.
}
  \item{rv.fill.rejected}{
Logical. If \code{TRUE}, confirmed observation-level rejections are set aside
before RV estimation and filled together with original gaps. If \code{FALSE},
only original missing values are filled.
}
  \item{from, to}{
Starting and ending bounds used by \code{window} to subset \code{x} before
validation and QC. Values must be compatible with the time-index class, lie
inside the available record, and satisfy \code{from <= to}. Defaults are
\code{start(x)} and \code{end(x)}.
}
}

\details{
The workflow combines tests that address different error mechanisms instead
of treating one statistical anomaly as proof of error.

Station-local tests are evaluated in balanced, contiguous column chunks.
Spatial geometry is cached once, candidate pools are bounded before exact
statistics are computed, and one native-scale neighbour graph is reused for
all accumulation scales. Row-wise robust spatial statistics use compiled code.
Target-station calculations are distributed, while already vectorized range
checks remain in the master process. Result columns retain their input order
and serial and parallel calls use the same algorithms. \code{"fork"} can use
less memory on a single Unix-like machine. The verbose
startup message reports the effective backend, worker count, and distinct
nodes, and all workers created by the call are stopped on exit.

\enumerate{
  \item \emph{Physical range}: negative depths and values above a defensible
  record limit are impossible or require review. Record limits are screening
  limits, not estimates of local return levels. This is the gross-error stage
  used by Hamada et al. (2011) and Estevez et al. (2022).

  \item \emph{Climatological plausibility}: precipitation is transformed with
  \code{log1p} to reduce positive skew. Within a moving 15-day calendar
  window, an upper limit combines an empirical quantile with a robust
  median/MAD limit. The largest exceedance is removed iteratively before the
  limit is recomputed. This is a robust adaptation of the calendar-window
  outlier test of Hamada et al. (2011), consistent with the robust and
  month-aware limits discussed by Stepanek et al. (2009), Estevez et al.
  (2022), and Golkhatmi and Farzandi (2024).

  \item \emph{Persistence}: identical non-zero values repeated for several
  days may indicate a stuck sensor, copied record, or truncated measurement.
  The defaults reproduce the daily criterion in Hamada et al. (2011), while
  Vicente-Serrano et al. (2010) and Estevez et al. (2022) independently use
  repeated-value screening in daily databases.

  \item \emph{Copied blocks, clustered identical values, and distribution
  gaps}: complete identical years or months, tiered frequent identical values
  among ten non-zero reports, and a wet-distribution tail separated by at
  least 300 mm are flagged as hard recording-integrity evidence. These tests
  reproduce the daily precipitation duplicate, frequent-value, and gap checks
  of Durre et al. (2010), with explicit minimum samples to avoid declaring
  sparse blocks identical.

  \item \emph{Accumulated totals}: a large value immediately after missing
  days is flagged as a possible multi-day accumulation. Automatic
  redistribution is not attempted because the period and total must be known
  reliably. Scherrer et al. (2011) redistributed known accumulated totals
  proportionally to spatial estimates.

  \item \emph{Systematic weekday false zeros}: within each station-year, the
  distribution of wet days is compared with the weekday exposure. If the
  distribution is highly inconsistent and a weekday records at most the
  requested fraction of its expected wet days, dry values on that weekday are
  flagged for review. This operationalizes the weekday-zero quality component
  of Estevez et al. (2022), with exposure adjustment to avoid mistaking
  uneven missingness for under-recording.

  \item \emph{Multi-scale spatial consistency}: each station is removed in
  turn, its transformed precipitation is estimated from up to ten nearby
  stations, and the residual is standardized by local and historical robust
  dispersion. The test is repeated for 1-, 3-, and 7-day rolling totals by
  default. Geographic distance limits the candidate set. If elevation is
  supplied, height similarity also affects neighbour ranking and the
  inverse-distance weights, which avoids treating a nearby station across a
  large orographic contrast as equally representative. A station missing
  either coordinate remains testable: its neighbours are selected by temporal
  correlation. For a located target, eligible located neighbours are preferred
  and unlocated neighbours are conservative fallbacks that are not subjected
  to \code{max.distance} because their distance is unknown. This combines the
  neighbour logic of Scherrer et al. (2011) with
  the multi-aggregation critical-ratio idea of El Hachem et al. (2022).
Relative candidate/reference comparisons are also supported by Stepanek et
  al. (2009) and Vicente-Serrano et al. (2010).

  \item \emph{Spatially corroborated dry spells}: a long target-station dry
  period is flagged only when the selected neighbours repeatedly record wet
  days, adapting the GSDR-QC dry-neighbour rule of Lewis et al. (2021) and the
  suspect-zero comparisons of Vicente-Serrano et al. (2010) and Golkhatmi and
  Farzandi (2024).

  \item \emph{Homogeneity}: Pettitt rank tests are applied to sufficiently
  complete annual precipitation totals, wet-day counts, maxima, and counts
  above the station's wet-day 99th percentile. P-values are Holm-adjusted and
  the strongest diagnostic is reported. The multi-indicator design follows
  Vicente-Serrano et al. (2010); the cautious interpretation and use of
  multiple evidence follows Stepanek et al. (2009). The breakpoint is
  diagnostic by default because station moves, equipment changes, and true
  climatic changes can produce similar signals.

  \item \emph{SC-PREC4SA standard and enhanced QC}: annual zero frequency,
  subsequent-month and same-month/subsequent-year duplicates, iterative
  moving-calendar z scores, five-neighbour spatiotemporal isolation, and
  unique/full-dry screens complement the existing tests. Enhanced diagnostics
  assign levels 0--2 for truncation, small gaps, weekday cycles, and
  rounding/precision. Level 2 in the first three contributes a station
  discard reason; precision remains diagnostic, matching the paper's final
  selection rule. Enhanced levels are assessed only after standard flags are
  set aside and both published record-length criteria are met. See
  \code{\link{precipQC_scprec4sa}}.
}

Convective precipitation can be genuinely local. Therefore a spatial flag by
itself is labelled for review, and default correction is disabled. Confirmed
rejection requires either a hard physical/recording test or at least
\code{min.evidence} coincident flags. Correlation-only results for stations
without coordinates should be interpreted more cautiously because geographic
proximity cannot be verified.
}

\value{
An object of class \code{"precipQC"}, which is a list containing:
\itemize{
  \item \code{accepted.metadata} and \code{discarded.metadata}: station
  metadata plus QC diagnostics and the recommendation reason;
  \item \code{accepted.data}: unmodified daily series for accepted stations;
  \item \code{accepted.corrected}: accepted-station series after the requested
  correction policy;
  \item \code{accepted.gapfilled}: accepted-station series after optional RV
  gap filling, or \code{NULL};
  \item \code{suspicious}: one row per flagged station-time value, including
  the tests, evidence count, action, spatial estimate, and correction;
  \item \code{corrections}: an audit table of changed values;
  \item \code{flags}: named logical \code{zoo} objects returned by the
  individual tests;
  \item \code{flag.count} and \code{rejected}: evidence counts and confirmed
  point decisions;
  \item \code{station.summary}: completeness, review and suspicious fractions,
  the tests associated with confirmed suspicious observations in
  \code{suspicious.tests}, breakpoint diagnostics, recommendation, and reason;
  \item \code{enhanced}: SC-PREC4SA enhanced station diagnostic tables;
  \item \code{gapfill}: the complete \code{\link{precipQC_rv}} audit object,
  or \code{NULL}; and
  \item \code{breakpoint}, spatial diagnostics, neighbours, and settings.
}
}

\references{
Durre, I., Menne, M. J., Gleason, B. E., Houston, T. G. and Vose, R. S.
(2010). Comprehensive automated quality assurance of daily surface
observations. \emph{Journal of Applied Meteorology and Climatology}, 49,
1615--1633.

Hamada, A., Arakawa, O. and Yatagai, A. (2011). An automated quality
control method for daily rain-gauge data. \emph{Global Environmental
Research}, 15, 183--192.

Scherrer, S. C., Begert, M., Croci-Maspoli, M. and Appenzeller, C. (2011).
Operational quality control of daily precipitation using
spatio-climatological plausibility testing. \emph{Meteorologische
Zeitschrift}, 20, 397--407.

El Hachem, A. et al. (2022). Space-time statistical quality control of
extreme precipitation observations. \emph{Hydrology and Earth System
Sciences}, 26, 6137--6146.

Lewis, E. et al. (2021). Quality control of a global hourly rainfall
dataset. \emph{Environmental Modelling and Software}, 144, 105169.

Stepanek, P., Zahradnicek, P. and Skalak, P. (2009). Data quality control and
homogenization of air temperature and precipitation series in the area of the
Czech Republic in the period 1961--2007. \emph{Advances in Science and
Research}, 3, 23--26.

Vicente-Serrano, S. M., Begueria, S., Lopez-Moreno, J. I., Garcia-Vera, M. A.
and Stepanek, P. (2010). A complete daily precipitation database for northeast
Spain: reconstruction, quality control, and homogeneity. \emph{International
Journal of Climatology}, 30, 1146--1163.

Estevez, J., Llabres-Brustenga, A., Casas-Castillo, M. C., Garcia-Marin, A. P.,
Kirchner, R. and Rodriguez-Sola, R. (2022). A quality control procedure for
long-term series of daily precipitation data in a semiarid environment.
\emph{Theoretical and Applied Climatology}, 149, 1029--1041.

Golkhatmi, N. S. N. and Farzandi, M. (2024). Enhancing rainfall data
consistency and completeness: a spatiotemporal quality control approach and
missing data reconstruction using MICE on large precipitation datasets.
\emph{Water Resources Management}, 38, 815--833.

Serrano-Notivoli, R. and Tejedor, E. (2021). From rain to data: a review of the
creation of monthly and daily station-based gridded precipitation datasets.
\emph{WIREs Water}, 8, e1555.

Huerta, A., Serrano-Notivoli, R. and Broennimann, S. (2025). A serially
complete daily precipitation dataset for South America (SC-PREC4SA).
\emph{Scientific Data}, 12, 1006. doi:10.1038/s41597-025-05312-1.
}

\author{
Mauricio Zambrano-Bigiarini, \email{mzb.devel@gmail.com}
}

\seealso{
\code{\link{precipQC}}, \code{\link{precipQC_subdaily}},
\code{\link{precipQC_range}}, \code{\link{precipQC_weekday}},
\code{\link{precipQC_spatial}}, \code{\link{precipQC_scprec4sa}},
\code{\link{precipQC_rv}}, \code{\link{plot.precipQC}},
\code{\link[zoo]{zoo}}
}

\examples{
set.seed(1)
dates <- seq(as.Date("2018-01-01"), by="day", length.out=400)
values <- matrix(stats::rgamma(length(dates) * 3, 0.4, 1),
                 ncol=3)
values[values < 1] <- 0
values[20, 1] <- -1
colnames(values) <- c("A", "B", "C")
pcp <- zoo(values, dates)

meta <- data.frame(code=colnames(pcp),
                   longitude=c(-71.2, -71.1, -71.0),
                   latitude=c(-33.2, -33.1, -33.0),
                   altitude_m=c(100, 250, 400))

qc <- precipQC_daily(pcp, metadata=meta, station.id="code",
                     coords=c("longitude", "latitude"),
                     elevation="altitude_m", min.years=0,
                     checks=c(breakpoint=FALSE))
qc$station.summary
head(qc$suspicious)
plot(qc)
}

\keyword{ts}
\keyword{manip}
