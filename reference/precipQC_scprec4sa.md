# SC-PREC4SA daily precipitation quality-control tests

Standalone implementations of the standard observation-level and
enhanced station-level checks described for the SC-PREC4SA daily
precipitation dataset. The functions are also individually switchable
through
[`precipQC_daily`](https://hzambran.github.io/hydroTSM/reference/precipQC_daily.md).

## Usage

``` r
precipQC_zero_repetition(
  x, completeness=0.85, iqr.factor=6, wet.threshold=0.1,
  min.wet.fraction=0.05
)

precipQC_duplicate_sequence(
  x, mode=c("subsequent_month", "subsequent_year_month"),
  max.lag=11L, min.equal=10L, min.correlation=0.3,
  dry.threshold=0.5
)

precipQC_zscore(
  x, window=15L, z=9, min.years=10L, iterations=3L,
  wet.threshold=0.1, arid.wet.fraction=0.05,
  arid.multiplier=3
)

precipQC_spatiotemporal(
  x, metadata, station.id="station", coords=c("lon", "lat"),
  n.neighbours=5L, max.distance=400, probability=0.9999,
  ncores=1L, parallel.type=c("socket", "fork", "serial"),
  cluster.nodes=NULL
)

precipQC_unique_dry(
  x, min.unique=15L, dry.fraction=0.995,
  dry.threshold=0.5, wet.threshold=0.1,
  min.wet.fraction=0.05
)

precipQC_truncation(
  x, max.windows=c(180L, 90L), median.window=180L, rounding=10,
  level1.years=3L, level2.years=5L, wet.threshold=0.1,
  arid.wet.fraction=0.15
)

precipQC_small_gaps(
  x, completeness=0.8, wet.threshold=0.1,
  arid.wet.fraction=0.15
)

precipQC_weekly_cycle(
  x, wet.threshold=0.1, alpha=0.05,
  max.significant=2L, max.difference=0.1,
  arid.wet.fraction=0.05
)

precipQC_precision(
  x, completeness=0.8, wet.threshold=0.1,
  arid.wet.fraction=0.15
)

precipQC_enhanced_eligibility(
  x, flags=NULL, min.calendar.years=10L,
  min.consecutive.years=5L, annual.days=255L
)
```

## Arguments

- x:

  A numeric daily `zoo` object with one uniquely named station per
  column.

- completeness:

  Minimum finite fraction of a calendar year used by the
  zero-repetition, small-gap, or precision check.

- iqr.factor:

  Number of interquartile ranges around the climatological median annual
  zero frequency.

- wet.threshold:

  Depth in mm/day separating wet and dry observations.

- min.wet.fraction, arid.wet.fraction:

  Wet-observation fractions below which the corresponding test is
  suppressed or made more conservative for very dry climates.

- mode:

  Whether duplicates are sought in up to 11 subsequent chronological
  months or in the same calendar month of up to 11 subsequent years.

- max.lag:

  Maximum number of subsequent months or years examined.

- min.equal:

  Minimum equal paired values after values below `dry.threshold` are
  treated as dry. Pairs that are both dry do not count.

- min.correlation:

  Minimum Pearson correlation of complete daily pairs before duplicate
  values are assessed.

- dry.threshold:

  Depth in mm/day below which values are treated as dry by the duplicate
  or full-dry screen.

- window:

  Calendar-day half-window on either side of a target day for the
  z-score test.

- z:

  Standard-deviation multiplier for the moving-calendar z-score. The
  paper specifies nine.

- min.years:

  Minimum distinct years contributing to a moving-calendar z-score.

- iterations:

  Maximum number of flag-and-recompute z-score passes.

- arid.multiplier:

  Multiplier applied to `z` when the station wet fraction does not
  exceed `arid.wet.fraction`.

- metadata:

  A data.frame with one row per station and the selected identifier and
  coordinate fields. Stations lacking either coordinate remain unflagged
  by this particular test.

- station.id:

  Name of the metadata station-identifier field.

- coords:

  Names of longitude and latitude metadata fields in decimal degrees.

- n.neighbours:

  Number of nearest located stations required by the
  spatiotemporal-isolation test. SC-PREC4SA uses five.

- max.distance:

  Maximum target–reference distance in km.

- probability:

  Upper empirical probability used for target–neighbour and adjacent-day
  absolute differences.

- ncores, parallel.type, cluster.nodes:

  Parallel controls for the standalone spatiotemporal test. See
  [`precipQC_daily`](https://hzambran.github.io/hydroTSM/reference/precipQC_daily.md).

- min.unique:

  Minimum distinct finite station values.

- dry.fraction:

  Maximum fraction of finite values permitted below `dry.threshold`.

- rounding:

  Increment in mm/day used to identify a stable rounded upper border.

- max.windows, median.window:

  Successive centred moving-maximum widths and the following centred
  moving-median width used to estimate the truncation border.

- level1.years, level2.years:

  Minimum consecutive years at the same upper border assigned enhanced
  levels 1 and 2.

- alpha:

  Two-sided binomial-test significance level for weekday wet occurrence.

- max.significant:

  Largest number of significant weekdays still eligible for enhanced
  level 1. More significant weekdays produce level 2.

- max.difference:

  Wet-probability difference between significant and comparison weekdays
  that produces enhanced level 2.

- flags:

  `NULL`, one logical flag object, or a list of logical `zoo` flag
  objects matching `x`. Flagged observations are treated as missing
  before enhanced-QC eligibility is assessed.

- min.calendar.years:

  Minimum observations required for each of the 365 non-leap calendar
  days.

- min.consecutive.years:

  Minimum consecutive qualifying years.

- annual.days:

  Minimum finite observations that make one calendar year qualify.

## Details

The standard checks follow Huerta et al. (2025): SQC-02 compares
sufficiently complete annual zero frequencies with the station median
plus or minus six IQR; SQC-03 and SQC-04 detect correlated sequences
containing at least ten equal non-dry values; SQC-05 iteratively
compares each observation with the mean plus nine standard deviations in
a centred calendar window; SQC-06 requires an observation to be extreme
relative to five nearby stations and both adjacent days; and SQC-07
detects stations with fewer than 15 unique values or more than 99.5
percent dry values. SQC-01 is implemented by
[`precipQC_persistence`](https://hzambran.github.io/hydroTSM/reference/precipQC_tests.md)
with its default five identical values at or above 10 mm/day.

The enhanced checks return levels 0 (no evidence), 1 (moderate
evidence), or 2 (strong evidence). EQC-01 diagnoses a stable upper
recording border, EQC-02 absent small-value bins, EQC-03 weekday cycles,
and EQC-04 changes in tenths-digit patterns. Dry-climate and
limited-precision safeguards follow the paper. In the main workflow,
level 2 from EQC-01–EQC-03 contributes a station discard recommendation;
EQC-04 remains diagnostic, as in the published final selection.

`precipQC_enhanced_eligibility` implements the article's preselection:
after standard-QC flags are set aside, all 365 non-leap calendar days
need at least ten observations and at least five consecutive years need
255 finite days. The main workflow automatically assigns level 0 and
`assessed=FALSE` to enhanced tests at ineligible stations.

These are screening tests, not proof of measurement error. In
particular, convective precipitation may be spatially isolated. Every
flag, enhanced level, and recommendation reason is retained for audit.

## Value

The standard functions return logical `zoo` flags, except
`precipQC_spatiotemporal`, which returns a list containing logical
`flags` and selected `neighbours`. Enhanced functions return one
data.frame row per station with `station`, `level`, `assessed`, and
test-specific diagnostics. `precipQC_enhanced_eligibility` returns a
station data.frame with the two criteria and their combined `eligible`
decision.

## References

Huerta, A., Serrano-Notivoli, R. and Broennimann, S. (2025). A serially
complete daily precipitation dataset for South America (SC-PREC4SA).
*Scientific Data*, 12, 1006. doi:10.1038/s41597-025-05312-1.

## Author

Mauricio Zambrano-Bigiarini, <mzb.devel@gmail.com>

## See also

[`precipQC_daily`](https://hzambran.github.io/hydroTSM/reference/precipQC_daily.md),
[`precipQC_persistence`](https://hzambran.github.io/hydroTSM/reference/precipQC_tests.md),
[`precipQC_rv`](https://hzambran.github.io/hydroTSM/reference/precipQC_rv.md)

## Examples

``` r
dates <- seq(as.Date("2000-01-01"), by="day", length.out=400)
x <- zoo(cbind(A=seq_along(dates) %% 8,
               B=(seq_along(dates) + 2) %% 9), dates)

zero.flags <- precipQC_zero_repetition(x)
levels <- precipQC_weekly_cycle(x)
head(zero.flags)
#>                A     B
#> 2000-01-01 FALSE FALSE
#> 2000-01-02 FALSE FALSE
#> 2000-01-03 FALSE FALSE
#> 2000-01-04 FALSE FALSE
#> 2000-01-05 FALSE FALSE
#> 2000-01-06 FALSE FALSE
levels
#>   station level assessed significant.weekdays max.probability.difference
#> 1       A     0     TRUE                    0                          0
#> 2       B     0     TRUE                    0                          0
```
