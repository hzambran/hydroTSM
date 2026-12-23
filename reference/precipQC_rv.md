# Gap-fill daily precipitation with local reference values

Fills selected daily precipitation gaps with local reference values
(RVs) estimated independently for each target day and location. Observed
values are preserved and all predictions, uncertainties, reference
counts, and filling cycles are returned without writing files.

## Usage

``` r
precipQC_rv(
  x, metadata, station.id="station", coords=c("lon", "lat"),
  elevation=NULL, covariates=NULL, radii=c(175, 275, 650),
  min.neighbours=8L, max.neighbours=16L, wet.threshold=0.1,
  wet.probability=0.5, fill.mask=NULL, ncores=1L,
  parallel.type=c("socket", "fork", "serial"), cluster.nodes=NULL
)
```

## Arguments

- x:

  A numeric daily `zoo` object with one uniquely named station per
  column.

- metadata:

  A data.frame with one row per station and the selected identifier,
  longitude, latitude, and optional predictor fields.

- station.id:

  Name of the metadata field containing `colnames(x)`.

- coords:

  Names of longitude and latitude metadata fields in decimal degrees.

- elevation:

  `NULL`, or the name of an optional numeric elevation field in metres.

- covariates:

  `NULL` to use longitude, latitude, and the selected elevation field,
  or a character vector selecting numeric metadata fields used in both
  local models. A station with an incomplete selected covariate is left
  unfilled and is not used as a reference.

- radii:

  Positive target–reference search radii in km, applied sequentially.
  The defaults reproduce the three SC-PREC4SA cycles.

- min.neighbours, max.neighbours:

  Minimum and maximum reference observations used for a target day. The
  nearest available references are retained.

- wet.threshold:

  Depth in mm/day separating dry and wet reference observations.

- wet.probability:

  Occurrence probability above which the predicted positive magnitude is
  used; otherwise the RV is zero.

- fill.mask:

  `NULL` to fill missing cells, or a non-missing logical matrix or `zoo`
  object with the same dimensions as `x`. `TRUE` cells are eligible for
  replacement. In normal standalone use those cells should be missing;
  the main QC workflow also uses this mechanism for confirmed rejected
  observations after first setting them aside.

- ncores:

  Positive integer giving the total requested worker processes. Work is
  split by target stations within each radius cycle.

- parallel.type:

  `"socket"`, `"fork"`, or `"serial"`. See
  [`precipQC_daily`](https://hzambran.github.io/hydroTSM/reference/precipQC_daily.md).

- cluster.nodes:

  `NULL` for local socket workers, or PSOCK host names. This selects
  worker locations; `ncores` selects their total count.

## Details

The method is a dependency-light interpretation of the RV concept used
by SC-PREC4SA and the earlier reddPrec work. For each target day, nearby
available stations supply precipitation and station covariates. A
binomial generalized linear model estimates wet occurrence. A regression
on `log1p` wet magnitudes estimates the positive amount. Constant or
rank-deficient local samples use explicit mean/constant fallbacks. The
fitted amount is returned only when wet probability exceeds
`wet.probability`.

Each radius cycle uses predictions from earlier cycles as additional
reference values, while original observations are never changed unless
their cell is explicitly selected by `fill.mask`. The returned standard
error is a local residual-scale diagnostic, not a complete predictive
interval.

This function deliberately does not claim bit-for-bit reproduction of
the published SC-PREC4SA production pipeline, which selected XGBoost,
added ERA5-Land virtual stations, used additional topographic covariates
and PCA, and subsequently bias-corrected and homogenized estimates.
Those predictors are not inferable from a station `zoo` object. They can
be represented by additional station columns and numeric metadata
covariates when available.

## Value

An object of class `"precipQC_rv"`, a list containing:

- `filled`: observed and filled series;

- `prediction`: RV predictions only at successfully filled cells;

- `standard.error`: local residual-scale diagnostics;

- `wet.probability`: fitted occurrence probabilities;

- `n.references`: reference counts;

- `cycle`: radius-cycle numbers;

- `unfilled`: logical cells still unresolved; and

- `settings`: method and tuning controls.

## References

Huerta, A., Serrano-Notivoli, R. and Broennimann, S. (2025). A serially
complete daily precipitation dataset for South America (SC-PREC4SA).
*Scientific Data*, 12, 1006. doi:10.1038/s41597-025-05312-1.

Serrano-Notivoli, R., de Luis, M. and Begueria, S. (2017). An R package
for daily precipitation climate series reconstruction. *Environmental
Modelling and Software*, 89, 190–195.

Serrano-Notivoli, R., de Luis, M., Saz, M. A. and Begueria, S. (2017).
Spatially based reconstruction of daily precipitation instrumental data
series. *Climate Research*, 73, 167–186.

## Author

Mauricio Zambrano-Bigiarini, <mzb.devel@gmail.com>

## See also

[`precipQC`](https://hzambran.github.io/hydroTSM/reference/precipQC.md),
[`precipQC_daily`](https://hzambran.github.io/hydroTSM/reference/precipQC_daily.md),
[`precipQC_scprec4sa`](https://hzambran.github.io/hydroTSM/reference/precipQC_scprec4sa.md)

## Examples

``` r
dates <- seq(as.Date("2020-01-01"), by="day", length.out=20)
values <- outer(seq_along(dates), seq_len(5), function(day, station)
  pmax(0, day / 10 + station / 5))
colnames(values) <- paste0("S", seq_len(5))
values[10, 1] <- NA
x <- zoo(values, dates)
meta <- data.frame(station=colnames(x), lon=seq(-71, -70.6, length.out=5),
                   lat=rep(-33, 5), elevation=seq(100, 500, by=100))

rv <- precipQC_rv(x, meta, elevation="elevation", radii=100,
                  min.neighbours=3, max.neighbours=4)
rv$filled[10, 1]
#> 2020-01-10 
#>        1.7 
rv$n.references[10, 1]
#> 2020-01-10 
#>          4 
```
