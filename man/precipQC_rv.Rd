%%File precipQC_rv.Rd
%% Part of the hydroTSM R package, https://github.com/hzambran/hydroTSM
%% Copyright 2026 Mauricio Zambrano-Bigiarini
%% Distributed under GPL 2 or later

\name{precipQC_rv}
\Rdversion{1.1}
\alias{precipQC_rv}

\title{Gap-fill daily precipitation with local reference values}

\description{
Fills selected daily precipitation gaps with local reference values (RVs)
estimated independently for each target day and location. Observed values are
preserved and all predictions, uncertainties, reference counts, and filling
cycles are returned without writing files.
}

\usage{
precipQC_rv(
  x, metadata, station.id="station", coords=c("lon", "lat"),
  elevation=NULL, covariates=NULL, radii=c(175, 275, 650),
  min.neighbours=8L, max.neighbours=16L, wet.threshold=0.1,
  wet.probability=0.5, fill.mask=NULL, ncores=1L,
  parallel.type=c("socket", "fork", "serial"), cluster.nodes=NULL
)
}

\arguments{
  \item{x}{
A numeric daily \code{zoo} object with one uniquely named station per column.
}
  \item{metadata}{
A data.frame with one row per station and the selected identifier, longitude,
latitude, and optional predictor fields.
}
  \item{station.id}{
Name of the metadata field containing \code{colnames(x)}.
}
  \item{coords}{
Names of longitude and latitude metadata fields in decimal degrees.
}
  \item{elevation}{
\code{NULL}, or the name of an optional numeric elevation field in metres.
}
  \item{covariates}{
\code{NULL} to use longitude, latitude, and the selected elevation field, or
a character vector selecting numeric metadata fields used in both local
models. A station with an incomplete selected covariate is left unfilled and
is not used as a reference.
}
  \item{radii}{
Positive target--reference search radii in km, applied sequentially. The
defaults reproduce the three SC-PREC4SA cycles.
}
  \item{min.neighbours, max.neighbours}{
Minimum and maximum reference observations used for a target day. The nearest
available references are retained.
}
  \item{wet.threshold}{
Depth in mm/day separating dry and wet reference observations.
}
  \item{wet.probability}{
Occurrence probability above which the predicted positive magnitude is used;
otherwise the RV is zero.
}
  \item{fill.mask}{
\code{NULL} to fill missing cells, or a non-missing logical matrix or
\code{zoo} object with the same dimensions as \code{x}. \code{TRUE} cells
are eligible for replacement. In normal standalone use those cells should be
missing; the main QC workflow also uses this mechanism for confirmed rejected
observations after first setting them aside.
}
  \item{ncores}{
Positive integer giving the total requested worker processes. Work is split by
target stations within each radius cycle.
}
  \item{parallel.type}{
\code{"socket"}, \code{"fork"}, or \code{"serial"}. See
\code{\link{precipQC_daily}}.
}
  \item{cluster.nodes}{
\code{NULL} for local socket workers, or PSOCK host names. This selects worker
locations; \code{ncores} selects their total count.
}
}

\details{
The method is a dependency-light interpretation of the RV concept used by
SC-PREC4SA and the earlier \pkg{reddPrec} work. For each target day, nearby
available stations supply precipitation and station covariates. A binomial
generalized linear model estimates wet occurrence. A regression on
\code{log1p} wet magnitudes estimates the positive amount. Constant or
rank-deficient local samples use explicit mean/constant fallbacks. The fitted
amount is returned only when wet probability exceeds
\code{wet.probability}.

Each radius cycle uses predictions from earlier cycles as additional reference
values, while original observations are never changed unless their cell is
explicitly selected by \code{fill.mask}. The returned standard error is a
local residual-scale diagnostic, not a complete predictive interval.

This function deliberately does not claim bit-for-bit reproduction of the
published SC-PREC4SA production pipeline, which selected XGBoost, added
ERA5-Land virtual stations, used additional topographic covariates and PCA,
and subsequently bias-corrected and homogenized estimates. Those predictors
are not inferable from a station \code{zoo} object. They can be represented by
additional station columns and numeric metadata covariates when available.
}

\value{
An object of class \code{"precipQC_rv"}, a list containing:
\itemize{
  \item \code{filled}: observed and filled series;
  \item \code{prediction}: RV predictions only at successfully filled cells;
  \item \code{standard.error}: local residual-scale diagnostics;
  \item \code{wet.probability}: fitted occurrence probabilities;
  \item \code{n.references}: reference counts;
  \item \code{cycle}: radius-cycle numbers;
  \item \code{unfilled}: logical cells still unresolved; and
  \item \code{settings}: method and tuning controls.
}
}

\references{
Huerta, A., Serrano-Notivoli, R. and Broennimann, S. (2025). A serially
complete daily precipitation dataset for South America (SC-PREC4SA).
\emph{Scientific Data}, 12, 1006. doi:10.1038/s41597-025-05312-1.

Serrano-Notivoli, R., de Luis, M. and Begueria, S. (2017). An R package for
daily precipitation climate series reconstruction. \emph{Environmental
Modelling and Software}, 89, 190--195.

Serrano-Notivoli, R., de Luis, M., Saz, M. A. and Begueria, S. (2017).
Spatially based reconstruction of daily precipitation instrumental data
series. \emph{Climate Research}, 73, 167--186.
}

\author{
Mauricio Zambrano-Bigiarini, \email{mzb.devel@gmail.com}
}

\seealso{
\code{\link{precipQC}}, \code{\link{precipQC_daily}},
\code{\link{precipQC_scprec4sa}}
}

\examples{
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
rv$n.references[10, 1]
}

\keyword{ts}
\keyword{manip}
