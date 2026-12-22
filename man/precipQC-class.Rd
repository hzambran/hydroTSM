%%File precipQC-class.Rd
%% Part of the hydroTSM R package, https://github.com/hzambran/hydroTSM
%% Copyright 2026 Mauricio Zambrano-Bigiarini
%% Distributed under GPL 2 or later

\name{precipQC-class}
\Rdversion{1.1}
\alias{precipQC-class}
\alias{precipQC_class}
\alias{print.precipQC}
\alias{plot.precipQC}

\title{Precipitation quality-control result}

\description{
Print and plot methods for objects returned by \code{\link{precipQC}},
\code{\link{precipQC_daily}}, and \code{\link{precipQC_subdaily}}.
}

\usage{
\method{print}{precipQC}(x, ...)

\method{plot}{precipQC}(
  x, max.stations=20L,
  col=c("#2878B5", "#D55E00", "#E69F00"), ...
)
}

\arguments{
  \item{x}{
An object of class \code{"precipQC"}.
}
  \item{max.stations}{
Maximum number of stations displayed in the missing/suspicious percentage
panel. Stations with the largest suspicious and missing fractions are shown.
}
  \item{col}{
At least three colours for accepted stations, discarded/rejected values, and
missing/review flags.
}
  \item{\dots}{
For \code{plot}, additional arguments passed to the final timeline
\code{\link[graphics]{plot}} call. Ignored by \code{print}.
}
}

\details{
The plot contains four panels: numbers of accepted and discarded stations;
missing and confirmed-suspicious percentages for the most affected stations;
flag counts by individual test; and the number of confirmed suspicious values
through time.

The \code{station.summary$suspicious.tests} column lists the point-level tests
that flagged at least one confirmed suspicious observation at each station.
When a station exceeds \code{max.suspicious}, the same names are appended to
its recommendation \code{reason}. Review-only flags are not included. These
diagnostics are also propagated to \code{accepted.metadata} and
\code{discarded.metadata}.

Daily results also contain \code{enhanced}, with SC-PREC4SA station-level
diagnostic tables. The corresponding \code{*.level} columns and
\code{enhanced.level2.tests} are copied to \code{station.summary} and station
metadata. When RV gap filling was requested, \code{gapfill} preserves every
prediction diagnostic and \code{accepted.gapfilled} contains the accepted
filled series; neither component is written to disk.

Because an unquoted hyphen is the subtraction operator in R, use
\code{?precipQC_class}, \code{?`precipQC-class`}, or
\code{help("precipQC-class")} to open this page.
}

\value{
Both methods return \code{x} invisibly. The print method writes a compact
summary to the console and the plot method draws on the active graphics
device.
}

\author{
Mauricio Zambrano-Bigiarini, \email{mzb.devel@gmail.com}
}

\seealso{
\code{\link{precipQC}}, \code{\link{precipQC_daily}},
\code{\link{precipQC_subdaily}},
\code{\link{precipQC_range}}, \code{\link{precipQC_rv}}
}

\keyword{hplot}
\keyword{ts}
