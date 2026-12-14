\name{local_surrogate}
\alias{local_surrogate}
\title{Fit and Check a Local Linear Explanation}
\description{Fit a distance-weighted linear approximation to the function
near a call and assess its predictive fidelity on separate cases.}
\usage{
local_surrogate(f, x, ..., ridge = 1e-8, width = 1, n_train = 64L,
                n_holdout = 16L, repeats = 1L)
}
\arguments{
\item{f}{Trusted repeatable function.}
\item{x}{A call which defines the center and the reference levels.}
\item{...}{Named options from \code{\link{peek}}. For replay, supply
\code{design = list(train = train, holdout = holdout)} with two disjoint
lists of complete calls.}
\item{ridge}{Nonnegative penalty on squared slopes, added to weighted mean
squared error. The intercept is unpenalized. Zero requires full rank.}
\item{width}{Positive kernel width. A distance \eqn{d} receives weight
\eqn{\exp(-d^2 / \mathrm{width}^2)}.}
\item{n_train, n_holdout}{Requested numbers of distinct local calls for
fitting and validation. Finite support and constraints can reduce coverage.}
\item{repeats}{Number of local designs to fit for stability assessment.}
}
\details{Numeric differences are centered at the call and divided by scale.
Supply a scale or a range when possible. A heuristic neighborhood uses
ten percent of the absolute input, with at least one unit for nonzero
integers. At zero provide a scale or bounds. Category changes use indicator
contrasts. Distances use root mean square across players and the maximum
within a group. Constraints restrict the sampled region.
Interpret coefficients on the encoded scale. Predictions for indicators
can leave the unit interval. The local fit does not allocate a baseline
difference.}
\value{A \code{blackboxpeek} result with a \code{local_surrogate} term table
and fit diagnostics in \code{methods$lime}. Inspect rank, coverage, effective
sample size, held-out root mean squared error and R-squared. A constant test
response has undefined R-squared. Without independent test cases the
fit has no validated accuracy.}
\references{Ribeiro, Singh and Guestrin (2016), \emph{Why Should I Trust You?}
\doi{10.1145/2939672.2939778}.}
\examples{
fare <- function(km, zone) 5 + 3*km + 7*(zone == "B")
space <- list(km = list(min = 0, max = 4, scale = 2),
              zone = list(levels = c("A", "B")))
fit <- local_surrogate(fare, list(km = 2, zone = "A"),
                       domain = space, ridge = 0, seed = 7L)
as_table(fit, "local_surrogate")
fit$methods$lime
}
