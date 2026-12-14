\name{shapley}
\alias{shapley}
\alias{importance}
\title{Attribute a Difference and Aggregate Absolute Contributions}
\description{Decompose the difference between a function value and an
explicit baseline into contributions from individual inputs or disjoint
groups. Summarize magnitude over specified calls with \code{importance}.}
\usage{
shapley(f, x, reference = NULL, ..., mode = "auto", n_permutations = 32L)

importance(f, cases, reference = NULL, ..., target_weights = NULL)
}
\arguments{
\item{f}{Trusted repeatable function.}
\item{x}{One call, usually a named list.}
\item{reference}{A complete comparison call. Otherwise supply a background.}
\item{...}{Named options from \code{\link{peek}}, including \code{background},
\code{weights}, \code{groups}, \code{target}, \code{budget} and \code{design}.}
\item{mode}{Use \code{"exact"} to enumerate all subsets, \code{"permutation"}
to average incremental effects along complete orders, or \code{"auto"} to
enumerate at most eight players if the budget permits.}
\item{n_permutations}{Requested number of complete random orders.
For replay use \code{design = list(permutations = list(...))} with a
character vector of all player identifiers per order. Use at least two.}
\item{cases}{List of target calls sharing the same reference convention.}
\item{target_weights}{Nonnegative finite weights with positive sum across
target calls. Defaults to equal weights.}
}
\details{
Each coalition keeps its inputs from the target call and takes the remaining
inputs together from one comparison call. The background game averages
these outputs with normalized weights. Combining fields may break
dependencies. This is a marginal comparison. A forbidden combination
invalidates the explanation. The additivity residual is the original output
minus the baseline and all contributions. Even a zero residual can occur
with sampled orders. Standard errors apply only to independent random
orders. Mean absolute contributions describe only the supplied cases.
}
\value{A \code{blackboxpeek} object. Use \code{\link{as_table}} for signed
\code{attributions} or the \code{importance} table for mean absolute effects
by feature and target. Inspect coverage when any call failed.}
\references{Lundberg and Lee (2017), \emph{A Unified Approach to Interpreting
Model Predictions}. \doi{10.48550/arXiv.1705.07874}.}
\examples{
product <- function(a, b) a*b
x <- list(a = 2, b = 3)
ref <- list(a = 0, b = 0)
orders <- list(c("a", "b"), c("b", "a"))
p <- shapley(product, x, ref, mode = "permutation",
             design = list(permutations = orders))
stopifnot(all(as_table(p)$value == 3))

cases <- list(list(a = 2, b = 1), list(a = 4, b = 3))
s <- importance(function(a, b) a - 2*b, cases, ref, target_weights = c(1, 3))
as_table(s, "importance")
}
