\name{profile}
\alias{profile}
\alias{what_if}
\alias{interactions}
\alias{sensitivity}
\title{Compare Scenarios, Profiles, Slopes and Joint Changes}
\description{
Evaluate explicit changes with other inputs held at their original values.
Use direct comparisons to check how the function responds at specific points.
}
\usage{
what_if(f, x, changes, ..., goal = NULL)

profile(f, x, feature, grid = NULL, ..., threshold_delta = NULL)

sensitivity(f, x, feature, h = NULL, ...)

interactions(f, x, alternatives, ...)
}
\arguments{
\item{f}{Trusted repeatable function.}
\item{x}{Original call, normally a named list. The value here is the
comparison point for each scenario.}
\item{changes}{List of named lists of replacement values keyed by feature
identifiers. Supply a complete alternative state for an atomic group.}
\item{...}{Named options from \code{\link{peek}}, including \code{domain},
\code{constraint}, \code{target} and \code{budget}.}
\item{goal}{Optional predicate on a selected scalar output. Use the resulting
match flag to filter the supplied candidates.}
\item{feature}{One feature or group identifier.}
\item{grid}{Values or group states to examine. If omitted, use available
domain information. The original state is included.}
\item{threshold_delta}{Optional positive threshold on adjacent absolute
output differences for a numeric grid.}
\item{h}{Positive difference step for a continuous input. For discrete
inputs use finite contrasts instead.}
\item{alternatives}{Named list of two alternative values for distinct
players. All four combinations must be admissible.}
}
\details{
Profiles describe tested points. A jump bracket localizes an observed
difference between neighbors and cannot prove a discontinuity. A goal
selects among supplied cases only. The slope uses a central difference
or a one-sided difference at a boundary. Elasticity multiplies this slope
by the input divided by the original output, when both are nonzero and
their scales make ratios meaningful. The joint contrast is the output
after both changes minus the two singly changed outputs plus the original
output. Its interpretation depends on the chosen pair of changes.
}
\value{A \code{blackboxpeek} object with the corresponding \code{scenarios},
\code{profiles} and \code{jumps}, \code{sensitivity}, or \code{interactions}
table. Check row statuses and diagnostics for excluded or invalid calls.
Candidate indices start at zero.}
\examples{
square <- function(a) a*a
x <- list(a = 2)
w <- what_if(square, x, list(list(a = 1), list(a = 3)),
             goal = function(y) y < 5)
as_table(w, "scenarios")
p <- blackboxpeeker::profile(square, x, "a", c(1, 2, 3), threshold_delta = 4)
as_table(p, "jumps")
s <- sensitivity(square, x, "a", h = 0.5)
as_table(s, "sensitivity")
i <- interactions(function(a, b) a*b, list(a = 0, b = 0), list(a = 2, b = 3))
stopifnot(as_table(i, "interactions")$value == 6)
}
