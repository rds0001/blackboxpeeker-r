\name{peek}
\alias{peek}
\alias{inspect_inputs}
\alias{blackboxpeeker-package}
\title{Explain a Function Call or Inspect Its Inputs}
\description{
Inspect the arguments of a trusted function, or evaluate it repeatedly to
explain one or more outputs. A fitted model is unnecessary.
}
\usage{
peek(f, x, reference = NULL, ..., method = "auto")

inspect_inputs(f, x, ...)
}
\arguments{
\item{f}{A trusted, repeatable function. It must leave its inputs and
external state unchanged. Calls are made in the current R session.}
\item{x}{One call, normally a named list of arguments. Use an unnamed list
for positional binding or a single object in single mode.}
\item{reference}{One comparison call in the same form as \code{x}.
Use either this or \code{background}.}
\item{...}{Named options described below. For inspection, supply only
input options. For evaluation, method options are also described in
\code{\link{shapley}}, \code{\link{local_surrogate}} and \code{\link{profile}}.}
\item{method}{One of \code{"auto"}, \code{"shapley"}, \code{"lime"},
\code{"both"} or \code{"profile"}. Automatic selection uses Shapley values
with a reference or background and a local model otherwise. Both methods
share the evaluation budget when requested together.}
}
\section{Input options}{
\describe{
\item{\code{call_mode}}{Use \code{"auto"} for straightforward calls.
Select \code{"named"}, \code{"positional"} or \code{"single"} explicitly
to resolve ambiguity. Omitted arguments keep their function defaults.}
\item{\code{features}}{Named list mapping feature identifiers to paths.
Use a list of names or zero-based indices per path. Use row then column
for a matrix, column then row for a data frame. R subscripts within the
function itself remain one-based. Unselected fields come from \code{x}.}
\item{\code{adapter}}{For custom structures supply a list of functions
\code{get(obj, path)} and \code{set(obj, path, value)} returning a selected
value and an updated copy, respectively. The adapter must map distinct
feature paths to disjoint fields.}
\item{\code{fixed}, \code{groups}}{Character vector of fixed identifiers
and named list of disjoint sets of identifiers. Group members move together.}
\item{\code{reference}, \code{background}, \code{weights}}{Compare against
one call or a list of complete calls. For named scalar arguments a background
data frame has one call per row. Optional nonnegative finite background
weights must have positive sum. Duplicates retain their mass.}
\item{\code{domain}}{Named list of feature specifications. Set inclusive
\code{min}, \code{max}, allowed \code{values} or \code{levels},
\code{ordered}, positive \code{scale}, \code{step}, \code{units},
\code{fixed} or \code{group} as appropriate. Types include
\code{"continuous"}, \code{"integer"}, \code{"boolean"}, \code{"nominal"},
\code{"ordinal"} and \code{"discrete_numeric"}. Preserve native types,
including integer literals and ordered factor levels. For Date use days,
for POSIXct use seconds and a declared time zone, and for difftime use its
native units. Declare the step before varying temporal inputs. Missing
values are never imputed. An isolated string supplies no new categories.}
\item{\code{constraint}}{Function of the reconstructed call returning one
non-missing logical value. A forbidden hybrid blocks the Shapley analysis.
Use a compatible reference or group related fields.}
}
}
\section{Evaluation options}{
\describe{
\item{\code{target}}{Select a field name, several field names, a class label
for a character result, or a deterministic function of the raw result.
Logical and class indicators are on a zero-one scale. The selected keys,
types and shape must remain stable.}
\item{\code{budget}, \code{time_limit}}{Maximum number of evaluated cases
(default 1024), including failed evaluations and repeat checks. Optional
elapsed time limit in seconds, checked between calls. It cannot interrupt
a running function.}
\item{\code{repeat_check}, \code{tolerance}}{By default, evaluate the
original twice with numeric tolerance zero. This can detect differences
at this input but cannot prove determinism.}
\item{\code{cache}, \code{batch}}{Reuse eligible calls within this run by
default. For explicit batched evaluation supply a function taking a list
of calls and returning one raw result per call in order, as a list.
Rows count individually. All selected outputs share the same evaluations.}
\item{\code{seed}, \code{design}}{Local sampling seed (default zero) or a
list of explicit permutations or training and holdout calls. Share actual
designs to reproduce comparisons across implementations.}
}
}
\value{
A \code{blackboxpeek} object. Inspection constructs the input schema
without calling \code{f}. Evaluation also returns selected values, method
tables, diagnostics, assumptions, limits, design and evaluation statistics.
Check \code{status} before using a table. See \code{\link{as_table}}.
}
\seealso{\code{\link{what_if}}, \code{\link{importance}}.
Run the extended examples with
\code{source(system.file("examples", "guide.R", package = "blackboxpeeker"))}.}
\examples{
cost <- function(qty, delivery) {
  100 + 2 * qty + if (delivery == "express") 10 else 0
}
x <- list(qty = 20L, delivery = "express")
ref <- list(qty = 10L, delivery = "standard")
inspect_inputs(cost, x, reference = ref)$input_schema
r <- peek(cost, x = x, reference = ref)
print(r)
# Baseline 120, output 150, quantity +20, delivery +10.
stopifnot(r$status == "OK", sum(as_table(r)$value) == 30)

# Sample near x without inventing a baseline.
local <- peek(function(x) x*x, list(x = 3.0))
local$methods$lime

# The function uses ordinary R indexing. Feature paths start at zero.
portfolio <- list(loan = list(amount = 100), rates = matrix(c(1, 2), 1))
old <- list(loan = list(amount = 60), rates = matrix(c(1, 1), 1))
read_cost <- function(record) record$loan$amount * record$rates[1, 2]
peek(read_cost, portfolio, old, call_mode = "single",
     features = list(amount = list("loan", "amount"), rate = list("rates", 0L, 1L)))

# One evaluation series, two selected targets.
bill <- function(a) list(total = 2*a, accepted = a >= 2)
peek(bill, list(a = 2), list(a = 1), target = c("total", "accepted"))
}
