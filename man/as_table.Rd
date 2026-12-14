\name{as_table}
\alias{as_table}
\alias{as_record}
\alias{print.blackboxpeek}
\alias{summary.blackboxpeek}
\alias{plot.blackboxpeek}
\title{Read, Export and Plot an Explanation}
\description{
Read diagnostic information before interpreting estimates. View results as
data frames, a plain record, a text summary or a plot for one output.
}
\usage{
as_table(result, table = "attributions")

as_record(result)

\method{print}{blackboxpeek}(x, ...)

\method{summary}{blackboxpeek}(object, ...)

\method{plot}{blackboxpeek}(x, table = "attributions", target = NULL, ...)
}
\arguments{
\item{result, x, object}{A \code{blackboxpeek} result from \code{\link{peek}}
or another analysis.}
\item{table}{One of \code{"attributions"}, \code{"local_surrogate"},
\code{"scenarios"}, \code{"profiles"}, \code{"jumps"}, \code{"sensitivity"},
\code{"interactions"} or \code{"importance"}. Plot either attributions or
a response profile.}
\item{target}{Output identifier to plot. Specify one for multiple outputs.}
\item{...}{Additional arguments to the corresponding S3 generic.}
}
\details{
The result includes input and output schemas, target identifiers, original
values, reference type, method diagnostics, assumptions, limits, evaluation
statistics, design and metadata. A status of \code{OK} denotes completion.
\code{PARTIAL} marks usable results with incomplete coverage. \code{ERROR}
indicates a failed analysis. An inapplicable quantity may have method or
row status \code{NOT_APPLICABLE}. Inspect \code{diagnostics} for remedies.
A missing standard error is expected for exact contributions and for
supplied permutation orders. Contributions use the reference scale.
Local coefficients and direct responses answer different questions.
}
\value{
\code{as_table} returns a data frame. \code{as_record} returns a plain list
for supported JSON-compatible data, without writing files. \code{summary}
returns a character description and \code{print} returns the result invisibly.
\code{plot} draws on the current graphics device for its side effect.
}
\examples{
r <- peek(function(a) 2*a, list(a = 2), list(a = 1))
print(r)
cat(summary(r))
as_table(r)
as_record(r)$status
plot(r)
p <- blackboxpeeker::profile(function(a) 2*a, list(a = 2), "a", c(1, 2, 3))
plot(p, "profiles")
}
