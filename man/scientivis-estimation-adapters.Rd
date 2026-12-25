\name{estimation_from_table}
\alias{estimation_from_table}
\alias{estimation_from_lm}
\title{Adapt declared interval tables and ordinary linear-model coefficients}
\usage{
estimation_from_table(data, target, uncertainty, level,
  unit = NA_character_, context = NA_character_, method = NA_character_,
  interval_method = NA_character_, scope = NA_character_,
  provenance = NA_character_, key = "term", estimate = "estimate",
  lower = "conf.low", upper = "conf.high")

estimation_from_lm(object, level, target, unit = NA_character_,
  context = NA_character_, provenance = NA_character_, terms = NULL)
}
\arguments{
\item{data}{Nonempty plain data frame. For other table classes, explicitly
convert to a plain data frame first. Key columns must contain character
identities. Only the declared key and three numeric roles are imported.}
\item{target}{Declared statistical target common to the selected records.}
\item{uncertainty}{Interval type: confidence_interval, credible_interval,
prediction_interval, or NA_character_ when unknown.}
\item{level}{Explicit interval level between zero and one; NA_real_ is permitted
for a supplied table, not for the linear-model adapter.}
\item{unit, context, method, interval_method, scope, provenance}{Declarations
as in \code{estimation_result()}. Scope is pointwise or simultaneous, or
NA_character_. Metadata must apply to every imported record.}
\item{key}{Character vector of key column names.}
\item{estimate, lower, upper}{Names of the three numeric source columns.}
\item{object}{A plain univariate unweighted, no-offset \code{lm} fit with retained
QR decomposition and positive residual degrees of freedom.}
\item{terms}{NULL for every coefficient (including aliases), or a nonempty
unique character vector of existing coefficient names.}
}
\value{An ordinary \code{cp_result} in the existing estimation domain.}
\description{Imports supplied interval endpoints without recomputing or
transforming them, or obtains classical two-sided pointwise coefficient
intervals from the existing \code{stats::confint()} method for \code{lm}.}
\details{No confidence level, interval type, scope or construction is inferred
from table column names. Missing estimates and endpoints remain missing;
extra columns such as standard errors and p-values are not part of this
adapter's result. The caller is responsible for explicit common target, unit
and context declarations; split records into separate results if those differ.
The linear-model adapter does not refit the model, does not infer units, and
does not validate classical model assumptions. Aliased coefficients are
retained as missing rather than silently discarded. Missing numerical or
metadata obligations yield an UNVERIFIED content audit. Unsupported model
classes, weights, offsets and nonpositive residual degrees of freedom are
refused. These adapters do not qualify statistical inference or artifact
visibility.}
\seealso{\code{estimation_result()}, \code{audit_result()},
\code{scientific_plot()}, \code{stats::confint()}}
\examples{
d <- data.frame(term = c("A", "B"), estimate = c(2, 3),
                conf.low = c(1, 2), conf.high = c(3, 4))
r <- estimation_from_table(d, "Illustrative effect", "confidence_interval",
  0.95, unit = "units", context = "Synthetic", method = "Example",
  interval_method = "Wald", scope = "pointwise")
audit_result(r)
fit <- stats::lm(mpg ~ wt, data = mtcars)
r2 <- estimation_from_lm(fit, 0.95, "Weight coefficient", unit = "mpg/1000 lb",
  context = "mtcars illustration", terms = "wt")
audit_result(r2)
}
