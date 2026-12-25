\name{scientivis-core}
\alias{estimation_result}
\alias{simulation_result}
\alias{semantic_contract}
\alias{audit_result}
\alias{compare_results}
\title{Construct and compare declared statistical content}
\description{Development interfaces for registered fixed content contracts. These functions do not verify figures or the statistical validity of the supplied results.}
\usage{
estimation_result(data, key, estimate, lower, upper, target,
  uncertainty, level = NA_real_, unit = NA_character_,
  context = NA_character_, method = NA_character_,
  interval_method = NA_character_, scope = NA_character_,
  provenance = NA_character_)
simulation_result(data, key, eligible, observed, events, rate,
  denominator, target, context = NA_character_,
  method = NA_character_, provenance = NA_character_)
semantic_contract(domain, version = "1.0")
audit_result(result, contract = NULL)
compare_results(result_a, result_b, contract = NULL)
}
\arguments{
\item{data}{Nonempty plain data frame. Numerical roles use distinct column names.}
\item{key}{Character vector of column names identifying unordered records uniquely. Key values are nonempty character strings.}
\item{estimate,lower,upper}{Column names for estimates and interval endpoints.}
\item{target}{Declared target identifier or definition.}
\item{uncertainty}{Confidence, credible or prediction interval, spelled as confidence_interval, credible_interval or prediction_interval.}
\item{level}{Nominal level in (0,1), or unknown.}
\item{unit,context,method,interval_method}{Declared unit, context, method and interval construction. Unknown is NA_character_.}
\item{scope}{Pointwise or simultaneous (lowercase), or unknown.}
\item{provenance}{Optional operational source note, not part of content equivalence.}
\item{eligible,observed,events,rate}{Column names for eligible counts, observed counts, positive observed events and reported rate.}
\item{denominator}{Observed or eligible, spelled lowercase. Eligible means observed events per eligible replication, not imputed missing outcomes.}
\item{domain}{Estimation, simulation, hypothesis, continuous_simulation, prediction, model_comparison, computation or reference_comparison or scientific_data or distribution or relationship or comparison, spelled lowercase.}
\item{version}{Contract version. Only 1.0 is supported by audits.}
\item{result,result_a,result_b}{Structured result objects.}
\item{contract}{A fixed content contract, or NULL to use the first result's domain.}
}
\details{All semantic declarations in the selected domain are required for a content PASS. Missing required declarations remain unverified. Numeric comparison is equality of stored binary64 values; the binary-rate contract requires the same stored quotient as counts divided by the declared denominator, not a rounded report. A zero denominator requires an NA rate, interpreted as undefined, not zero. Inputs outside this restricted schema raise validation errors. No conversion between units, semantic hashing, or ordered trajectories is implemented by these content functions. See \code{hypothesis_result} for the hypothesis domain and \code{scientific_plot} for the separate restricted plotting interfaces.}
\value{Constructors return S3 cp_result or cp_contract lists. Audit functions return a cp_audit list containing scope, overall status, contract, checks and limitations.}
\examples{
d <- data.frame(id = "A", value = 2, lo = 1, hi = 3)
r <- estimation_result(d, "id", "value", "lo", "hi", "effect",
    "confidence_interval", .95, "units", "population A",
    "method A", "Wald", "pointwise")
audit_result(r)
compare_results(r, r)
}
