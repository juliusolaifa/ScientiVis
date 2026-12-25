\name{continuous_simulation_result}
\alias{continuous_simulation_result}
\alias{continuous_simulation_diagnostics}
\title{Continuous simulation errors and observed-case diagnostics}
\usage{
continuous_simulation_result(data, key, replication, estimate, truth,
  target, unit, context = NA_character_, method = NA_character_,
  provenance = NA_character_, sampling = "none")
continuous_simulation_diagnostics(result)
}
\arguments{
\item{data}{Nonempty plain data frame, one row per eligible replication.}
\item{key}{Character configuration column names, with character values.}
\item{replication}{Character replication identity column name, unique within configuration.}
\item{estimate, truth}{Distinct numerical column names. Truth must be finite
and known on every row; estimates can be finite or NA.}
\item{target, unit, context, method, provenance}{Literal declarations of
scientific target, units, context, estimation method and optional provenance.}
\item{sampling}{\code{"none"} or \code{"iid_observed_errors"}. The latter
explicitly declares IID observed errors within each configuration, conditional
on the observed count, with sufficient finite moments for the requested MCSEs.}
\item{result}{A validated continuous simulation cp_result.}
}
\description{Preserve original keyed estimates, true values, signed errors
and availability in the shared content representation. Derive transparent
observed-case summaries without imputation.}
\details{Every eligible replication must be supplied. Completely omitted
replications or configurations cannot be detected. Truth may vary within a
configuration. The reported empirical variance and SD are those of errors,
not necessarily of estimates when truth varies. Availability is not necessarily
computational success. Missing estimates leave the content audit UNVERIFIED;
changing a declared availability indicator changes represented content.

For m observed errors, bias is their mean, MSE is the mean squared error,
RMSE its square root, MAE the mean absolute error, and error variance uses
m-1 in the denominator. The variance component is (m-1)/m times the sample
variance, zero for m=1. The decomposition residual is MSE minus squared bias
minus this component, subject to floating-point rounding. For m=0 all error
summaries are undefined. Sample variance and SD need m>=2.

With the IID declaration and m>=2, the MCSEs of bias, MSE and MAE are the
sample SDs of errors, squared errors and absolute errors divided by sqrt(m).
The approximate delta-method RMSE MCSE is MCSE(MSE)/(2 RMSE) for positive
RMSE only. A zero plug-in MCSE need not imply certainty. No MCSE of sample
variance or SD is provided. The summaries are conditional on available
estimates, not full-population or missing-outcome inference. No confidence
interval, paired-method MCSE, weighting or dependence adjustment is inferred.
Extreme errors with nonfinite or underflowed squared errors, or nonfinite
summary arithmetic, are refused. Ordinary binary64 rounding remains.

The diagnostic table is a derived companion, not an independently audited
summary result. The existing content audit and comparison validate and compare
the replication records and declarations, not scientific validity. Dedicated
plots are not registered in CP4D.}
\value{A continuous_simulation-domain cp_result, or a keyed data frame with
eligible and observed counts, missingness, availability, truth range, error
summaries, decomposition and optional MCSEs.}
\examples{
d <- data.frame(method = rep("A", 3), id = c("1", "2", "3"),
  estimate = c(1, 2, NA), truth = c(0, 0, 0))
r <- continuous_simulation_result(d, "method", "id", "estimate", "truth",
  "Parameter", "units", "Synthetic study", "Method A",
  sampling = "iid_observed_errors")
audit_result(r)
continuous_simulation_diagnostics(r)
}
