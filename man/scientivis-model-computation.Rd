\name{model_comparison_result}
\alias{model_comparison_result}
\alias{model_comparison_diagnostics}
\alias{computation_result}
\alias{computation_diagnostics}
\title{Declared model comparison and computational evidence}
\usage{
model_comparison_result(data, key, log_likelihood, parameters, sample_size,
  target, data_id, likelihood_convention, sample_size_definition,
  likelihood_status, comparability, context = NA_character_,
  method = NA_character_, provenance = NA_character_)
model_comparison_diagnostics(result, reference = NULL)
computation_result(data, key, runtime, iterations, numerical_error, tolerance,
  time_budget, convergence, failure_category, target, time_unit,
  convergence_criterion, error_measure, error_reference, environment, workload,
  context = NA_character_, method = NA_character_, provenance = NA_character_)
computation_diagnostics(result)
}
\arguments{
\item{data}{Nonempty plain data frame.}
\item{key}{Unique character record identity column names.}
\item{log_likelihood, parameters, sample_size}{Distinct numeric column names for reported log likelihood, nonnegative parameter count, and positive sample size. NA values are retained. Counts must be exact integers.}
\item{target, context, method, provenance}{Literal declarations.}
\item{data_id, likelihood_convention, sample_size_definition}{Literal declarations shared by all represented model records; do not combine heterogeneous groups into one result.}
\item{likelihood_status}{Either reported_maximum or evaluated. Only the former enables conventional AIC and BIC. This is a declaration, not a proof of maximization.}
\item{comparability}{One of declared_comparable, not_comparable, unknown.}
\item{reference}{NULL or a named character vector giving exactly one reference record's key fields. Reference differences require declared comparable maxima, known declarations and equal known sample sizes.}
\item{result}{A validated cp_result of the relevant domain.}
\item{runtime, iterations, numerical_error, tolerance, time_budget}{Distinct numeric column names. Nonnegative values or NA; iterations are exact integer counts. Error and tolerance must share the declared error measure; runtime and time budget share time_unit.}
\item{convergence, failure_category}{Distinct character column names. Status is converged, not_converged, failed, or NA. Failure category is literal text, none, or NA.}
\item{time_unit}{Seconds, milliseconds, minutes or hours, lowercase. No automatic conversion.}
\item{convergence_criterion, error_measure, error_reference, environment, workload}{Literal declarations shared by all records. Environment and workload should identify relevant software, hardware and computational task.}
}
\description{Import model-fit and computational records without fitting or certifying a model.}
\details{AIC is minus twice the reported maximized log likelihood plus twice the
parameter count. BIC uses parameter count times log(sample size) as penalty.
Reference differences subtract the selected reference criterion, not the automatic
minimum. Missing ingredients remain unavailable; incompatible reference comparisons
are refused. No likelihood comparability, maximum attainment, model adequacy or
correctness of parameter counts is established by these formulas.
Computational screens compare a supplied nonnegative error with its supplied tolerance,
and supplied runtime with its budget, using less than or equal to as the meeting rule.
Missing ingredients yield UNVERIFIED. An exceeded screen is not a failure of content
preservation; reported convergence and numerical screens are independent.
No speedup, global optimality, resource certification, or independent error verification
is implied. Derived tables are not separately audited content domains. Dedicated plots
are deferred to CP5.}
\value{A cp_result or a keyed diagnostic data frame.}
\examples{
d <- data.frame(model=c("A","B"),ll=c(-104,-97),k=c(3,5),n=c(100,100))
r <- model_comparison_result(d,"model","ll","k","n","Model selection",
  "Data 1","Full ML with common constants","Independent observations",
  "reported_maximum","declared_comparable","Illustration","ML")
audit_result(r)
model_comparison_diagnostics(r,c(model="B"))
}
