\name{prediction_result}
\alias{prediction_result}
\alias{prediction_diagnostics}
\alias{prediction_calibration}
\title{Keyed prediction records and complete-pair diagnostics}
\usage{
prediction_result(data, key, observation, actual, predicted, target, unit,
  outcome_type, evaluation, threshold = NA_real_, context = NA_character_,
  method = NA_character_, provenance = NA_character_)
prediction_diagnostics(result)
prediction_calibration(result, breaks)
}
\arguments{
\item{data}{Nonempty plain data frame with a row for each declared eligible observation.}
\item{key}{Character configuration column names with character values.}
\item{observation}{Character observation identity column, unique within configuration.}
\item{actual, predicted}{Distinct numerical column names, finite values or NA.}
\item{target, unit, context, method, provenance}{Literal declarations; binary unit must be probability.}
\item{outcome_type}{Continuous or binary, spelled lowercase. Binary actuals are 0/1 or NA and predictions are probabilities in [0,1] or NA.}
\item{evaluation}{Explicit evaluation design declaration, e.g. held-out. NA leaves content unverified. The design is not independently verified.}
\item{threshold}{Explicit binary threshold in [0,1]; continuous predictions require NA.}
\item{result}{Validated prediction-domain cp_result.}
\item{breaks}{Explicit finite increasing probability bin boundaries from 0 to 1.}
}
\description{Preserve observed outcomes and supplied predictions, their identities,
availability and evaluation declaration. Derive descriptive complete-pair metrics.}
\details{Every eligible observation must be supplied. Omitted cases cannot be detected.
Missing actuals and predictions are preserved independently; only complete pairs
contribute to performance. Continuous mean error uses predicted minus actual.
MAE, MSE and RMSE use the complete-pair denominator. Binary diagnostics include
Brier score, mean predicted probability, event proportion, confusion counts, accuracy,
sensitivity, specificity and precision. Predicted positive means probability greater
than or equal to the declared threshold. Counts are zero for empty complete-pair
sets; ratios with zero denominator are NA. Calibration bins are left closed and
right open except that the final bin includes 1; empty bins retain zero counts and
NA means. Bin summaries describe observed pairs, not a fitted calibration model.
No prediction intervals, AUC, confidence intervals, weighting, dependence adjustment,
MCSE or predictive validity is inferred. Extreme nonfinite continuous errors or
underflowed squared errors are refused. Derived tables are not separately audited
content domains. Prediction plots are not registered in CP4E.}
\value{A prediction-domain cp_result or a keyed descriptive data frame.}
\examples{
d <- data.frame(model = rep("A", 3), id = c("1", "2", "3"),
  actual = c(0, 1, NA), predicted = c(.2, .8, .5))
r <- prediction_result(d, "model", "id", "actual", "predicted",
  "Binary event", "probability", "binary", "Held-out", .5,
  "Illustration", "Model A")
audit_result(r)
prediction_diagnostics(r)
prediction_calibration(r, c(0, .5, 1))
}
