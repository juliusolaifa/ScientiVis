\name{hypothesis_result}
\alias{hypothesis_result}
\alias{hypothesis_from_table}
\title{Import declared hypothesis-test results}
\description{Construct a hypothesis-domain cp_result from explicitly identified test records. This content adapter does not calculate p-values, fit models or validate calibration, multiplicity control or statistical inference.}
\usage{
hypothesis_result(data, key, statistic, p_raw, null_hypothesis,
  alternative, target, statistic_name, calibration, alpha, adjustment,
  decision_basis, p_adjusted = NULL, family = NA_character_,
  family_size = NA_real_, context = NA_character_,
  method = NA_character_, provenance = NA_character_)
hypothesis_from_table(data, target, statistic_name, calibration,
  alpha, adjustment, decision_basis, family = NA_character_,
  family_size = NA_real_, context = NA_character_, method = NA_character_,
  provenance = NA_character_, key = "hypothesis_id", statistic = "statistic",
  p_raw = "p.value", null_hypothesis = "null_hypothesis",
  alternative = "alternative", p_adjusted = NULL)
}
\arguments{
\item{data}{Nonempty plain data frame. Extra unbound columns are not imported.}
\item{key}{Unique character record identity column names; composite keys are allowed.}
\item{statistic,p_raw,p_adjusted}{Distinct column names for the reported finite statistic and raw and adjusted probabilities in [0,1], or NA. NULL adjusted binding means unavailable or inapplicable. Reported zero is stored as zero, not interpreted as proof of exact zero tail probability.}
\item{null_hypothesis,alternative}{Distinct plain character column names with explicit per-record hypothesis statements. NA is unknown.}
\item{target,statistic_name,calibration,context,method}{Common scientific declarations, or NA_character_. Calibration is literal descriptive text, not an executable distribution. Split incompatible declarations into separate results.}
\item{alpha}{Significance threshold strictly between 0 and 1 or NA_real_.}
\item{adjustment}{Nonempty literal adjustment name, with reserved lowercase none for unadjusted tests. No adjustment is computed.}
\item{decision_basis}{Explicit raw or adjusted probability for the deterministic rejection rule.}
\item{family}{Adjustment-family identity, or NA_character_ if unknown. Must be NA for adjustment none.}
\item{family_size}{Total declared family size (including unrepresented hypotheses), positive exact integer or NA_real_. Must be NA for adjustment none; otherwise cannot be smaller than the represented record count.}
\item{provenance}{Optional source note, excluded from content equivalence.}
}
\details{The constructor stores the reported quantities unchanged after standard numeric normalization. Decisions are derived, not imported: reject if the selected reported p-value is less than or equal to alpha, otherwise do_not_reject. Missing p-values or alpha give NA decisions. No randomized, strict-inequality, critical-region or other alternative decision rules are implemented. No p-value clipping, log transformation, adjustment recalculation or inference about calibration is performed. An unadjusted result requires raw decisions, no adjustment-family information and no nonmissing adjusted probabilities. For adjusted results, unknown family identity or size or missing raw/adjusted probabilities leaves the content audit UNVERIFIED. For either mode unknown required declarations, hypothesis text or statistics also leave it UNVERIFIED. The common internal uncertainty slot holds the test descriptor in this domain. The existing audit_result and compare_results interfaces support this domain; comparison is exact stored-value and literal metadata comparison. PASS means declared content is present and structurally consistent, not that the declared test is valid or the p-values are correct. A subset can retain the declared original family and adjustment but no claim is made that its source membership is verified. The p_value template displays the selected decision basis and the declared alpha threshold, not recalculated probabilities. The complete hypothesis statements and unused probability column are retained in the source result rather than drawn.}
\value{A cp_result object with domain hypothesis and per-record reported quantities and derived decisions.}
\examples{
d <- data.frame(hypothesis_id = c("A", "B"), statistic = c(5, 1),
    p.value = c(.025, .4), null_hypothesis = c("A = 0", "B = 0"),
    alternative = c("A != 0", "B != 0"))
r <- hypothesis_from_table(d, "Effects", "Test statistic",
    "Externally supplied calibration", .05, "none", "raw",
    context = "Illustration", method = "External test")
audit_result(r)
}
