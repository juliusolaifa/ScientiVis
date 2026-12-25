\name{simulation_from_counts}
\alias{simulation_from_counts}
\alias{simulation_from_replications}
\alias{simulation_diagnostics}
\title{Adapt binary simulation outcomes and compute transparent diagnostics}
\usage{
simulation_from_counts(data, key, denominator, target,
  context = NA_character_, method = NA_character_,
  provenance = NA_character_, eligible = "eligible",
  observed = "observed", events = "events")
simulation_from_replications(data, key, replication, outcome,
  denominator, target, context = NA_character_, method = NA_character_,
  provenance = NA_character_)
simulation_diagnostics(result, sampling = "none")
}
\arguments{
\item{data}{Nonempty plain data frame. Each count row describes one unique
configuration; each replication row describes one eligible attempt.}
\item{key}{Nonempty character vector of configuration key column names;
all identity values must be character.}
\item{denominator}{Observed or eligible, specified as \code{"observed"} or
\code{"eligible"}.}
\item{target, context, method, provenance}{Explicit declarations as in
\code{simulation_result()}. Target may describe rejection under a null,
rejection under an alternative, interval coverage or another binary event.
The adapter does not infer the scientific event or its validity.}
\item{eligible, observed, events}{Column names containing exact nonnegative
integer counts, at most 2^53-1, with events <= observed <= eligible.}
\item{replication}{Column containing character replication identities,
unique jointly with the configuration key.}
\item{outcome}{Column containing logical or numeric 0, 1, NA outcomes.
NA means unavailable, not a non-event.}
\item{result}{Validated simulation-domain cp_result with consistent rates.}
\item{sampling}{\code{"none"} (default, no MCSE) or \code{"iid_bernoulli"},
an explicit user declaration of independent identically distributed Bernoulli
indicators within each configuration for the selected denominator.}
}
\value{The first two functions return a standard simulation-domain
\code{cp_result}. The diagnostic returns a keyed data frame of original
counts and rates, missing counts, availability, both rates, completion
bounds, denominator and sampling declarations, and plug-in MCSE.}
\description{Reuse the existing simulation content domain. Rates are
computed from the selected denominator, with NA for a zero denominator.
Additional columns in the input are not interpreted, including any
precomputed rate; use \code{simulation_result()} to audit supplied rates.}
\details{The eligible denominator counts observed events per eligible
replication, not the unknown full-outcome rate. Include every eligible
replication as a row, even if its outcome is missing. Omitted rows cannot be
detected. Duplicate composite replication identities are refused. Missing
outcomes are not imputed. The availability fraction measures observed
outcomes, not necessarily computational success. To measure success or
failure, explicitly encode that binary event in a separate result.

The completion bounds are the observed events divided by eligible and
(eligible minus observed non-events) divided by eligible. They describe
possible completed binary records, not confidence intervals or population
identification without assumptions. Zero eligible counts yield undefined
bounds. MCSE is the plug-in sqrt(p(1-p)/n) for the declared denominator,
not a confidence interval. For observed outcomes this assumes an iid
Bernoulli sample conditional on the observed count; for eligible outcomes
it assumes iid observed-event indicators (missing outcomes contribute zero
to that indicator only). It does not estimate the MCSE of unknown
complete outcomes. At p=0 or 1 the plug-in MCSE is zero, not proof of
certainty. Dependence, paired-method contrasts, weighted replication and
sampling-model validity are not certified. The diagnostic table is a derived
companion, not a new audited content domain.}
\seealso{\code{simulation_result()}, \code{audit_result()}, \code{scientific_plot()}}
\examples{
d <- data.frame(method = c("A", "B"), eligible = c(1000, 1000),
  observed = c(1000, 800), events = c(900, 640))
r <- simulation_from_counts(d, "method", "observed", "Empirical power",
  context = "Synthetic alternative", method = "Illustrative test")
audit_result(r)
simulation_diagnostics(r, sampling = "iid_bernoulli")
}
