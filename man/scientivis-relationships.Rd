\name{relationship_result}
\alias{relationship_result}
\alias{relationship_summary}
\title{Complete keyed paired measurements and descriptive relationships}
\description{Retain original pairs, explicit common scale, and numerical transformations independently of graphical presentation. No model fitting, inference or automatic calibration binning.}
\usage{
relationship_result(data, first, second, kind = "paired", key = NULL,
  group = NULL, first_label = first, second_label = second,
  unit, title = "Paired scientific measurements",
  context = "Supplied paired observations", group_label = group,
  multiplier = NULL, provenance = NA_character_)
relationship_summary(result)
}
\arguments{
\item{data}{Nonempty plain data.frame containing complete finite numeric pairs. Missing values are refused.}
\item{first,second}{Column names in explicit first/second order.}
\item{kind}{One of paired, deviation, mean_difference or calibration.}
\item{key}{Optional unique character key columns. Otherwise row identities are generated. Keys cannot collide with reserved raw or plotting roles.}
\item{group}{Optional complete categorical group column, at most six groups. Mean-difference is ungrouped in this version.}
\item{first_label,second_label}{Labels for the first and second measurements.}
\item{unit}{Required literal declaration of common measurement units or dimensionless scale; calibration requires probability. No unit conversion.}
\item{title,context}{Scientific declarations.}
\item{group_label}{Group legend title.}
\item{multiplier}{Optional positive finite scalar for descriptive mean plus/minus multiplier times sample SD of differences. Only mean_difference with at least two pairs. No default multiplier.}
\item{provenance}{Optional provenance declaration.}
\item{result}{A relationship result.}
}
\details{Paired uses x=first, y=second and the equality reference. Deviation uses x=first, y=second minus first and zero reference. Mean_difference uses x=first/2+second/2, y=second minus first and mean difference reference; an explicitly requested SD multiplier adds descriptive limits, not confidence or guaranteed coverage limits. For zero SD the coincident limits are described by a single reference. Calibration uses supplied probabilities in [0,1], distinct expected knots within each group and at least two knots per group. It connects those knots and adds equality; no binning, fitting or calibration inference. Equality lines refer to data coordinates; equal physical axis aspect is not asserted. Complete-pair identity and multiplicity are preserved. All calculations use stored binary64 values and refuse nonfinite derived results. A specification audit is not proof of scientific validity or artifact visibility.}
\value{relationship_result returns a cp_result. relationship_summary returns a list of keyed raw and transformed pairs, descriptive metrics, horizontal references and the descriptor. Use scientific_plot for the registered generic graphical representation.}
\examples{
d <- data.frame(a=c(1,2,3), b=c(1,3,2))
r <- relationship_result(d,"a","b","mean_difference",unit="mm",multiplier=2)
relationship_summary(r)
audit_plot(scientific_plot(r))
}
