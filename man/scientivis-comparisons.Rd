\name{comparison_result}
\alias{comparison_result}
\alias{comparison_summary}
\title{Ordered categorical scientific comparisons}
\description{Retain complete keyed supplied values, explicit category and group order, and optional bounds. Draw signed bars or dots using the shared scientific plotting engine.}
\usage{
comparison_result(data, category, value, kind = "bar", key = NULL,
  group = NULL, category_order = NULL, group_order = NULL,
  orientation = "vertical", lower = NULL, upper = NULL,
  bounds_meaning = NULL, baseline = NULL, category_label = category,
  group_label = group, title = value, unit = "Not declared",
  context = "Supplied scientific comparisons", provenance = NA_character_)
comparison_summary(result)
}
\arguments{
\item{data}{Nonempty plain data.frame.}
\item{category,value}{Column names for categorical identities and finite numerical values.}
\item{kind}{One of bar, dot, bar_interval, dot_interval.}
\item{key}{Optional unique character record key columns; otherwise generate row identifiers.}
\item{group}{Optional categorical group column, at most six groups.}
\item{category_order,group_order}{Optional exact permutations of observed identities. Default is radix-sorted text. In horizontal figures categories increase from bottom to top.}
\item{orientation}{Vertical or horizontal, spelled lowercase.}
\item{lower,upper}{Column names for supplied finite ordered endpoints, required for interval kinds only. They need not contain the value.}
\item{bounds_meaning}{Literal scientific interpretation of supplied bounds, never inferred.}
\item{baseline}{Zero for bars (default); not applicable to dots. Nonzero bar baselines are refused.}
\item{category_label,group_label}{Axis and legend labels.}
\item{title,unit,context,provenance}{Scientific declarations.}
\item{result}{A comparison result.}
}
\details{There must be exactly one record per supplied category/group combination. Missing combinations remain absent and do not become zero; supplied NA or nonfinite coordinates are refused. No ranking, averaging, weighting, stacking, or statistical fitting is performed. Slots are allocated by declared group order with fixed spacing 0.75/g for g groups, bar width 0.5/g and cap width 0.25/g in category units. Slot centers are category index plus (group index minus (g+1)/2) times 0.75/g. Numerical endpoints and signed values are not altered by slot placement. Bounds are rendered with segments, not inferred confidence intervals. The registered specification audit checks built layer coordinates, category labels, and group encodings, not rendered visibility.}
\value{comparison_result returns a cp_result. comparison_summary returns keyed records with deterministic centers, rectangle edges and cap edges, and the descriptor. Use scientific_plot to construct the figure.}
\examples{
d <- data.frame(method = c("B", "A", "C"), value = c(-2, 3, 0))
r <- comparison_result(d, "method", "value", category_order=c("B","A","C"))
comparison_summary(r)
audit_plot(scientific_plot(r))
}
