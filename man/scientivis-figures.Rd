\name{scientivis-figures}
\alias{scientific_plot}
\alias{as_ggplot}
\alias{audit_plot}
\alias{compare_semantics}
\title{Construct and inspect registered scientific plot specifications}
\description{Development interfaces for package-owned graphical templates. Audits check declared content, built numerical bindings, labels and selected guide keys. No rendered visibility or full semantic certification is provided.}
\usage{
scientific_plot(result, geometry = NULL, contract = NULL,
  x_key = NULL, group_key = NULL)
as_ggplot(figure)
audit_plot(figure, scope = "specification")
compare_semantics(figure_a, figure_b, scope = "specification")
}
\arguments{
\item{result}{A validated cp_result.}
\item{geometry}{For estimation, point_interval (default), forest, grouped_interval or interval_band. For simulation, point (default), line_point or reliability. For hypothesis, p_value (default). For reference_comparison, cdf or qq as specified by the result kind. For scientific_data, use \code{scientific_figure} for construction (generic_point, generic_line_point, generic_point_interval or generic_interval_band internally). For distribution results, the default selects histogram, density, ecdf or boxplot as declared by the result. Relationship results use the existing generic point or line-point geometry selected by their declared kind. Comparison results use the declared bar, dot, bar_interval or dot_interval kind. Continuous simulation plots remain unregistered.}
\item{contract}{Supported content contract or NULL for the domain default.}
\item{x_key}{For line_point or interval_band, the key column containing decimal numeric coordinate strings. For grouped_interval, the categorical comparison key.}
\item{group_key}{For line_point, optional second key column identifying curve groups (at most six), each with at least two numeric coordinates. For grouped_interval, required second categorical key (at most six groups). For interval_band, must be NULL.}
\item{figure,figure_a,figure_b}{Declarative cp_figure objects, not arbitrary ggplot objects.}
\item{scope}{Specification or artifact, spelled lowercase. Artifact adds an unverified requirement in this version.}
}
\details{Plots are regenerated from authoritative records. Missing or undefined plotted values and failed content checks prevent plot construction; missing metadata are displayed explicitly as unknown when a plot is otherwise constructible. Simulation rates are not recomputed except for reliability plots (missing outcomes divided by eligible replications). A caption lists event, observed, eligible and missing counts. Curves connect supplied evaluations; no smoothing or inference is performed. Grouped intervals use sorted categorical labels and fixed group offsets; absent combinations are not imputed. Interval bands depict a single series of at least two finite distinct numeric knots, with straight segments connecting supplied estimates and endpoints. The original interval scope, type, level and method are retained; between-knot or simultaneous coverage is not inferred from the drawing. Nested intervals are not supported. Numeric x identifiers are parsed as binary64 coordinates. Built data and guide information are inspected via ggplot2. A specification PASS is not proof of visibility, accessibility or statistical validity. The extracted ggplot can be modified freely, but those modifications are outside this audit. Comparison PASS is limited to the registered specification scope and exact stored statistical content, not full mathematical figure fidelity.}
\note{Grouped estimation intervals keep registered category centers on the guide when some category-group combinations are absent. The offsets and data values are unchanged; missing combinations are not imputed.}
\value{scientific_plot returns a cp_figure; as_ggplot returns a ggplot object; audit functions return cp_audit objects.}
\examples{
d <- data.frame(id = c("A", "B"), v = c(2, 3), lo = c(1, 2), hi = c(3, 4))
r <- estimation_result(d, "id", "v", "lo", "hi", "effect",
    "confidence_interval", .95, "units", "population", "methods", "Wald", "pointwise")
f <- scientific_plot(r)
as_ggplot(f)
audit_plot(f)
compare_semantics(f, scientific_plot(r, "forest"))
}
