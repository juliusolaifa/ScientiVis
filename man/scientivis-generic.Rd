\name{scientific_figure}
\alias{scientific_figure}
\title{Bind arbitrary scientific measurements to a registered figure}
\description{Construct a declarative cp_figure without selecting a statistical estimation or hypothesis domain. Uses the same graphical primitives, presentation system and conservative specification audits as registered statistical figures.}
\usage{
scientific_figure(data, x, y, group = NULL, geometry = "point",
  lower = NULL, upper = NULL, key = NULL,
  x_label = x, y_label = y, x_unit = "Not declared",
  y_unit = "Not declared", title = NULL, group_label = group,
  bounds_meaning = NULL, caption = "User-supplied scientific coordinates.",
  context = "Generic scientific measurements", provenance = NA_character_,
  x_limits = NULL, y_limits = NULL, h_reference = NULL, v_reference = NULL,
  linear_reference = NULL)
}
\arguments{
\item{data}{Nonempty plain data.frame. Unbound columns are outside the contract.}
\item{x,y}{Column names. Finite numeric values or character/factor categories, with typed NA allowed.}
\item{group}{Optional complete character or factor column, at most six observed groups.}
\item{geometry}{One of point, line_point, point_interval, interval_band or line_interval.}
\item{lower,upper}{Both numerical bound columns for an interval geometry; neither for point or line_point.}
\item{key}{Optional unique character key column names. Otherwise row-position identities are assigned; reordering the source may change these identities.}
\item{x_label,y_label}{Explicit axis labels, defaulting to the supplied column names.}
\item{x_unit,y_unit}{Literal unit declarations, appended to the axis labels unless Not declared. No conversion.}
\item{title}{Figure title, defaulting to the y and x labels.}
\item{group_label}{Legend title, defaulting to the grouping column name.}
\item{bounds_meaning}{Literal description of bounds, or NULL to state that their interpretation is not declared. Not a statistical coverage assertion.}
\item{caption,context}{Explicit nonempty scientific declarations.}
\item{provenance}{Optional provenance text.}
\item{x_limits,y_limits}{Optional strictly increasing pair of numerical scale limits, in supplied coordinate units. All coordinates, bound endpoints and interval caps on that axis must fit. Ordinary ggplot2 scale expansion remains.}
\item{linear_reference}{Optional list with fields label, intercept, slope in that order. Both coordinates must be numeric, coefficients finite, and the reference must intersect the declared or observed numerical range. No fitting is performed.}
\item{h_reference,v_reference}{Optional named numeric vectors of distinct horizontal or vertical reference values (up to six per axis). Names declare meanings and are printed in the caption. References outside the data range require explicit containing axis limits.}
}
\details{The scientific_data auxiliary content domain preserves the bound coordinate values, group identities, literal declarations, and optional bounds. Factor categories become text; axes and group encodings use radix-sorted observed labels, not factor order. Repeated point coordinates preserve multiplicity. Curves require numerical axes, at least two rows per group, and distinct known x values within groups. Ribbons can be grouped; colour and fill share a keyed mapping, and overlap may obscure individual boundaries. The line_interval geometry combines lines, points and intervals at the supplied knots. Lines connect supplied knots; no smoothing, fitting or interpolation guarantee is provided. Grouped intervals use the actual x coordinates, not offsets; marks can overlap. Cap widths are in x-coordinate units, default 0.18 (possibly smaller for groups). Missing required coordinates or bounds are retained but prevent rendering. Missing group identities are rejected. No additional transformations, date/time classes, custom geometries, arbitrary edited ggplot verification, or artifact visibility certification are provided. Unknown units and bound interpretations are explicitly unasserted; a coordinate specification PASS does not certify them or scientific validity. Use ordinary ggplot2 with ScientiVis themes for other plots.}
\value{A cp_figure. Its internal geometry identifiers are generic_point, generic_line_point, generic_point_interval, generic_interval_band and generic_line_interval. The existing as_ggplot, present_plot, render_plot, refine_plot, export_plot and audit_plot interfaces apply.}
\examples{
d <- data.frame(hour = c(0, 2, 10), temperature = c(18, 21, 20))
f <- scientific_figure(d, "hour", "temperature", geometry = "line_point",
    x_label = "Time", x_unit = "hours", y_unit = "degrees C")
audit_plot(f)
as_ggplot(f)
}
