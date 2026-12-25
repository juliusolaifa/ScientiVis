\name{refine_plot}
\alias{refine_plot}
\alias{layout_diagnostics}
\title{Opt-in native-size layout refinement and screening}
\description{Wrap declared labels at word boundaries and compact selected theme spacing without changing statistical records, graphical bindings, font sizes or required communication channels. Screen supported single-panel layouts on a temporary PDF device.}
\usage{
refine_plot(figure, profile = NULL)
layout_diagnostics(figure, profile = NULL, refined = TRUE,
  min_panel_height = 0.35, min_panel_width = 0.45)
}
\arguments{
\item{figure}{A validated cp_figure or cp_presentation, not an arbitrary ggplot.}
\item{profile}{A profile name or cp_profile. NULL uses the presentation's fixed profile, or journal_double for a cp_figure.}
\item{refined}{TRUE to screen the opt-in refinement, FALSE to screen the original rendering.}
\item{min_panel_height,min_panel_width}{Engineering screening thresholds, positive fractions no greater than one. Not scientific or universal readability criteria.}
}
\details{Only single spaces between non-whitespace characters may be replaced with line breaks. Existing line breaks are retained; long indivisible tokens are not truncated. Full simulation accounting captions remain verbatim because wrapping every record can exhaust the available panel space; use an explicit compact presentation when appropriate. The original render_plot and export_plot paths are unchanged. The returned ggplot is a derived object, not an independently auditable external plot. Compact presentations still require their complete companion table. Use presentation_table for that companion. The diagnostics build and draw a fresh registered plot on a temporary native-size PDF device, compare numeric bindings and declared labels against the corresponding registered plan, and screen panel fractions and text-grob extent along the principal dimension of four label cells. Device warnings or unavailable measurements cannot yield SCREEN_PASS. A FLAG is a screening concern, not a change to the semantic audit decision. No arbitrary text overlap, clipping, final file visibility, or accessibility guarantee is provided. Artifact status remains UNVERIFIED.}
\value{refine_plot returns a ggplot. layout_diagnostics returns a list containing status (SCREEN_PASS, FLAG or UNVERIFIED), independent specification/bundle binding status and checks, layout checks, native profile, companion requirement, scope and limitations.}
\examples{
d <- data.frame(id = c("A", "B"), v = c(2, 3), lo = c(1, 2), hi = c(3, 4))
r <- estimation_result(d, "id", "v", "lo", "hi", "effect",
  "confidence_interval", .95, "units", "population", "methods", "Wald", "pointwise")
f <- scientific_plot(r)
refine_plot(f, "journal_single")
layout_diagnostics(f, "journal_single")
}
