\name{present_plot}
\alias{present_plot}
\alias{presentation_table}
\alias{audit_presentation}
\title{Registered integrated scientific presentations}
\description{Coordinate presentation profiles, categorical encodings and appearance while retaining the original structured scientific result.}
\usage{
present_plot(figure, profile = "journal_double", appearance = "light",
  palette = NULL, keys = NULL, caption = "full", cap_width = NULL)
presentation_table(presentation)
audit_presentation(presentation, scope = "specification")
}
\arguments{
\item{figure}{A validated cp_figure.}
\item{profile}{A cp_profile or named profile, including its theme layout.}
\item{appearance}{Light, warm, dark or monochrome, spelled lowercase.}
\item{palette}{Compatible categorical palette name or NULL for appearance default.}
\item{keys}{Ordered full group identity registry for a curve or grouped interval; NULL uses current sorted groups. Reuse the same registry across subsets.}
\item{caption}{Full or compact, spelled lowercase. Compact is only for simulation figures and requires the derived companion table.}
\item{cap_width}{Optional interval cap width in categorical coordinate units, positive and at most 1 for point_interval or forest; NULL uses 0.18. For grouped_interval with g groups, the maximum is 0.6/g and the default is the smaller of 0.18 and 0.6/g. Not applicable to interval_band.}
\item{presentation}{A validated cp_presentation.}
\item{scope}{Specification, bundle, or artifact, spelled lowercase. Bundle means in-memory specification plus its derived accounting companion only.}
}
\details{Dark appearance requires the dark palette and monochrome appearance requires the monochrome palette. Light and warm appearances permit classic, extended and monochrome palettes. Curve and grouped-interval mappings are checked against a full key registry with finite palette capacity. Figures without group mappings use a single mark colour. The full caption remains the default. The compact caption explicitly requires the accounting companion; standalone export via export_plot is refused. The companion is returned as a list so no extra missing-count or denominator column can collide with the source keys. render_plot returns a derived ggplot from the validated presentation. audit_presentation verifies source content and regenerated built-layer tuples, selected guide mappings and declared labels. It does not verify externally edited plots, rendered geometry, visibility, human interpretation, actual delivery of accompanying files, accessibility or statistical validity. Artifact scope cannot pass. For compact captions, specification scope is unverified unless a violation is known; bundle scope explicitly includes the derived table.}
\value{present_plot returns a cp_presentation. presentation_table returns a list of canonical records, aligned missing counts, denominator and metadata. audit_presentation returns a cp_audit.}
\examples{
d <- data.frame(id = c("A", "B"), v = c(2, 3), lo = c(1, 2), hi = c(3, 4))
r <- estimation_result(d, "id", "v", "lo", "hi", "effect",
    "confidence_interval", .95, "units", "population", "methods", "Wald", "pointwise")
x <- present_plot(scientific_plot(r), appearance = "dark")
render_plot(x)
audit_presentation(x)
}
