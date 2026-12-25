\name{theme_scientivis}
\alias{theme_scientivis}
\alias{scientivis_themes}
\title{Local presentation themes for scientific graphics}
\description{Six theme layouts. These modify presentation, not data, statistical transformations, scales or graphical layers.}
\usage{
theme_scientivis(layout = "standard", base_size = 11, base_family = "sans",
  appearance = "native")
scientivis_themes()
}
\arguments{
\item{layout}{One of standard, display, faceted, compact, poster_grid, framed. Exact lowercase names.}
\item{base_size}{Finite positive numeric scalar, in points.}
\item{appearance}{Native (original light layout), light, warm, dark or monochrome. A theme alone does not change data palettes.}
\item{base_family}{Font family name, including an empty string for device defaults. Font availability is device dependent.}
}
\details{The themes apply to scientific graphics without adding logos or brand marks. Themes retain legends and captions in their specification, but do not guarantee rendered visibility, clipping, readability or accessibility. They do not set a global theme. Applying a theme to a ggplot extracted with as_ggplot does not update the structured figure or transfer its original audit to the edited object. Theme changes alone do not qualify dark-background rendering; use registered integrated presentations for coordinated colours.}
\value{theme_scientivis returns a ggplot2 theme. scientivis_themes returns the character vector of supported layouts.}
\examples{
scientivis_themes()
p <- ggplot2::ggplot(datasets::mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
p + theme_scientivis("compact")
}
