\name{scientivis_palette}
\alias{scientivis_palette}
\alias{scientivis_encodings}
\alias{scale_colour_scientivis}
\alias{scale_fill_scientivis}
\alias{palette_diagnostics}
\title{Keyed scientific palettes and descriptive colour diagnostics}
\description{Categorical colour, shape and line encodings; continuous sequential and diverging scales; and restricted colour screening diagnostics.}
\usage{
scientivis_palette(palette = "extended", n = NULL)
scientivis_encodings(keys, palette = "extended")
scale_colour_scientivis(palette = "extended", keys = NULL, midpoint = NULL,
    name = ggplot2::waiver(), na.value = "#777777")
scale_fill_scientivis(palette = "extended", keys = NULL, midpoint = NULL,
    name = ggplot2::waiver(), na.value = "#777777")
palette_diagnostics(palette = "extended", n = NULL, background = NULL,
    contrast_floor = 3, cvd = TRUE)
}
\arguments{
\item{palette}{Exact name: classic, extended, monochrome, dark, sequential or diverging. The first four are categorical.}
\item{n}{Optional integer number of categorical colours. No recycling or interpolation of categories.}
\item{keys}{Explicit ordered unique character identities for categorical scales or encodings. Required for categorical scales, forbidden for continuous scales. Reuse the same key vector to maintain assignments across plots.}
\item{midpoint}{Explicit finite numeric reference value required for diverging scales; otherwise NULL.}
\item{name}{Legend name; defaults to the usual ggplot2 mapping label.}
\item{na.value}{Opaque hexadecimal colour for missing or out-of-key values.}
\item{background}{Opaque hexadecimal uniform background. Defaults to white, or near-black for dark.}
\item{contrast_floor}{Descriptive contrast screening threshold from 1 to 21.}
\item{cvd}{Logical; request colour vision simulations via optional colorspace (version 2.1-0 or later).}
}
\details{Classic and monochrome provide four categorical colours; extended and dark provide six. Classic uses fixed mark colours. Continuous palettes return fixed anchors, not a sampled gradient. The diverging midpoint must be specified rather than inferred. Discrete scales use fixed named values and limits; ordinary ggplot2 missing or out-of-key values use na.value, not a new category. Validate the actual mapped categories before relying on the display. Shape and line encodings are returned as named vectors for use with standard manual scales; they do not automatically modify a plot.\cr
Contrast is computed from relative sRGB luminance against the declared uniform background. Pairwise Euclidean CIELAB (Delta E 1976) distances and exact RGB collisions are descriptive only. No distance threshold guarantees distinguishability. When available, colorspace simulates full-severity deutan, protan and tritan conditions, including the background. Unavailable optional simulations are reported explicitly. The checks apply only to opaque colours or anchors, not to interpolated gradients, actual visibility, text legibility, human comprehension or accessibility compliance.\cr
These helpers operate on ordinary ggplot2 objects. A palette change to a plot extracted from a structured figure is not covered by its original audit. Dark colours need a compatible dark background; this milestone does not introduce a structured dark theme.}
\value{scientivis_palette returns a character vector; scientivis_encodings returns named colour, shape and linetype vectors in a list; the scale functions return ggplot2 scale objects; palette_diagnostics returns a list with per-colour contrast and pairwise diagnostic data frames and a simulation status.}
\examples{
scientivis_palette("extended", 3)
scientivis_encodings(c("A", "B"), "monochrome")
palette_diagnostics("dark", cvd = FALSE)
p <- ggplot2::ggplot(datasets::mtcars,
    ggplot2::aes(wt, mpg, colour = factor(cyl))) + ggplot2::geom_point()
p + scale_colour_scientivis(keys = c("4", "6", "8"))
}
