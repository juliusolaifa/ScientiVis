\name{compose_plots}
\alias{compose_plots}
\alias{audit_composition}
\alias{render_composition}
\alias{export_composition}
\alias{print.cp_composition}
\title{Compose registered scientific figures without changing panel content}
\description{Arrange two to six registered figures in a row-major layout with stable panel identifiers and native panel dimensions. Optional coordinated axes and a shared guide are restricted to explicitly compatible inputs.}
\usage{
compose_plots(panels, ncol = 2L, profile = "journal_single",
  appearance = "light", shared_x = NULL, shared_y = NULL,
  shared_legend = NULL, legend_height = NULL)
audit_composition(composition, scope = "specification")
render_composition(composition)
export_composition(composition, filename, overwrite = FALSE)
\method{print}{cp_composition}(x, ...)
}
\arguments{
\item{panels}{Named plain list of cp_figure or cp_presentation objects, with two to six distinct short ASCII identifiers beginning with a letter. Identifiers are printed as panel tags.}
\item{ncol}{Positive integer not exceeding the number of panels.}
\item{profile}{Panel profile name or cp_profile. Existing presentations must match it exactly.}
\item{appearance}{Common light, warm, dark or monochrome appearance. Existing presentations must match it.}
\item{shared_x,shared_y}{NULL for independent axes, or a nonempty single-line declaration of common scientific meaning. Requires generic numeric coordinates, identical labels, declared units and explicit limits on that axis, and equal trained ranges and breaks. No automatic rescaling.}
\item{shared_legend}{NULL for individual guides, or a nonempty single-line declaration of common group meaning. Registered only for grouped generic line-point panels with identical labels, group sets, palette, keys, actual encodings and guide data.}
\item{legend_height}{Reserved shared-guide height in inches; default is at least 0.8 inches, with a font-size adjustment. No reserve for independent guides.}
\item{composition,x}{A validated cp_composition object.}
\item{scope}{Specification or artifact. Artifact scope remains unverified.}
\item{filename}{One PDF path. The directory must exist.}
\item{overwrite}{Logical scalar permitting replacement of a file.}
\item{...}{Unused.}
}
\details{All panels retain their original scientific records, labels, full captions and individual presentation profiles. Native panel width and height are retained; tag rows and an optional shared guide row add physical space. The layout records the panel's top-left position in inches from the upper-left page corner. Panel order is the supplied order, with unused final cells left empty. A shared guide is extracted from the first panel after checking actual guide keys and numerical layer equivalence before and after guide suppression. Common semantic declarations are retained in the composition object; their truth is not inferred or independently certified. Shared numerical ranges do not imply equal physical plotting areas or aligned tick positions. No automatic caption deletion, scientific aggregation, arbitrary ggplot editing, inset placement, axis suppression or legend merging across different recipes. Compact presentations requiring an external table are refused. \code{audit_composition()} and \code{render_composition()} preserve the active device and device inventory. If no device is active, preparation uses a temporary fileless PDF device. \code{render_composition()} returns a grid grob without drawing it; the print method explicitly draws the composition. Preview devices may be too small. Use native PDF export for the registered dimensions. Shared-guide extents are screened on the export device on the same page as the composition. The intended output is one page. \code{export_composition()} owns its temporary PDF device and restores any caller-owned active device on success or error. Receipt dimensions are nominal requested dimensions; the PDF device may round the physical MediaBox by a fraction of a big point. The receipt is not a measurement of the emitted MediaBox. General text fitting, clipping, visibility, accessibility and PDF coordinate recovery are outside the specification audit.}
\value{compose_plots returns a cp_composition, including its layout and dimensions. audit_composition returns a cp_audit. render_composition returns a grid grob. export_composition invisibly returns a file receipt with dimensions, layout and artifact_status UNVERIFIED.}
\examples{
 d <- data.frame(x = c(1, 2), y = c(3, 4))
 a <- scientific_figure(d, "x", "y", title = "First panel")
 b <- scientific_figure(d, "x", "y", title = "Second panel")
 z <- compose_plots(list(A = a, B = b))
 audit_composition(z)$status
}
