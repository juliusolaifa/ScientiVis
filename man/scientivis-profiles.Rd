\name{plot_profile}
\alias{plot_profile}
\alias{plot_profiles}
\alias{render_plot}
\alias{export_plot}
\title{Destination-specific scientific graphics profiles}
\description{Construct a local presentation profile, apply it to an existing plot or structured figure, and export at native dimensions.}
\usage{
plot_profiles()
plot_profile(name = "journal_double", layout = NULL, width = NULL,
  height = NULL, base_size = NULL, base_family = "sans",
  point_size = NULL, line_width = NULL, caption_size = NULL,
  margin_pt = NULL, legend_key_mm = NULL, dpi = NULL)
render_plot(figure, profile = "journal_double")
export_plot(figure, filename, profile = "journal_double", overwrite = FALSE,
  preserve_style = FALSE)
}
\arguments{
\item{name}{Exact preset name: journal_single, journal_double, presentation, poster or report.}
\item{layout}{Optional ScientiVis theme name.}
\item{width,height}{Native canvas dimensions in inches. Positive and no greater than 50.}
\item{base_size,caption_size}{Typography sizes in points.}
\item{base_family}{Font family, subject to graphics device availability.}
\item{point_size,line_width}{Local ggplot2 geom aesthetic defaults, not overrides of mapped or fixed aesthetics.}
\item{margin_pt}{Equal plot margins in points.}
\item{legend_key_mm}{Legend key width and height in millimetres.}
\item{dpi}{Positive integer raster resolution, up to 1200; does not determine PDF vector resolution.}
\item{figure}{A structured cp_figure, cp_presentation or ordinary ggplot.}
\item{profile}{A validated cp_profile or exact preset name. For a cp_presentation omit this argument or supply the identical profile.}
\item{filename}{Existing-directory output path ending in pdf or png. Percent characters are not supported.}
\item{overwrite}{Explicit permission to replace an existing file. Defaults to FALSE.}
\item{preserve_style}{For an ordinary ggplot only, use the plot as supplied instead of applying profile styling. The profile still supplies width, height and DPI. Defaults to FALSE.}
}
\details{NULL profile overrides use the named preset. Dimensions and typography are customizable starting points, not publisher requirements. render_plot returns a derived ggplot with the selected complete theme and local geom defaults. It does not alter the structured source figure, resize an interactive device, automatically wrap captions, change interval cap widths in ordinary plots, guarantee visibility or certify arbitrary graphical transformations. The local theme may replace earlier theme choices; ordinary custom geoms may depend on theme defaults. export_plot uses the specified native dimensions, creates a temporary output before copying, and returns an explicitly unverified artifact record. With preserve_style = TRUE, no theme, geom defaults, scales or labels are reapplied; device-dependent layout and global ggplot2 defaults may still affect the result. Structured figures and presentations do not accept this option. PNG is limited to 100 million pixels. No existing audit transfers to the exported file. For integrated cp_presentation objects the configured appearance, palette and cap width are applied; standalone export of compact captions is refused. Artifact audits remain deferred.}
\value{plot_profiles returns character preset names. plot_profile returns a cp_profile. render_plot returns a ggplot. export_plot invisibly returns file information, the profile and an UNVERIFIED artifact status.}
\examples{
plot_profile("journal_single")
p <- ggplot2::ggplot(datasets::mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
render_plot(p, "report")
}
