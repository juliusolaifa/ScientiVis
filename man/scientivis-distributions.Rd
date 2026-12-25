\name{distribution_result}
\alias{distribution_result}
\alias{distribution_summary}
\title{Explicit unweighted descriptive distributions}
\usage{
distribution_result(data, value, kind, key = NULL, group = NULL,
  breaks = NULL, normalization = NULL, bandwidth = NULL, grid = NULL,
  title = value, unit = "Not declared", context = "Descriptive observations",
  group_label = group, provenance = NA_character_)
distribution_summary(result)
}
\arguments{
\item{data}{Nonempty plain data frame of complete finite observations.}
\item{value}{Numeric observation column name.}
\item{kind}{One of histogram, density, ecdf, boxplot.}
\item{key}{Character key columns; if NULL, generated row identities.}
\item{group}{Optional categorical group column, supported for boxplot only.}
\item{breaks}{Strictly increasing finite histogram edges covering every observation.}
\item{normalization}{Histogram count, relative_frequency, or density; otherwise not_applicable. Default is count for histogram.}
\item{bandwidth}{Explicit positive Gaussian kernel bandwidth for density.}
\item{grid}{Explicit strictly increasing finite evaluation grid for density.}
\item{title,unit,context,group_label,provenance}{Scientific declarations and optional provenance.}
\item{result}{A validated distribution result.}
}
\description{Store complete, keyed raw observations and explicit descriptive conventions. Use scientific_plot on the result for a registered figure. No statistical inference is performed.}
\details{Histograms retain empty bins; intervals are left closed and right open except the last bin, which includes the right endpoint. Relative frequencies divide by the total number of observations; densities divide relative frequencies by bin width. Gaussian KDE evaluates the direct equally weighted Gaussian kernel sum at the supplied grid, without finite-grid renormalization. ECDF uses exact observed multiplicities and right-continuous probabilities, with the plot spanning observed extrema. Boxplots use type 7 quartiles and inclusive 1.5 IQR fences, with whiskers at extreme observations inside the fences and individual outlying observations retained. Group labels are sorted. Missing or nonfinite observations, unsupported grouping and invalid numerical ranges are refused, not silently dropped. The numerical arithmetic is ordinary double precision, not certified arithmetic. Supplied density curves can instead use scientific_figure with explicit coordinates; no automatic density normalization is inferred.}
\value{distribution_result returns a cp_result; distribution_summary returns a list containing the summary table, outlying observations, sample count and descriptor.}
\examples{
d <- data.frame(v = c(0, 0, 1, 2, 3))
r <- distribution_result(d, "v", "histogram", breaks = c(0, 1, 3))
distribution_summary(r)
scientific_plot(r)
}
