\name{reference_comparison_result}
\alias{reference_comparison_result}
\title{Import supplied CDF or quantile comparison coordinates}
\description{A narrow graphical-content adapter, using the same cp_result contracts and plot auditing. No distribution fitting, CDF evaluation or quantile inversion is performed.}
\usage{
reference_comparison_result(data, key, coordinate, first, second,
  kind, target, statistic_name, reference_name,
  context = NA_character_, method = NA_character_,
  provenance = NA_character_)
}
\arguments{
\item{data}{Nonempty plain data frame of complete supplied numeric coordinates.}
\item{key}{Unique character-valued record identifiers. For cdf, include a column named series containing empirical or reference.}
\item{coordinate}{Column name for statistic x (cdf) or probability p strictly between zero and one (qq).}
\item{first}{Column name for the CDF left limit F(x-) or the reference quantile, respectively.}
\item{second}{Column name for the right-continuous CDF value F(x) or the empirical quantile, respectively.}
\item{kind}{Either cdf or qq.}
\item{target,statistic_name,reference_name}{Declared target, statistic and reference label. The reference label must distinguish the empirical curve.}
\item{context,method}{Declared context and construction, including sample and grid or quantile convention. Unknown declarations remain unverified.}
\item{provenance}{Optional source note.}
}
\details{CDF series each have at least two distinct finite numeric knots, shared outer coordinates and nondecreasing probabilities. Empirical values must be constant between knots and include the complete rise from zero to one. The reference may have a truncated plotting window; supplied limits must be monotone in [0,1]. Vertical segments encode jumps, and right-limit points identify the supplied right-continuous values. Continuous portions use straight segments only. Supply every relevant atom and enough knots for the intended window; completeness and accuracy of a supplied reference law are not verified. QQ pairs are ordered by distinct supplied probabilities and each quantile sequence must be nondecreasing. Ties, including exact coincident pairs, are retained; visibility of coincident points is not certified. The caller must specify the quantile convention and any sample selection. No underlying raw observations, sample counts or law parameters are inferred from this table. Content audits concern the supplied coordinate records, not the law or statistical validity. Use separate results for different reference laws.}
\value{A cp_result with domain reference_comparison. The registered geometry matches kind.}
\examples{
s <- c(0, 1, 1, 2)
x <- 0:2
d <- rbind(data.frame(series = "empirical", knot = as.character(x),
  x = x, left = vapply(x, function(z) mean(s < z), numeric(1)),
  right = vapply(x, function(z) mean(s <= z), numeric(1))),
  data.frame(series = "reference", knot = as.character(x),
    x = x, left = c(0, .75, 1), right = c(.5, .75, 1)))
r <- reference_comparison_result(d, c("series", "knot"),
  "x", "left", "right", "cdf", "Reference comparison", "Statistic",
  "Half atom + uniform", "Four synthetic observations", "Supplied exact knots")
audit_plot(scientific_plot(r))
}
