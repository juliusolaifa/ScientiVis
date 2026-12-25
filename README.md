# ScientiVis

<img src="man/figures/scientivis-hex.svg" align="right" width="145" alt="ScientiVis hex sticker">

ScientiVis is a scientific visualization framework for R. It adds six layouts and reusable colour scales to ggplot2, and provides tools for turning statistical results into structured figures that can be audited, composed, and exported.

**Version 0.1.0**

ScientiVis is MIT-licensed software. Copyright © 2026 Julius Olaifa.

## Install from source

Download the source tarball from the [ScientiVis 0.1.0 release](https://github.com/juliusolaifa/ScientiVis/releases/tag/v0.1.0). The package name in R is `scientivis`. It requires R 4.1 or newer and ggplot2 4.0.0 or newer. Run these commands from the directory containing the tarball, or supply its full local path.

```r
install.packages(c("ggplot2", "rlang"))
install.packages("scientivis_0.1.0.tar.gz", repos = NULL, type = "source")
packageVersion("scientivis")
```

## Style a plot

```r
library(ggplot2)
library(scientivis)

cars <- ggplot(mtcars, aes(wt, mpg, colour = factor(cyl))) +
  geom_point(size = 2.7) +
  labs(title = "Fuel economy and vehicle weight",
       x = "Weight (1,000 lb)", y = "Miles per gallon", colour = "Cylinders")

paper <- cars + theme_scientivis("compact") +
  scale_colour_scientivis(keys = c("4", "6", "8"))
paper
```

Use `cars + theme_scientivis("framed")` to change only the layout. Add a ScientiVis scale when you also want to control data colours. Reuse the same ordered keys across related figures to keep category colours consistent.

## Choose a theme

| **standard** · Everyday figures | **display** · Presentation titles | **faceted** · Faceted panels |
| --- | --- | --- |
| ![standard scatterplot](man/figures/standard-scatter.png) | ![display scatterplot](man/figures/display-scatter.png) | ![faceted scatterplot](man/figures/faceted-scatter.png) |
| **compact** · Compact manuscripts | **poster_grid** · Posters and reports | **framed** · Framed digital figures |
| ![compact scatterplot](man/figures/compact-scatter.png) | ![poster_grid scatterplot](man/figures/poster_grid-scatter.png) | ![framed scatterplot](man/figures/framed-scatter.png) |

The examples show the native backgrounds. See the [theme-selection guide](inst/doc/theme-guide.html) for palette and contrast guidance.

## Save the styled plot

```r
ggsave(file.path(tempdir(), "fuel-economy.pdf"), plot = paper,
       width = 7, height = 4.5, units = "in", bg = "white")

slide <- cars + theme_scientivis("display", appearance = "dark", base_size = 14) +
  scale_colour_scientivis("dark", keys = c("4", "6", "8"))
ggsave(file.path(tempdir(), "fuel-economy-slide.png"), plot = slide,
       width = 10, height = 5.625, units = "in", dpi = 180, bg = "#181A1D")
```

Replace `tempdir()` with your output folder. Use PDF for vector linework and text when the venue accepts it. For a raster submission use the required resolution and final physical size. Inspect text, line weights and contrast at the size readers will see.

## Represent and audit a scientific result

A structured result records statistical identities, values, interval endpoints, units, and uncertainty declarations. This example uses R’s linear model and its pointwise coefficient interval, then checks the declared result and the registered forest representation.

```r
fit <- lm(mpg ~ wt, data = mtcars)
weight_effect <- estimation_from_lm(
  fit, level = 0.95, target = "Vehicle weight coefficient",
  unit = "mpg per 1,000 lb", context = "mtcars", terms = "wt"
)
weight_forest <- scientific_plot(weight_effect, geometry = "forest")
audit_result(weight_effect)$status
audit_plot(weight_forest)$status
as_ggplot(weight_forest)
```

![Horizontal estimate of the vehicle-weight coefficient and its pointwise 95% confidence interval.](man/figures/readme-weight-interval.png)

The illustration is the qualified textbook rendering of the same estimate and interval. The relationship is model-based and does not establish a causal effect.

## Visualize simulation results

Bind binary simulation outcomes or recorded counts with `simulation_from_replications()` or `simulation_from_counts()`. Use `simulation_diagnostics()` to inspect the declared denominator, unavailable outcomes, and Monte Carlo uncertainty. This qualified example compares empirical rejection probabilities among observed outcomes for two sample sizes.

![Empirical rejection probability curves for two sample sizes across generating mean values.](man/figures/readme-simulation-power.png)

See the [simulation help](man/scientivis-simulation-adapters.Rd) for the count and replication input contracts.

## Prepare a structured figure for publication

Use `plot_profile()` for native dimensions and typography, `present_plot()` for a structured presentation, and `compose_plots()` for named panels. `export_plot()` writes PDF or PNG, and `export_composition()` writes a registered composition to PDF. Inspect the saved file for clipping, readable text, and the expected content.

## Learn more

- [Getting started guide source](vignettes/getting-started.Rmd) and [theme-selection guide](inst/doc/theme-guide.html). After installing, use `browseURL(system.file("doc", "getting-started.html", package = "scientivis"))`.
- [Themes](man/scientivis-themes.Rd), [colour scales and encodings](man/scientivis-palettes.Rd), and [export profiles](man/scientivis-profiles.Rd). In R use `?theme_scientivis`, `?scale_colour_scientivis` or `?export_plot`.
- The optional [scientific figure](man/scientivis-generic.Rd), [composition](man/scientivis-compositions.Rd), and [audit tools](man/scientivis-core.Rd) work with structured inputs. Ordinary ggplot2 styling is independent of those tools.

## Companion textbook and citation

[Scientific Visualization with ScientiVis](https://juliusolaifa.github.io/ScientiVis-Book/) is the freely readable online companion textbook. It covers graphical design, scientific results, verification, and publication workflows.

Use `citation("scientivis")` for the version-specific citation.

## Scope and known limitations

Audits check declared content and supported graphical bindings. Statistical assumptions, numerical accuracy, and the final rendered artifact require separate checks.

The [scientific workflows vignette](vignettes/scientific-workflows.Rmd) covers structured results, audit scopes, and publication export. Composition export accepts PDF paths. Standalone composition audits and grob construction can use a temporary fileless device when called without an active device. Inspect saved outputs separately.

ScientiVis is independently developed by Julius Olaifa without university affiliation, sponsorship, or endorsement.
