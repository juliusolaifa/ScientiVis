library(scientivis)
n <- 0L
check <- function(x) { stopifnot(isTRUE(x)); n <<- n + 1L }
error <- function(expr) check(inherits(tryCatch(force(expr), error = identity), "error"))
status <- function(x, expected) { if (!identical(x$status, expected)) print(x); check(identical(x$status, expected)) }
d <- data.frame(id = c("A", "B", "C"), v = c(2, 2.5, 1.8), lo = c(1.2, 1.9, .9), hi = c(2.8, 3.1, 2.7))
r <- estimation_result(d, "id", "v", "lo", "hi", "Treatment effect", "confidence_interval", .95, "units", "Synthetic", "A/B/C", "Wald", "pointwise")
s <- data.frame(method = rep(c("A", "B"), each = 2), effect = rep(c("0", "1"), 2), N = 1000,
    O = rep(c(1000, 800), each = 2), events = c(50, 900, 40, 640))
s$rate <- s$events/s$O
sim <- function(s) simulation_result(s, c("method", "effect"), "N", "O", "events", "rate", "observed", "Rejection event", "Synthetic grid", "A/B")
curve <- function(s) scientific_plot(sim(s), "line_point", x_key = "effect", group_key = "method")
sr <- sim(s)
figs <- list(scientific_plot(r), scientific_plot(r, "forest"), scientific_plot(sr), curve(s), scientific_plot(sr, "reliability"))
inspect <- getFromNamespace(".cp_plot_checks", "scientivis")
plan_for <- getFromNamespace(".cp_presentation_plan", "scientivis")
old <- ggplot2::get_theme()
# Every appearance x five templates; vary cap width and destination.
for (ap in c("light", "warm", "dark", "monochrome")) for (i in seq_along(figs)) {
    f <- figs[[i]]; snap <- serialize(f, NULL)
    x <- present_plot(f, profile = plot_profiles()[i], appearance = ap,
        cap_width = if (i <= 2L) .25 else NULL)
    status(audit_presentation(x), "PASS")
    status(audit_presentation(x, "artifact"), "UNVERIFIED")
    p <- render_plot(x); q <- as_ggplot(f)
    for (j in seq_along(plan_for(x)$expected)) {
        a <- ggplot2::get_layer_data(p, j); b <- ggplot2::get_layer_data(q, j)
        fields <- intersect(c("x", "y", "group", "PANEL", if (i == 1L) c("ymin", "ymax") else if (i == 2L) c("xmin", "xmax")), intersect(names(a), names(b)))
        check(identical(a[fields], b[fields]))
    }
    check(identical(ggplot2::get_labs(p), ggplot2::get_labs(q)))
    check(identical(serialize(f, NULL), snap))
}
# Verify explicit appearance tokens for every layout; a test of specified theme properties, not pixels.
for (layout in scientivis_themes()) for (ap in c("light", "warm", "dark", "monochrome")) {
    t <- theme_scientivis(layout, appearance = ap)
    check(identical(t$panel.background$fill, if (ap == "dark") "#181A1D" else "#FFFFFF"))
    check(identical(t$plot.background$fill, switch(ap, dark = "#181A1D", warm = "#FFF7F0", "#FFFFFF")))
    if (ap == "monochrome") {
        for (nm in c("plot.title", "axis.title", "axis.text", "legend.text")) {
            rgb <- grDevices::col2rgb(t[[nm]]$colour)
            check(length(unique(as.vector(rgb))) == 1L)
        }
    }
}
# Stable registry across reordering and subsets. B is deliberately second in registry.
x <- present_plot(curve(s), keys = c("A", "B"), palette = "classic")
y <- present_plot(curve(s[4:1, ]), keys = c("A", "B"), palette = "classic")
z <- present_plot(curve(s[s$method == "B", ]), keys = c("A", "B"), palette = "classic")
for (obj in list(x, y, z)) status(audit_presentation(obj), "PASS")
for (layer in 1:2) {
    a <- ggplot2::get_layer_data(render_plot(x), layer)
    b <- ggplot2::get_layer_data(render_plot(y), layer)
    subdata <- ggplot2::get_layer_data(render_plot(z), layer)
    aesthetic <- if (layer == 1L) "linetype" else "shape"
    check(identical(a[c("x", "y", "group", "colour", aesthetic)], b[c("x", "y", "group", "colour", aesthetic)]))
    check(all(subdata$colour == "#242424")); check(all(subdata[[aesthetic]] == (if (layer == 1L) "dashed" else 17)))
}
error(present_plot(figs[[4]], keys = "A")); error(present_plot(figs[[4]], keys = c("A", "A")))
error(present_plot(figs[[4]], keys = LETTERS[1:7])); error(present_plot(figs[[4]], palette = "sequential"))
error(present_plot(figs[[4]], appearance = "dark", palette = "classic"))
error(present_plot(figs[[4]], appearance = "monochrome", palette = "extended"))
error(present_plot(figs[[1]], keys = "A")); error(present_plot(figs[[1]], caption = "compact"))
error(present_plot(figs[[1]], cap_width = 0)); error(present_plot(figs[[4]], cap_width = .1))
error(render_plot(x, "poster")); bad <- x; bad$schema_version <- "2.0"; error(render_plot(bad))
# Compact channel is explicit; no standalone certification or standalone export.
compact <- present_plot(figs[[4]], "journal_single", caption = "compact")
status(audit_presentation(compact), "UNVERIFIED")
status(audit_presentation(compact, "bundle"), "PASS")
status(audit_presentation(compact, "artifact"), "UNVERIFIED")
tab <- presentation_table(compact)
check(identical(tab$denominator, "observed")); check(nrow(tab$records) == 4L)
i <- match(paste(tab$records$method, tab$records$effect), paste(s$method, s$effect))
check(!anyNA(i)); check(all(tab$records$events == s$events[i])); check(all(tab$records$eligible == s$N[i]))
check(all(tab$records$observed == s$O[i])); check(all(tab$records$rate == s$rate[i])); check(all(tab$missing == s$N[i]-s$O[i]))
check(grepl("accompanying table required", ggplot2::get_labs(render_plot(compact))$caption, fixed = TRUE))
file <- tempfile(fileext = ".pdf"); error(export_plot(compact, file)); check(!file.exists(file))
# Independent negative controls use edited diagnostic objects, not certified external plots.
p <- render_plot(x); plan <- plan_for(x)
check(any(inspect(p + ggplot2::labs(caption = "Wrong denominator"), plan)$status == "FAIL"))
suppressMessages(bad <- p + ggplot2::scale_colour_manual(values = c("1" = "#242424", "2" = "#A83D00"), breaks = c("1", "2"), labels = c("A", "B")))
check(any(inspect(bad, plan)$status == "FAIL"))
check(any(inspect(p + ggplot2::geom_point(ggplot2::aes(x = 0, y = 0)), plan)$status == "FAIL"))
# Cap and fixed-colour changes are visible to the registered checker.
original <- present_plot(figs[[1]], cap_width = .25)
wide <- present_plot(figs[[1]], cap_width = .5)
check(any(inspect(render_plot(wide), plan_for(original))$status == "FAIL"))
other <- present_plot(figs[[1]], palette = "classic", cap_width = .25)
check(any(inspect(render_plot(other), plan_for(original))$status == "FAIL"))
# Missing required metadata is not repaired by presentation.
missing <- estimation_result(d, "id", "v", "lo", "hi", "Treatment effect", "confidence_interval", NA_real_, "units", "Synthetic", "A/B/C", "Wald", "pointwise")
status(audit_presentation(present_plot(scientific_plot(missing))), "UNVERIFIED")
# Native export for full caption uses configured profile; artifact remains UNVERIFIED.
x <- present_plot(figs[[1]], "presentation", "dark")
out <- export_plot(x, file); check(file.info(file)$size > 0); check(out$profile$name == "presentation")
check(identical(out$artifact_status, "UNVERIFIED")); unlink(file)
check(identical(ggplot2::get_theme(), old))
cat("CP3D presentation assertions passed:", n, "\n")
