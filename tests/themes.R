library(scientivis)
n <- 0L
check <- function(x) { stopifnot(isTRUE(x)); n <<- n + 1L }
error <- function(expr) check(inherits(tryCatch(force(expr), error = identity), "error"))
layouts <- c("standard", "display", "faceted", "compact", "poster_grid", "framed")
check(identical(scientivis_themes(), layouts))
error(theme_scientivis("other")); error(theme_scientivis(NA_character_))
error(theme_scientivis(base_size = 0)); error(theme_scientivis(base_size = Inf))
error(theme_scientivis(base_size = NA_real_)); error(theme_scientivis(base_size = c(10, 12)))
error(theme_scientivis(base_family = NA_character_)); error(theme_scientivis(base_family = 1))
old_theme <- ggplot2::get_theme()
themes <- lapply(layouts, theme_scientivis)
for (i in seq_along(themes)) {
    for (j in seq_len(i - 1L)) check(!identical(themes[[i]], themes[[j]]))
}
# Ordinary ggplot: data, computed positions, group and declared labels are unchanged.
ordinary <- ggplot2::ggplot(data.frame(x = c(1, 2, 1, 2), y = c(2, 3, 4, 5),
    method = c("A", "A", "B", "B")), ggplot2::aes(x, y, colour = method)) +
    ggplot2::geom_point() + ggplot2::labs(title = "Ordinary plot", caption = "Required caption")
fields <- c("x", "y", "group", "colour", "PANEL")
base <- ggplot2::get_layer_data(ordinary, 1)[fields]
for (layout in layouts) {
    p <- ordinary + theme_scientivis(layout)
    check(identical(ggplot2::get_layer_data(p, 1)[fields], base))
    check(identical(ggplot2::get_labs(p), ggplot2::get_labs(ordinary)))
}
check(identical(ggplot2::get_theme(), old_theme))
# Registered figures: compare built bindings and declared guide keys for all 30 pairs.
d <- data.frame(id = c("A", "B", "C"), v = c(2, 2.5, 1.8), lo = c(1.2, 1.9, .9), hi = c(2.8, 3.1, 2.7))
r <- estimation_result(d, "id", "v", "lo", "hi", "Treatment effect", "confidence_interval", .95, "units", "Synthetic population", "A/B/C", "Wald", "pointwise")
s <- data.frame(method = rep(c("A", "B"), each = 2), effect = rep(c("0", "1"), 2),
    N = 1000, O = rep(c(1000, 800), each = 2), events = c(50, 900, 40, 640))
s$rate <- s$events/s$O
sr <- simulation_result(s, c("method", "effect"), "N", "O", "events", "rate", "observed", "Rejection event", "Synthetic effect grid", "A/B")
figs <- list(scientific_plot(r), scientific_plot(r, "forest"), scientific_plot(sr),
    scientific_plot(sr, "line_point", x_key = "effect", group_key = "method"), scientific_plot(sr, "reliability"))
inspect <- getFromNamespace(".cp_plot_checks", "scientivis")
plan_for <- getFromNamespace(".cp_plan", "scientivis")
for (f in figs) {
    snapshot <- serialize(f, NULL)
    p0 <- as_ggplot(f); plan <- plan_for(f)
    check(identical(audit_plot(f)$status, "PASS"))
    for (layout in layouts) {
        p <- p0 + theme_scientivis(layout)
        checks <- inspect(p, plan)
        if (!all(checks$status == "PASS")) print(list(layout = layout, geometry = f$geometry, checks = checks))
        check(all(checks$status == "PASS"))
        # Independently compare numerical/identity tuples and labels before vs after styling.
        for (i in seq_along(plan$expected)) {
            keys <- unique(c(names(plan$expected[[i]]), "PANEL", "group", "colour",
                if (!is.null(plan$group_labels)) if (i == 1L) "linetype" else "shape"))
            a <- ggplot2::get_layer_data(p0, i); b <- ggplot2::get_layer_data(p, i)
            check(all(keys %in% names(a)) && all(keys %in% names(b)))
            check(identical(a[keys], b[keys]))
        }
        check(identical(ggplot2::get_labs(p), ggplot2::get_labs(p0)))
        check(identical(serialize(f, NULL), snapshot))
    }
    check(identical(audit_plot(f, scope = "artifact")$status, "UNVERIFIED"))
}
# A theme is not a certification: wrong declared content is still detected by the private inspector.
f <- figs[[1L]]; p <- as_ggplot(f) + theme_scientivis("standard") + ggplot2::labs(caption = "Wrong uncertainty")
check(any(inspect(p, plan_for(f))$status == "FAIL"))
error(audit_plot(p))
# Device rendering smoke test across all six layouts, not an artifact audit.
for (layout in layouts) {
    dest <- tempfile(fileext = ".pdf")
    ggplot2::ggsave(dest, ordinary + theme_scientivis(layout, base_size = 12), width = 7, height = 5)
    check(isTRUE(file.info(dest)$size > 0)); unlink(dest)
}
check(identical(ggplot2::get_theme(), old_theme))
cat("CP3A theme assertions passed:", n, "\n")
