library(scientivis)
library(ggplot2)

records <- expand.grid(term = c("A", "B", "C"), group = c("X", "Y"), stringsAsFactors = FALSE)
records$estimate <- seq_len(nrow(records))
records$lower <- records$estimate - .75
records$upper <- records$estimate + .5
make <- function(d) estimation_result(d, c("term", "group"), "estimate", "lower", "upper",
    target = "Coefficient", uncertainty = "confidence_interval", level = .95, unit = "units",
    context = "control", method = "direct", interval_method = "t", scope = "pointwise")

check <- function(d, name) {
    r <- make(d)
    f <- scientific_plot(r, "grouped_interval", x_key = "term", group_key = "group")
    dat <- r$records
    labels <- sort(unique(dat$term), method = "radix")
    groups <- sort(unique(dat$group), method = "radix")
    n <- length(groups)
    group <- match(dat$group, groups)
    centers <- seq_along(labels)
    x <- match(dat$term, labels) + .8 * (group - (n + 1) / 2) / n
    cap <- min(.18, .6/n)
    p <- as_ggplot(f)
    b <- ggplot_build(p)
    points <- b$data[[1L]]
    points <- points[match(dat$estimate, points$y), ]
    bars <- b$data[[2L]]
    bars <- bars[match(dat$lower, bars$ymin), ]
    guide <- get_guide_data(b, "x")
    equal <- function(a, b) identical(as.double(a), as.double(b))
    stopifnot(identical(f$result, r), length(b$data) == 2L,
        nrow(points) == nrow(dat), nrow(bars) == nrow(dat),
        equal(points$x, x), equal(points$y, dat$estimate), equal(points$group, group),
        equal(bars$x, x), equal(bars$xmin, x-cap/2), equal(bars$xmax, x+cap/2),
        equal(bars$ymin, dat$lower), equal(bars$ymax, dat$upper), equal(bars$group, group),
        equal(guide$.value, centers), identical(as.character(guide$.label), labels),
        identical(as.character(get_guide_data(b,"colour")$.label), groups),
        audit_plot(f)$status == "PASS")
    pp <- present_plot(f)
    bp <- ggplot_build(render_plot(pp))
    stopifnot(identical(get_guide_data(bp, "x"), guide),
        equal(bp$data[[1L]]$x[match(dat$estimate, bp$data[[1L]]$y)], x), equal(sort(bp$data[[2L]]$ymin), sort(dat$lower)),
        audit_presentation(pp)$status == "PASS")
    cat(name, "coordinates, trained guide and presentation PASS\n")
    invisible(list(figure=f, plot=p, labels=labels, centers=centers))
}

check(records, "balanced")
for (k in c("A","B","C")) {
    for (g in c("X","Y")) {
        check(records[!(records$term == k & records$group == g), ],
            paste("sparse", k, g))
    }
}
check(records[records$group == "X", ], "single group")
d <- records[c(6,4,2,1,5), ]
d$term <- c(A="Zulu",B="Beta",C="Alpha")[as.character(d$term)]
d$group <- c(X="Second",Y="First")[as.character(d$group)]
z <- check(d, "reordered category and group identities")
bad <- z$plot
axis_scale <- bad$scales$get_scales("x")
axis_scale$labels <- rev(z$labels)
guide_check <- getFromNamespace(".cp_guide_check","scientivis")
stopifnot(guide_check(ggplot_build(bad), "x", z$centers, z$labels)$status == "FAIL")
cat("deliberately corrupted labels FAIL as required\n")

r <- make(records[records$group == "X", ])
for (geometry in c("forest", "point_interval")) {
    f <- scientific_plot(r, geometry)
    b <- ggplot_build(as_ggplot(f))
    axis <- if (geometry == "forest") "x" else "y"
    bar <- b$data[[which(vapply(b$data, function(d) paste0(axis,"min") %in% names(d), logical(1)))]]
    stopifnot(identical(sort(as.double(bar[[paste0(axis,"min")]])), sort(r$records$lower)),
        identical(sort(as.double(bar[[paste0(axis,"max")]])), sort(r$records$upper)),
        audit_plot(f)$status == "PASS")
    cat(geometry, "orientation PASS\n")
}
