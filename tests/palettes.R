library(scientivis)
n <- 0L
check <- function(x) { stopifnot(isTRUE(x)); n <<- n + 1L }
error <- function(expr) check(inherits(tryCatch(force(expr), error = identity), "error"))
expected <- c(classic = 4L, extended = 6L, monochrome = 4L, dark = 6L)
# Exact independent constants for the screening results (rounded Python reference).
min_expected <- c(classic = 4.61, extended = 4.43, monochrome = 3.11, dark = 7.81)
for (pal in names(expected)) {
    colours <- scientivis_palette(pal)
    check(length(colours) == expected[[pal]])
    check(!anyDuplicated(colours) && all(grepl("^#[0-9A-F]{6}$", colours)))
    for (k in seq_len(expected[[pal]])) check(identical(scientivis_palette(pal, k), colours[seq_len(k)]))
    error(scientivis_palette(pal, expected[[pal]] + 1L))
    d <- palette_diagnostics(pal, cvd = FALSE)
    check(identical(d$cvd_status, "not_requested"))
    check(all(d$contrast$meets_floor))
    check(abs(min(d$contrast$ratio) - min_expected[[pal]]) < .006)
    check(nrow(d$pairs) == choose(length(colours), 2))
    check(all(d$pairs$delta_e76 > 0) && !any(d$pairs$exact_rgb_collision))
    one <- palette_diagnostics(pal, n = 1L, cvd = FALSE)
    check(nrow(one$pairs) == 0L && nrow(one$contrast) == 1L)
}
check(!any(palette_diagnostics("dark", background = "#FFFFFF", cvd = FALSE)$contrast$meets_floor))
for (v in list(0, -1, 1.5, Inf, NA_real_, TRUE, "2", c(1, 2))) error(scientivis_palette("extended", v))
error(scientivis_palette("missing")); error(scientivis_palette("sequential", 3))
error(scientivis_encodings(c("A", "A"))); error(scientivis_encodings(c("A", NA_character_)))
error(scientivis_encodings(c("A", " "))); error(scientivis_encodings(character()))
error(scientivis_encodings(1:2)); error(scientivis_encodings(c("A", "B"), "sequential"))
error(scale_colour_scientivis()); error(scale_fill_scientivis("diverging"))
error(scale_colour_scientivis("sequential", keys = "A"))
error(scale_colour_scientivis("extended", keys = "A", midpoint = 0))
error(scale_colour_scientivis("diverging", midpoint = Inf))
error(scale_colour_scientivis("diverging", midpoint = NA_real_))
error(scale_colour_scientivis("sequential", midpoint = 0))
error(scale_fill_scientivis(keys = "A", na.value = "red"))
error(palette_diagnostics(background = "#FFFFFF00")); error(palette_diagnostics(contrast_floor = 0))
error(palette_diagnostics(cvd = NA)); error(palette_diagnostics(cvd = c(TRUE, FALSE)))
# Contrast reference values: black/white = 21; same colour = 1.
contrast <- getFromNamespace(".cp_contrast", "scientivis")
check(abs(contrast("#000000", "#FFFFFF") - 21) < 1e-12)
check(abs(contrast("#FFFFFF", "#000000") - 21) < 1e-12)
check(identical(contrast("#123456", "#123456"), 1))
# CVD: optional dependency, never conflate absent evidence with a successful screen.
for (pal in c(names(expected), "sequential", "diverging")) {
    d <- palette_diagnostics(pal)
    if (requireNamespace("colorspace", quietly = TRUE)) {
        check(identical(d$cvd_status, "simulated"))
        k <- length(scientivis_palette(pal))
        check(nrow(d$contrast) == 4 * k && nrow(d$pairs) == 4 * choose(k, 2))
        for (view in c("deutan", "protan", "tritan")) {
            fun <- getExportedValue("colorspace", view)
            ref <- fun(c(scientivis_palette(pal), d$background), severity = 1, linear = TRUE)
            rows <- d$contrast[d$contrast$view == view, ]
            check(identical(unname(rows$colour), unname(ref[seq_len(k)])))
            check(all(rows$background == ref[k + 1L]))
            check(all(is.finite(rows$ratio) & rows$ratio >= 1 & rows$ratio <= 21 + 1e-12))
        }
    } else check(identical(d$cvd_status, "unavailable"))
}
# Fixed identity maps: row permutations and subsets must not reassign colours.
keys <- c("B", "A", "C")
dat <- data.frame(x = c(1, 2, 3, 4, 5, 6), y = c(6, 5, 4, 3, 2, 1),
    method = c("A", "C", "B", "A", "B", "C"))
for (pal in names(expected)) {
    enc <- scientivis_encodings(keys, pal)
    check(identical(names(enc$colour), keys) && identical(names(enc$shape), keys) && identical(names(enc$linetype), keys))
    check(!anyDuplicated(enc$colour) && !anyDuplicated(enc$shape) && !anyDuplicated(enc$linetype))
    for (data in list(dat, dat[6:1, ], dat[dat$method != "B", ])) {
        p <- ggplot2::ggplot(data, ggplot2::aes(x, y, colour = method, fill = method, shape = method)) +
            ggplot2::geom_point() + scale_colour_scientivis(pal, keys) + scale_fill_scientivis(pal, keys) +
            ggplot2::scale_shape_manual(values = enc$shape)
        b <- ggplot2::get_layer_data(p, 1)
        check(identical(as.double(b$x), as.double(data$x)))
        check(identical(as.double(b$y), as.double(data$y)))
        check(identical(unname(b$colour), unname(enc$colour[data$method])))
        check(identical(unname(b$fill), unname(enc$colour[data$method])))
        check(identical(as.double(b$shape), as.double(enc$shape[data$method])))
    }
    p <- ggplot2::ggplot(dat, ggplot2::aes(x, y, colour = method, linetype = method, group = method)) +
        ggplot2::geom_line() + scale_colour_scientivis(pal, keys) + ggplot2::scale_linetype_manual(values = enc$linetype)
    b <- ggplot2::get_layer_data(p, 1)
    check(identical(unname(b$linetype), unname(enc$linetype[dat$method[match(b$x, dat$x)]])))
}
# Missing and unlisted identities are deliberately visibly encoded as na.value.
bad <- data.frame(x = 1:3, y = 1:3, method = c("A", "unlisted", NA_character_))
p <- ggplot2::ggplot(bad, ggplot2::aes(x, y, colour = method)) + ggplot2::geom_point() +
    scale_colour_scientivis(keys = c("A", "B"), na.value = "#123456")
check(identical(unname(ggplot2::get_layer_data(p, 1)$colour), c(scientivis_palette()[1L], "#123456", "#123456")))
# Compare actual built colours to direct ggplot2 scale calls, including asymmetric reference.
x <- data.frame(x = 1:5, y = 1:5, z = c(-2, -1, 1, 3, 4))
p <- ggplot2::ggplot(x, ggplot2::aes(x, y, colour = z, fill = z)) + ggplot2::geom_point()
for (pal in c("sequential", "diverging")) {
    col <- scientivis_palette(pal)
    if (pal == "sequential") {
        a <- p + scale_colour_scientivis(pal) + scale_fill_scientivis(pal)
        ref <- p + ggplot2::scale_colour_gradientn(colours = col) + ggplot2::scale_fill_gradientn(colours = col)
    } else {
        a <- p + scale_colour_scientivis(pal, midpoint = 1) + scale_fill_scientivis(pal, midpoint = 1)
        ref <- p + ggplot2::scale_colour_gradient2(low = col[1], mid = col[2], high = col[3], midpoint = 1) +
            ggplot2::scale_fill_gradient2(low = col[1], mid = col[2], high = col[3], midpoint = 1)
    }
    b <- ggplot2::get_layer_data(a, 1); r <- ggplot2::get_layer_data(ref, 1)
    check(identical(b[c("x", "y", "colour", "fill")], r[c("x", "y", "colour", "fill")]))
    if (pal == "diverging") check(toupper(b$colour[3L]) == col[2L])
}
# No edited extracted plot receives the source figure's audit.
d <- data.frame(id = c("A", "B"), v = c(2, 3), lo = c(1, 2), hi = c(3, 4))
r <- estimation_result(d, "id", "v", "lo", "hi", "Treatment effect", "confidence_interval", .95, "units", "Synthetic population", "A/B", "Wald", "pointwise")
f <- scientific_plot(r); snap <- serialize(f, NULL)
p <- as_ggplot(f) + theme_scientivis() + scale_colour_scientivis(keys = c("A", "B"))
error(audit_plot(p)); check(identical(serialize(f, NULL), snap))
check(identical(audit_plot(f)$status, "PASS")); check(identical(audit_plot(f, scope = "artifact")$status, "UNVERIFIED"))
cat("CP3B palette assertions passed:", n, "\n")
