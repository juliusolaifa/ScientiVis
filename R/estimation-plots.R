# CP5A: explicit indexed interval templates, sharing cp_figure and plot audits.
.cp_interval_index <- function(records, x_key, group_key) {
    labels <- sort(unique(records[[x_key]]), method = "radix")
    groups <- sort(unique(records[[group_key]]), method = "radix")
    n <- length(groups)
    if (n > 6L) .cp_error("Grouped intervals support at most six groups")
    g <- match(records[[group_key]], groups)
    x <- match(records[[x_key]], labels) + .8 * (g - (n + 1)/2) / n
    list(x = x, group = g, labels = labels, groups = groups)
}
.cp_estimation_plan <- function(f, d, title, context) {
    r <- f$result
    ylabel <- paste0(title, " (", .cp_known_text(r$metadata$unit), ")")
    caption <- paste(.cp_uncertainty_label(r$uncertainty), context, sep = "\n")
    labs <- list(title = title, x = f$x_key, y = ylabel, caption = caption)
    if (f$geometry == "grouped_interval") {
        ci <- .cp_interval_index(d, f$x_key, f$group_key)
        data <- data.frame(x = ci$x, value = d$estimate, lo = d$lower, hi = d$upper,
            series = factor(ci$group, levels = seq_along(ci$groups)))
        cap <- min(.18, .6/length(ci$groups))
        pt <- data.frame(x = ci$x, y = d$estimate, group = as.double(ci$group))
        bars <- data.frame(x = ci$x, ymin = d$lower, ymax = d$upper, group = as.double(ci$group),
            xmin = ci$x-cap/2, xmax = ci$x+cap/2)
        labs$colour <- labs$shape <- f$group_key
        labs$caption <- paste(caption, "Offsets separate groups; absent combinations are not imputed.", sep = "\n")
        return(list(data = data, expected = list(pt, bars), ready = !anyNA(data), labels = ci$labels,
            group_labels = ci$groups, categorical = "x", breaks = as.double(seq_along(ci$labels)),
            cap_width = cap, series_aesthetics = list(c("colour", "shape"), "colour"),
            geom_classes = c("GeomPoint", "GeomErrorbar"), labs = labs))
    }
    ci <- .cp_curve_index(d, f$x_key, NULL)
    i <- order(ci$x, method = "radix")
    data <- data.frame(x = ci$x[i], value = d$estimate[i], lo = d$lower[i], hi = d$upper[i])
    xy <- data.frame(x = data$x, y = data$value, group = rep(1, nrow(data)))
    labs$caption <- paste(caption, "Ribbon connects supplied endpoints linearly; no between-knot coverage asserted.", sep = "\n")
    list(data = data, expected = list(data.frame(x = data$x, ymin = data$lo, ymax = data$hi,
        alpha = rep(.18, nrow(data)), group = rep(1, nrow(data))), xy, xy), ready = !anyNA(data), labels = NULL, group_labels = NULL,
        categorical = NULL, breaks = NULL, mark_colour = "#176B91", mark_aesthetics = c("fill", "colour", "colour"),
        ordered_layers = c(1L, 2L), geom_classes = c("GeomRibbon", "GeomLine", "GeomPoint"), labs = labs)
}
