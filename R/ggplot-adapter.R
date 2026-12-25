.cp_curve_colours <- c("#176B91", "#B84A00", "#16867D", "#7561AE", "#555555", "#9B336D")
.cp_curve_shapes <- c(16, 17, 15, 18, 3, 7)
.cp_curve_lines <- c("solid", "dashed", "dotted", "dotdash", "longdash", "twodash")
# CP5R1: template compilers produce layer specifications; one renderer per primitive.
# Expected tuples remain in the independent legacy plan, not derived from these bindings.
.cp_layer <- function(type, mapping = list(), params = list(), data = NULL) {
    list(type = type, mapping = as.list(mapping), params = params, data = data)
}
.cp_compile_layers <- function(geometry, plan) {
    mark <- if (is.null(plan$mark_colour)) "#176B91" else plan$mark_colour
    cap <- if (is.null(plan$cap_width)) .18 else plan$cap_width
    point <- function(x, y, group = FALSE, single = FALSE, data = NULL) {
        mapping <- list(x = x, y = y)
        if (group) mapping <- c(mapping, list(group = "series", colour = "series", shape = "series"))
        if (single) mapping$group <- 1
        .cp_layer("point", mapping, if (group) list() else list(colour = mark), data)
    }
    interval <- function(center, horizontal = FALSE, group = FALSE) {
        mapping <- if (horizontal) list(y = center, xmin = "lo", xmax = "hi") else
            list(x = center, ymin = "lo", ymax = "hi")
        if (group) mapping <- c(mapping, list(group = "series", colour = "series"))
        params <- list(width = cap, orientation = if (horizontal) "y" else "x")
        if (!group) params$colour <- mark
        .cp_layer("interval", mapping, params)
    }
    curve <- function(type, y) .cp_layer(type,
        list(x = "x", y = y, group = "series", colour = "series", linetype = "series"))
    grouped <- !is.null(plan$group_labels)
    if (geometry %in% c("comparison_bar","comparison_dot","comparison_bar_interval","comparison_dot_interval")) {
        bar <- geometry %in% c("comparison_bar","comparison_bar_interval")
        bounded <- geometry %in% c("comparison_bar_interval","comparison_dot_interval")
        rect_mapping <- list(xmin="xmin",xmax="xmax",ymin="ymin",ymax="ymax")
        if(grouped) rect_mapping <- c(rect_mapping,list(group="series",colour="series",fill="series"))
        first <- if(bar) .cp_layer("rect",rect_mapping,if(grouped)list(alpha=.35) else list(fill=mark,colour=mark,alpha=.35)) else point("x","y",group=grouped)
        seg_mapping <- list(x="x",xend="xend",y="y",yend="yend")
        if(grouped) seg_mapping <- c(seg_mapping,list(group="series",colour="series"))
        return(c(list(first),if(bounded)list(.cp_layer("segment",seg_mapping,if(grouped)list() else list(colour=mark),data=plan$segments))))
    }
    # Reuse identical layer recipes as well as the underlying primitive renderer.
    if (geometry == "generic_interval_band" && !grouped) geometry <- "interval_band"
    if (geometry == "generic_line_point" && grouped) geometry <- "line_point"
    if (geometry == "generic_point_interval" && grouped) geometry <- "grouped_interval"
    layers <- switch(geometry,
        distribution_histogram = list(.cp_layer("rect",list(xmin="xmin",xmax="xmax",ymin="ymin",ymax="ymax"),list(fill=mark,colour=mark,alpha=.35))),
        distribution_density = list(.cp_layer("line",list(x="x",y="y",group=1),list(colour=mark))),
        distribution_ecdf = list(.cp_layer("path",list(x="x",y="y",group=1),list(colour=mark)),point("x","y",single=TRUE,data=plan$points)),
        distribution_boxplot = c(list(.cp_layer("segment",list(x="x",xend="xend",y="y",yend="yend"),list(colour=mark),data=plan$segments),.cp_layer("rect",list(xmin="xmin",xmax="xmax",ymin="ymin",ymax="ymax"),list(fill=mark,colour=mark,alpha=.18)),.cp_layer("segment",list(x="x",xend="xend",y="y",yend="yend"),list(colour=mark),data=plan$medians)),if(nrow(plan$points))list(point("x","y",data=plan$points))),
        generic_interval_band = list(.cp_layer("ribbon",list(x="x",ymin="lo",ymax="hi",group="series",fill="series"),list(stat="identity",orientation="x",alpha=.18,colour=NA)),curve("line","value"),point("x","value",group=TRUE)),
        generic_line_interval = list(if(grouped) curve("line","value") else .cp_layer("line",list(x="x",y="value",group=1),list(colour=mark)),point("x","value",group=grouped,single=!grouped),interval("x",group=grouped)),
        generic_point = list(point("x", "value", group=grouped)),
        generic_line_point = list(.cp_layer("line", list(x="x",y="value",group=1),list(colour=mark)),point("x","value",single=TRUE)),
        generic_point_interval = list(point("x", "value", group=grouped),interval("x",group=grouped)),
        point_interval = list(point("index", "value"), interval("index")),
        forest = list(point("value", "index"), interval("index", horizontal = TRUE)),
        grouped_interval = list(point("x", "value", group = TRUE), interval("x", group = TRUE)),
        interval_band = list(.cp_layer("ribbon", list(x = "x", ymin = "lo", ymax = "hi", group = 1),
            list(stat = "identity", orientation = "x", fill = mark, alpha = .18, colour = NA)),
            .cp_layer("line", list(x = "x", y = "value", group = 1), list(colour = mark)),
            point("x", "value", single = TRUE)),
        p_value = list(point("value", "index"), .cp_layer("vline", params =
            list(xintercept = plan$reference_line, colour = mark, linetype = "dashed"))),
        qq = list(point("x", "y"), .cp_layer("abline", params =
            list(slope = 1, intercept = 0, colour = mark, linetype = "dashed"))),
        cdf = list(curve("path", "y"), point("x", "y", group = TRUE, data = plan$points)),
        line_point = list(curve("line", "value"), point("x", "value", group = TRUE)),
        point = list(point("index", "value")),
        reliability = list(point("index", "value")),
        .cp_error("Unregistered graphical template"))
    for (a in names(plan$references)) {
        type <- switch(a,h="hline",v="vline",linear="abline",.cp_error("Unregistered reference"))
        params <- if(a=="linear") plan$references[[a]] else stats::setNames(list(plan$references[[a]]),if(a=="h") "yintercept" else "xintercept")
        layers <- c(layers,list(.cp_layer(type,params=c(params,list(colour=if(is.null(plan$reference_colour)) mark else plan$reference_colour,linetype="dashed")))))
    }
    layers
}
.cp_layer_aes <- function(mapping) {
    # Mapping entries are internal column identifiers or the fixed group constant 1.
    exprs <- lapply(mapping, function(x) {
        if (is.character(x) && length(x) == 1L && !is.na(x))
            return(call("[[", as.name(".data"), x))
        if (identical(x, 1)) return(1)
        .cp_error("Unsupported graphical mapping")
    })
    rlang::inject(ggplot2::aes(!!!exprs))
}
.cp_render_layer <- function(layer) {
    geom <- switch(layer$type, point = ggplot2::geom_point, interval = ggplot2::geom_errorbar,
        rect = ggplot2::geom_rect, segment = ggplot2::geom_segment,
        line = ggplot2::geom_line, path = ggplot2::geom_path, ribbon = ggplot2::geom_ribbon,
        vline = ggplot2::geom_vline, hline = ggplot2::geom_hline, abline = ggplot2::geom_abline,
        .cp_error("Unregistered graphical primitive"))
    args <- layer$params
    if (length(layer$mapping)) args$mapping <- .cp_layer_aes(layer$mapping)
    if (!is.null(layer$data)) args$data <- layer$data
    do.call(geom, args)
}
.cp_layer_capabilities <- function(layers) {
    mapped <- unique(unlist(lapply(layers, function(l) names(l$mapping)), use.names = FALSE))
    list(interval = which(vapply(layers, function(l) identical(l$type, "interval"), logical(1))),
        encodings = intersect(c("colour", "shape", "linetype", "fill"), mapped))
}
.cp_add_encoding_scales <- function(p, plan, aesthetics) {
    if (!length(aesthetics)) return(p)
    n <- length(plan$group_labels); ids <- as.character(seq_len(n))
    enc <- plan$encodings
    if (is.null(enc)) enc <- list(colour = .cp_curve_colours[seq_len(n)],
        shape = .cp_curve_shapes[seq_len(n)], linetype = .cp_curve_lines[seq_len(n)])
    for (a in aesthetics) {
        scale <- switch(a, colour = ggplot2::scale_colour_manual,
            shape = ggplot2::scale_shape_manual, linetype = ggplot2::scale_linetype_manual, fill = ggplot2::scale_fill_manual,
            .cp_error("Unregistered encoding"))
        if (a=="fill") p <- p + scale(values=stats::setNames(unname(enc$colour),ids),breaks=ids,labels=plan$group_labels,guide="none")
        else p <- p + scale(values = stats::setNames(unname(enc[[a]]), ids), breaks = ids, labels = plan$group_labels)
    }
    p
}
.cp_make_plot <- function(f, plan) {
    layers <- .cp_compile_layers(f$geometry, plan)
    p <- ggplot2::ggplot(plan$data)
    for (layer in layers) p <- p + .cp_render_layer(layer)
    p <- .cp_add_encoding_scales(p, plan, .cp_layer_capabilities(layers)$encodings)
    if (identical(plan$categorical, "x")) {
        limits <- plan$category_limits
        if (identical(f$geometry, "grouped_interval")) {
            # Dodged marks need not straddle the first and last category centers.
            centers <- plan$breaks
            limits <- function(trained) range(trained, centers)
        }
        p <- p + ggplot2::scale_x_continuous(breaks = plan$breaks,
            labels = plan$labels, limits = limits)
    }
    if (identical(plan$categorical, "y")) p <- p + (if(is.null(plan$category_limits)) ggplot2::scale_y_continuous(breaks = plan$breaks, labels = plan$labels) else ggplot2::scale_y_continuous(breaks=plan$breaks,labels=plan$labels,limits=plan$category_limits))
    if (identical(plan$probability_axis, "x")) p <- p + ggplot2::scale_x_continuous(limits = c(0, 1))
    if (identical(plan$probability_axis, "y")) p <- p + ggplot2::scale_y_continuous(limits = c(0, 1))
    if (!is.null(plan$generic_axes$x)) p <- p + ggplot2::scale_x_continuous(breaks=plan$generic_axes$x$breaks,labels=plan$generic_axes$x$labels)
    if (!is.null(plan$generic_axes$y)) p <- p + ggplot2::scale_y_continuous(breaks=plan$generic_axes$y$breaks,labels=plan$generic_axes$y$labels)
    if (length(plan$axis_limits$x)) p <- p + ggplot2::scale_x_continuous(limits=plan$axis_limits$x)
    if (length(plan$axis_limits$y)) p <- p + ggplot2::scale_y_continuous(limits=plan$axis_limits$y)
    p + do.call(ggplot2::labs, plan$labs) + ggplot2::theme_minimal() +
        ggplot2::theme(plot.caption = ggplot2::element_text(hjust = 0))
}
as_ggplot <- function(figure) {
    f <- .cp_validate_figure(figure)
    a <- audit_result(f$result, f$contract)
    if (a$status == "FAIL") .cp_error("Cannot construct a figure from a failed content audit")
    plan <- .cp_plan(f)
    if (!plan$ready) .cp_error("Required plotted values unavailable or undefined; no partial plot constructed")
    .cp_make_plot(f, plan)
}
print.cp_figure <- function(x, ...) {
    print(as_ggplot(x), ...)
    invisible(x)
}
