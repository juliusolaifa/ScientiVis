# Generic coordinate contract: no estimator, probability law or inference assumed.
.cp_generic_base_fields <- c("x_label", "y_label", "x_unit", "group_label", "grouped", "bounds", "bounds_meaning", "caption")
.cp_generic_extra_fields <- c("x_limits", "y_limits", "h_values", "h_labels", "v_values", "v_labels")
.cp_generic_linear_fields <- c("linear_label", "linear_intercept", "linear_slope")
.cp_generic_linear <- function(x) {
    if (is.null(x)) return(NULL)
    .cp_names(x, c("label", "intercept", "slope"), "linear_reference")
    a <- .cp_num(x$intercept,"linear intercept"); b <- .cp_num(x$slope,"linear slope")
    if(length(a)!=1L || length(b)!=1L || anyNA(c(a,b))) .cp_error("Linear reference requires finite scalar intercept and slope")
    list(linear_label=.cp_text(x$label,"linear label",FALSE),linear_intercept=a,linear_slope=b)
}
.cp_generic_linear_check <- function(u,d) {
    if(!is.numeric(d$x_value)||!is.numeric(d$y_value)) .cp_error("Linear reference requires numerical axes")
    # Refuse a line entirely outside the declared/data rectangle. A line is not a fitted model.
    x <- if(length(u$x_limits)) u$x_limits else d$x_value[!is.na(d$x_value)]
    y <- if(length(u$y_limits)) u$y_limits else c(d$y_value,d$lower,d$upper)
    y <- y[!is.na(y)]
    if(length(x) && length(y)) {
        ends <- u$linear_intercept + u$linear_slope * range(x)
        if(any(!is.finite(ends)) || max(ends)<min(y) || min(ends)>max(y)) .cp_error("Linear reference outside numerical range or nonfinite; supply containing axis limits")
    }
    invisible(TRUE)
}
.cp_generic_limits <- function(x, name) {
    if (is.null(x)) return(numeric())
    x <- .cp_num(x, name)
    if (length(x) == 0L) return(x)
    if (length(x) != 2L || anyNA(x) || x[1L] >= x[2L] || !is.finite(diff(x))) .cp_error(name, " must be two increasing finite limits with finite span")
    x
}
.cp_generic_references <- function(x, name) {
    if (is.null(x) || (is.numeric(x) && length(x) == 0L)) return(list(values=numeric(), labels=character()))
    labels <- names(x); values <- .cp_num(x, name)
    if (is.null(labels) || anyNA(values) || anyDuplicated(values) || length(values) > 6L) .cp_error(name, " requires up to six distinct named finite values")
    labels <- vapply(labels, .cp_text, character(1), name=name, unknown=FALSE, USE.NAMES=FALSE)
    if (anyDuplicated(labels)) .cp_error(name, " labels must be unique")
    i <- order(labels,method="radix")
    list(values=values[i], labels=labels[i])
}
.cp_generic_range_check <- function(values, limits, name) {
    if (length(limits) && any(values < limits[1L] | values > limits[2L], na.rm=TRUE)) .cp_error(name, " excludes supplied coordinates or references; no clipping permitted")
}
.cp_generic_extra <- function(u,d) {
    for (a in c("x","y")) {
        lim <- u[[paste0(a,"_limits")]]
        refs <- u[[if (a=="x") "v_values" else "h_values"]]
        vals <- d[[paste0(a,"_value")]]
        if ((length(lim) || length(refs)) && !is.numeric(vals)) .cp_error("Explicit limits and reference lines require a numerical axis")
        all_values <- c(vals,if(a=="y" && u$bounds=="yes") c(d$lower,d$upper))
        if (length(lim)) .cp_generic_range_check(c(all_values,refs),lim,paste0(a,"_limits"))
        else if(length(refs) && any(!is.na(all_values))) .cp_generic_range_check(refs,range(all_values,na.rm=TRUE),paste0(a," reference (supply explicit limits outside the data range)"))
    }
    invisible(TRUE)
}
.cp_generic_caps_check <- function(f, width) {
    if (f$geometry %in% c("generic_point_interval","generic_line_interval") && length(f$result$uncertainty$x_limits)) {
        x <- f$result$records$x_value
        .cp_generic_range_check(c(x-width/2,x+width/2),f$result$uncertainty$x_limits,"x_limits (interval caps)")
    }
    invisible(TRUE)
}
.cp_generic_coordinate <- function(x, name) {
    if (is.factor(x)) x <- as.character(x)
    if (is.character(x) && !is.object(x) && is.null(dim(x))) {
        if (any(Encoding(x) == "bytes") || any(!nzchar(trimws(x)), na.rm = TRUE))
            .cp_error(name, " categories must be nonempty UTF-8 text or NA")
        return(enc2utf8(unname(x)))
    }
    .cp_num(x, name)
}
.cp_generic_result <- function(records, key, metadata, descriptor, provenance) {
    linear <- identical(names(descriptor), c(.cp_generic_base_fields,.cp_generic_extra_fields,.cp_generic_linear_fields))
    extended <- linear || identical(names(descriptor), c(.cp_generic_base_fields,.cp_generic_extra_fields))
    if (!extended) .cp_names(descriptor, .cp_generic_base_fields, "generic descriptor")
    u <- lapply(descriptor[.cp_generic_base_fields], .cp_text, name = "generic declaration", unknown = FALSE)
    if (extended) {
        h <- .cp_generic_references(stats::setNames(descriptor$h_values,descriptor$h_labels),"h_reference")
        v <- .cp_generic_references(stats::setNames(descriptor$v_values,descriptor$v_labels),"v_reference")
        u <- c(u,list(x_limits=.cp_generic_limits(descriptor$x_limits,"x_limits"),y_limits=.cp_generic_limits(descriptor$y_limits,"y_limits"),
            h_values=h$values,h_labels=h$labels,v_values=v$values,v_labels=v$labels))
        if (!linear && !any(lengths(u[.cp_generic_extra_fields]))) .cp_error("Empty extended generic descriptor")
    }
    .cp_choice(u$grouped, c("yes", "no"), "grouped")
    .cp_choice(u$bounds, c("yes", "no"), "bounds")
    roles <- c("x_value", "y_value", "series_value", "lower", "upper")
    if (any(key %in% roles) || !identical(names(records), c(key, roles))) .cp_error("Invalid generic record roles")
    d <- .cp_keys(records, key)
    d$x_value <- .cp_generic_coordinate(records$x_value, "x")
    d$y_value <- .cp_generic_coordinate(records$y_value, "y")
    d$series_value <- .cp_generic_coordinate(records$series_value, "group")
    if (!is.character(d$series_value) || anyNA(d$series_value)) .cp_error("Groups must be complete categorical identities")
    if (u$grouped == "no" && (!all(d$series_value == "Series") || u$group_label != "Series")) .cp_error("Invalid ungrouped declaration")
    if (length(unique(d$series_value)) > 6L) .cp_error("At most six groups are supported")
    d$lower <- .cp_num(records$lower, "lower")
    d$upper <- .cp_num(records$upper, "upper")
    if (u$bounds == "no") {
        if (!all(is.na(d$lower)) || !all(is.na(d$upper)) || u$bounds_meaning != "Not applicable") .cp_error("Unexpected bounds")
    } else {
        if (!is.numeric(d$y_value)) .cp_error("Bounds require numeric y")
        if (any(d$lower > d$upper, na.rm = TRUE)) .cp_error("Lower bound exceeds upper bound")
    }
    if (extended) .cp_generic_extra(u,d)
    if (linear) {
        u <- c(u,.cp_generic_linear(list(label=descriptor$linear_label,intercept=descriptor$linear_intercept,slope=descriptor$linear_slope)))
        .cp_generic_linear_check(u,d)
    }
    m <- .cp_target(metadata$target, metadata$unit, metadata$context, metadata$method)
    if (anyNA(unlist(m)) || m$method != "Direct supplied coordinates") .cp_error("Invalid generic metadata")
    .cp_new_result("scientific_data", d, key, m, u, NULL, provenance)
}
scientific_figure <- function(data, x, y, group = NULL, geometry = "point",
                              lower = NULL, upper = NULL, key = NULL,
                              x_label = x, y_label = y, x_unit = "Not declared",
                              y_unit = "Not declared", title = NULL,
                              group_label = group, bounds_meaning = NULL,
                              caption = "User-supplied scientific coordinates.",
                              context = "Generic scientific measurements", provenance = NA_character_,
                              x_limits = NULL, y_limits = NULL, h_reference = NULL, v_reference = NULL,
                              linear_reference = NULL) {
    if (!is.data.frame(data) || !identical(class(data), "data.frame") || nrow(data) < 1L ||
        anyDuplicated(names(data)) || anyNA(names(data))) .cp_error("Use a nonempty plain data.frame with unique columns")
    get <- function(n, role) {
        n <- .cp_text(n, role, FALSE)
        if (!n %in% names(data)) .cp_error("Missing column for ", role)
        data[[n]]
    }
    if (is.null(key)) {
        key <- ".cp_row_id"
        if (key %in% names(data)) .cp_error("Supply an explicit key when .cp_row_id exists")
        data[[key]] <- as.character(seq_len(nrow(data)))
    }
    key <- unname(key)
    d <- .cp_keys(data, key)
    if (any(key %in% c("x_value", "y_value", "series_value", "lower", "upper"))) .cp_error("Key collides with reserved generic roles")
    d$x_value <- .cp_generic_coordinate(get(x, "x"), "x")
    d$y_value <- .cp_generic_coordinate(get(y, "y"), "y")
    d$series_value <- if (is.null(group)) rep("Series", nrow(d)) else .cp_generic_coordinate(get(group, "group"), "group")
    if (xor(is.null(lower), is.null(upper))) .cp_error("Supply both lower and upper or neither")
    bounded <- !is.null(lower)
    d$lower <- if (bounded) .cp_num(get(lower, "lower"), "lower") else rep(NA_real_, nrow(d))
    d$upper <- if (bounded) .cp_num(get(upper, "upper"), "upper") else rep(NA_real_, nrow(d))
    if (!bounded && !is.null(bounds_meaning)) .cp_error("bounds_meaning requires bounds")
    if (is.null(bounds_meaning)) bounds_meaning <- if (bounded) "Supplied bounds; interpretation not declared" else "Not applicable"
    if (is.null(group_label)) group_label <- "Series"
    if (is.null(title)) title <- paste(y_label, "versus", x_label)
    u <- list(x_label=x_label, y_label=y_label, x_unit=x_unit, group_label=group_label,
        grouped=if (is.null(group)) "no" else "yes", bounds=if (bounded) "yes" else "no",
        bounds_meaning=bounds_meaning, caption=caption)
    h <- .cp_generic_references(h_reference,"h_reference"); v <- .cp_generic_references(v_reference,"v_reference")
    limits <- list(x_limits=.cp_generic_limits(x_limits,"x_limits"),y_limits=.cp_generic_limits(y_limits,"y_limits"),
        h_values=h$values,h_labels=h$labels,v_values=v$values,v_labels=v$labels)
    linear <- .cp_generic_linear(linear_reference)
    if (any(lengths(limits)) || !is.null(linear)) u <- c(u,limits,linear)
    r <- .cp_generic_result(d, key, .cp_target(title, y_unit, context, "Direct supplied coordinates"), u, provenance)
    geometry <- .cp_choice(geometry, c("point", "line_point", "point_interval", "interval_band", "line_interval"), "generic geometry")
    scientific_plot(r, paste0("generic_", geometry))
}
.cp_generic_geometry <- function(r, geometry) {
    u <- r$uncertainty; d <- r$records
    bounded <- geometry %in% c("generic_point_interval", "generic_interval_band", "generic_line_interval")
    if (bounded != (u$bounds == "yes")) .cp_error("Geometry must preserve all supplied bounds; interval geometries require bounds")
    if (geometry %in% c("generic_line_point", "generic_interval_band", "generic_line_interval")) {
        if (!is.numeric(d$x_value) || !is.numeric(d$y_value)) .cp_error("Curves require numeric x and y; categorical order is not inferred")
        keep <- !is.na(d$x_value)
        if (anyDuplicated(d[keep,c("series_value","x_value"),drop=FALSE])) .cp_error("Duplicate numeric x within curve group")
        if (any(table(d$series_value) < 2L)) .cp_error("Every curve group needs at least two coordinates")
    }
    .cp_generic_caps_check(list(geometry=geometry,result=r),if(u$grouped=="yes") min(.18,.6/length(unique(d$series_value))) else .18)
    invisible(TRUE)
}
.cp_generic_checks <- function(r) {
    fields <- c("x_value", "y_value", "series_value", if (r$uncertainty$bounds == "yes") c("lower", "upper"))
    lapply(fields, function(n) .cp_available(r$records[[n]], paste0("records.",n)))
}
.cp_generic_plan <- function(f,d) {
    r <- f$result; u <- r$uncertainty
    axis <- function(v) {
        if (is.numeric(v)) return(list(value=v, guide=NULL))
        labels <- sort(unique(v[!is.na(v)]),method="radix")
        list(value=as.double(match(v,labels)),guide=list(breaks=as.double(seq_along(labels)),labels=labels))
    }
    xx <- axis(d$x_value); yy <- axis(d$y_value)
    grouped <- u$grouped == "yes"; groups <- sort(unique(d$series_value),method="radix")
    gi <- as.double(match(d$series_value,groups))
    curve <- f$geometry %in% c("generic_line_point","generic_interval_band","generic_line_interval")
    i <- if (curve) order(gi,xx$value,method="radix") else seq_len(nrow(d))
    data <- data.frame(x=xx$value[i],value=yy$value[i],lo=d$lower[i],hi=d$upper[i],series=factor(gi[i],levels=seq_along(groups)))
    xy <- data.frame(x=data$x,y=data$value)
    if (grouped || curve) xy$group <- if (grouped) gi[i] else rep(1,nrow(data))
    cap <- if (grouped) min(.18,.6/length(groups)) else .18
    bounded <- u$bounds == "yes"
    label <- function(s,unit) if (unit=="Not declared") s else paste0(s," (",unit,")")
    labs <- list(title=r$metadata$target,x=label(u$x_label,u$x_unit),y=label(u$y_label,r$metadata$unit),
        caption=paste(c(u$caption, paste("Context:",r$metadata$context),
            if (bounded) paste("Bounds:",u$bounds_meaning),
            if (f$geometry=="generic_interval_band") "Straight segments connect supplied knots; no between-knot guarantee.",
            if (f$geometry=="generic_point_interval" && grouped) "Groups share supplied coordinates; marks may overlap."),collapse="\n"))
    if (grouped) {
        labs$colour <- labs$shape <- u$group_label
        if (curve) labs$linetype <- u$group_label
        if (f$geometry=="generic_interval_band") labs$fill <- u$group_label
    }
    bars <- data.frame(x=data$x,ymin=data$lo,ymax=data$hi,xmin=data$x-cap/2,xmax=data$x+cap/2)
    if (grouped) bars$group <- gi[i]
    ribbon <- data.frame(x=data$x,ymin=data$lo,ymax=data$hi,alpha=rep(.18,nrow(data)),group=if(grouped) gi[i] else rep(1,nrow(data)))
    expected <- switch(f$geometry,generic_point=list(xy),generic_line_point=list(xy,xy),
        generic_point_interval=list(xy,bars),generic_interval_band=list(ribbon,xy,xy),generic_line_interval=list(xy,xy,bars))
    classes <- switch(f$geometry,generic_point="GeomPoint",generic_line_point=c("GeomLine","GeomPoint"),
        generic_point_interval=c("GeomPoint","GeomErrorbar"),generic_interval_band=c("GeomRibbon","GeomLine","GeomPoint"),generic_line_interval=c("GeomLine","GeomPoint","GeomErrorbar"))
    plan <- list(data=data,expected=expected,ready=!anyNA(data[c("x","value",if(bounded)c("lo","hi"))]),
        group_labels=if(grouped) groups else NULL, generic_axes=list(x=xx$guide,y=yy$guide),
        cap_width=cap, geom_classes=classes, labs=labs,
        series_aesthetics=if(grouped) switch(f$geometry,generic_point=list(c("colour","shape")),
            generic_line_point=list(c("colour","linetype"),c("colour","shape")),generic_point_interval=list(c("colour","shape"),"colour"),
            generic_interval_band=list("fill",c("colour","linetype"),c("colour","shape")),generic_line_interval=list(c("colour","linetype"),c("colour","shape"),"colour")) else NULL,
        ordered_layers=if(curve) if(f$geometry=="generic_interval_band")c(1L,2L) else 1L else NULL,
        ordered_fields=if(curve)c("x","group") else NULL,
        mark_aesthetics=if(f$geometry=="generic_interval_band")c("fill","colour","colour") else NULL,
        mark_colour=if(!grouped) "#176B91" else NULL)
    if (grouped && f$geometry=="generic_interval_band") {
        plan$labs$caption <- paste(plan$labs$caption,"Grouped ribbons may overlap; fill identifies the series.",sep="\n")
    }
    if (f$geometry=="generic_line_interval") plan$labs$caption <- paste(plan$labs$caption,"Lines connect supplied knots; intervals apply at knots only.",sep="\n")
    if (any(.cp_generic_extra_fields %in% names(u))) {
        if (grouped) plan$reference_colour <- "#555555"
        plan$axis_limits <- list(x=u$x_limits,y=u$y_limits)
        for (a in c("h","v")) {
            vals <- u[[paste0(a,"_values")]]; labels <- u[[paste0(a,"_labels")]]
            if (!length(vals)) next
            field <- if(a=="h") "yintercept" else "xintercept"
            plan$references[[a]] <- vals
            plan$expected[[length(plan$expected)+1L]] <- stats::setNames(data.frame(vals),field)
            plan$geom_classes <- c(plan$geom_classes,if(a=="h") "GeomHline" else "GeomVline")
            id <- as.character(length(plan$expected))
            plan$reference_linetype[id] <- "dashed"
            if (grouped) plan$series_aesthetics <- c(plan$series_aesthetics,list(character()))
            if (!is.null(plan$mark_aesthetics)) plan$mark_aesthetics <- c(plan$mark_aesthetics,"colour")
            plan$labs$caption <- paste(c(plan$labs$caption,paste0(if(a=="h") "Horizontal" else "Vertical"," dashed reference: ",labels," = ",vapply(vals,function(z) { a <- sprintf("%.15g",z); if(as.double(a)==z) a else sprintf("%.17g",z) },character(1)))),collapse="\n")
        }
    }
    if (!is.null(u$linear_label)) {
        plan$references$linear <- list(intercept=u$linear_intercept,slope=u$linear_slope)
        plan$expected[[length(plan$expected)+1L]] <- data.frame(intercept=u$linear_intercept,slope=u$linear_slope)
        plan$geom_classes <- c(plan$geom_classes,"GeomAbline")
        plan$reference_linetype[as.character(length(plan$expected))] <- "dashed"
        if(grouped) plan$series_aesthetics <- c(plan$series_aesthetics,list(character()))
        if(!is.null(plan$mark_aesthetics)) plan$mark_aesthetics <- c(plan$mark_aesthetics,"colour")
        plan$labs$caption <- paste(plan$labs$caption,paste0("Dashed linear reference: ",u$linear_label,
            "; intercept=",sprintf("%.17g",u$linear_intercept),"; slope=",sprintf("%.17g",u$linear_slope)),sep="\n")
    }
    plan
}
