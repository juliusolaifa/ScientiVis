# CP2B: declarative, package-owned templates; no stored mutable ggplot.
scientific_plot <- function(result, geometry = NULL, contract = NULL,
                            x_key = NULL, group_key = NULL) {
    r <- .cp_validate_result(result)
    if (r$domain == "continuous_simulation") .cp_error("Continuous simulation plotting is not registered in CP4D; use content audits or await the CP5 plotting library")
    if (r$domain == "prediction") .cp_error("Prediction plotting is not registered in CP4E; use content audits or await CP5")
    if (r$domain %in% c("model_comparison","computation")) .cp_error("Model and computation plotting is not registered in CP4F; use content audits or await CP5")
    k <- .cp_validate_contract(contract, r$domain)
    if (is.null(geometry)) geometry <- switch(r$domain, estimation = "point_interval", simulation = "point",
        comparison = paste0("comparison_",r$uncertainty$kind), relationship = .cp_relationship_geometry(r), distribution = paste0("distribution_",r$uncertainty$kind), reference_comparison = r$uncertainty$kind, hypothesis = "p_value", scientific_data = if (r$uncertainty$bounds == "yes") "generic_point_interval" else "generic_point")
    geometry <- .cp_choice(geometry, switch(r$domain, estimation = c("point_interval", "forest", "grouped_interval", "interval_band"),
        simulation = c("point", "line_point", "reliability"), hypothesis = "p_value", reference_comparison = r$uncertainty$kind,
        comparison = paste0("comparison_",r$uncertainty$kind), relationship = .cp_relationship_geometry(r), distribution = paste0("distribution_",r$uncertainty$kind), scientific_data = c("generic_point", "generic_line_point", "generic_point_interval", "generic_interval_band", "generic_line_interval")), "geometry")
    if (r$domain == "scientific_data") .cp_generic_geometry(r, geometry)
    if (geometry == "grouped_interval") {
        x_key <- .cp_choice(x_key, r$key, "x_key")
        group_key <- .cp_choice(group_key, setdiff(r$key, x_key), "group_key")
        if (!setequal(r$key, c(x_key, group_key))) .cp_error("Grouped interval keys must be exactly x_key and group_key")
        .cp_interval_index(r$records, x_key, group_key)
    } else if (geometry == "interval_band") {
        x_key <- .cp_choice(x_key, r$key, "x_key")
        if (!is.null(group_key) || !setequal(r$key, x_key)) .cp_error("Interval band requires a single numeric x_key and no group_key")
        .cp_curve_index(r$records, x_key, NULL)
    } else if (geometry == "line_point") {
        x_key <- .cp_choice(x_key, r$key, "x_key")
        if (!is.null(group_key)) group_key <- .cp_choice(group_key, setdiff(r$key, x_key), "group_key")
        if (!setequal(r$key, c(x_key, group_key))) .cp_error("Curve keys must be exactly x_key and optional group_key")
        .cp_curve_index(r$records, x_key, group_key)
    } else if (!is.null(x_key) || !is.null(group_key)) .cp_error("Index keys apply only to registered grouped or curve geometries")
    structure(list(schema_version = "1.0", result = r, contract = k,
        geometry = geometry, x_key = x_key, group_key = group_key), class = "cp_figure")
}
.cp_validate_figure <- function(x) {
    if (!identical(class(x), "cp_figure")) .cp_error("Expected cp_figure")
    .cp_names(x, c("schema_version", "result", "contract", "geometry", "x_key", "group_key"), "figure")
    y <- scientific_plot(x$result, x$geometry, x$contract, x$x_key, x$group_key)
    if (!identical(x, y)) .cp_error("Figure is not in validated constructor form")
    y
}
.cp_curve_index <- function(records, x_key, group_key) {
    raw <- records[[x_key]]
    if (any(!grepl("^[+-]?([0-9]+(\\.[0-9]*)?|\\.[0-9]+)([eE][+-]?[0-9]+)?$", raw)))
        .cp_error("Curve x_key must contain finite decimal numeric strings")
    x <- suppressWarnings(as.double(raw))
    if (any(!is.finite(x))) .cp_error("Curve x values must be finite")
    group <- if (is.null(group_key)) rep("Series", length(x)) else records[[group_key]]
    levels <- sort(unique(group), method = "radix")
    if (anyDuplicated(data.frame(group = group, x = x))) .cp_error("Duplicate numeric x within curve group")
    # Prevent distinct stored x identifiers collapsing to the same numeric coordinate.
    if (anyDuplicated(unique(data.frame(raw = raw, x = x))$x))
        .cp_error("Distinct x identifiers collapse to the same numeric value")
    if (any(table(group) < 2L)) .cp_error("Every curve group needs at least two coordinates")
    if (length(levels) > 6L) .cp_error("CP2B supports at most six curve groups")
    list(x = x, group = match(group, levels), labels = levels)
}
.cp_key_labels <- function(d, keys) {
    if (length(keys) == 1L) return(d[[keys]])
    fields <- lapply(keys, function(k) paste0(encodeString(k, quote = '"'), "=", encodeString(d[[k]], quote = '"')))
    do.call(paste, c(fields, list(sep = "; ")))
}
.cp_known_text <- function(x) if (is.na(x)) "[unknown]" else x
.cp_counts <- function(x) sprintf("%.0f", x)
.cp_uncertainty_label <- function(u) {
    type <- if (is.na(u$type)) "[unknown interval type]" else gsub("_", " ", u$type, fixed = TRUE)
    level <- if (is.na(u$level)) "[unknown level]" else {
        pct <- format(u$level * 100, digits = 15, trim = TRUE, decimal.mark = ".")
        # Avoid rounding a nontrivial level to 0 or 100; ordinary labels are display-precision only.
        if (as.double(pct) <= 0 || as.double(pct) >= 100) paste0("level=", sprintf("%.17g", u$level))
        else paste0(pct, "%")
    }
    paste(level, type, "| scope:", .cp_known_text(u$scope), "| construction:", .cp_known_text(u$construction))
}
.cp_plan <- function(f) {
    r <- f$result; d <- .cp_canonical(r)$records
    labels <- .cp_key_labels(d, sort(r$key, method = "radix"))
    idx <- as.double(seq_len(nrow(d)))
    title <- .cp_known_text(r$metadata$target)
    context <- paste("Context:", .cp_known_text(r$metadata$context), "| Method:", .cp_known_text(r$metadata$method))
    if (r$domain == "comparison") return(.cp_comparison_plan(f))
    if (r$domain == "relationship") return(.cp_relationship_plan(f))
    if (r$domain == "distribution") return(.cp_distribution_plan(f,d))
    if (r$domain == "scientific_data") return(.cp_generic_plan(f,d))
    if (r$domain == "hypothesis") return(.cp_hypothesis_plot_plan(f, d, title, context))
    if (r$domain == "reference_comparison") return(.cp_reference_plan(f, d, title, context))
    if (r$domain == "estimation") {
        if (f$geometry %in% c("grouped_interval", "interval_band")) return(.cp_estimation_plan(f, d, title, context))
        value_label <- paste0(title, " (", .cp_known_text(r$metadata$unit), ")")
        horizontal <- f$geometry == "forest"
        caption <- paste(.cp_uncertainty_label(r$uncertainty), context, sep = "\n")
        data <- data.frame(index = idx, value = d$estimate, lo = d$lower, hi = d$upper)
        layers <- if (horizontal) list(data.frame(x = d$estimate, y = idx), data.frame(xmin = d$lower, xmax = d$upper, y = idx)) else
            list(data.frame(x = idx, y = d$estimate), data.frame(x = idx, ymin = d$lower, ymax = d$upper))
        return(list(data = data, expected = layers, ready = !anyNA(data), labels = labels,
            group_labels = NULL, categorical = if (horizontal) "y" else "x", breaks = idx,
            labs = list(title = title, x = if (horizontal) value_label else "Record",
                y = if (horizontal) "Record" else value_label, caption = caption)))
    }
    missing <- d$eligible - d$observed
    count_text <- paste0(labels, ": events=", .cp_counts(d$events), ", observed=", .cp_counts(d$observed),
        ", eligible=", .cp_counts(d$eligible), ", missing=", .cp_counts(missing))
    rate_label <- if (r$denominator == "observed") "Events per observed outcome" else "Observed events per eligible replication"
    value <- d$rate
    if (f$geometry == "reliability") {
        value <- ifelse(d$eligible > 0, missing / d$eligible, NA_real_)
        rate_label <- "Missing outcomes per eligible replication"
    }
    caption <- paste(c(context, paste("Reported rate denominator:", r$denominator), count_text), collapse = "\n")
    if (f$geometry == "line_point") {
        ci <- .cp_curve_index(d, f$x_key, f$group_key)
        data <- data.frame(x = ci$x, value = value, series = factor(ci$group, levels = seq_along(ci$labels)))
        expected <- data.frame(x = ci$x, y = value, group = as.double(ci$group))
        return(list(data = data, expected = list(expected, expected), ready = !anyNA(value), labels = NULL,
            group_labels = ci$labels, categorical = NULL, breaks = NULL,
            labs = list(title = title, x = f$x_key, y = rate_label, caption = caption,
                colour = if (is.null(f$group_key)) "Series" else f$group_key,
                shape = if (is.null(f$group_key)) "Series" else f$group_key,
                linetype = if (is.null(f$group_key)) "Series" else f$group_key)))
    }
    data <- data.frame(index = idx, value = value)
    list(data = data, expected = list(data.frame(x = idx, y = value)), ready = !anyNA(value),
        labels = labels, group_labels = NULL, categorical = "x", breaks = idx,
        labs = list(title = title, x = "Record", y = rate_label, caption = caption))
}
