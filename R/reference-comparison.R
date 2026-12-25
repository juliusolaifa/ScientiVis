# CP5B: supplied distribution-comparison coordinates, not a fitted reference law.
# CDF first/second are F(x-) and F(x). QQ first/second are reference and empirical quantiles.
reference_comparison_result <- function(data, key, coordinate, first, second,
                                        kind, target, statistic_name, reference_name,
                                        context = NA_character_, method = NA_character_,
                                        provenance = NA_character_) {
    kind <- .cp_choice(kind, c("cdf", "qq"), "kind")
    d <- .cp_records(data, key, list(coordinate = coordinate, first = first, second = second))
    if (anyNA(d[c("coordinate", "first", "second")])) .cp_error("Reference comparison coordinates must be complete")
    ref <- .cp_text(reference_name, "reference_name", FALSE)
    if (kind == "cdf") {
        if (!"series" %in% key || !setequal(d$series, c("empirical", "reference")))
            .cp_error("CDF keys must include series with empirical and reference records")
        if (ref == "Empirical") .cp_error("Reference label must distinguish the empirical series")
        if (any(d$first < 0 | d$second > 1 | d$first > d$second)) .cp_error("CDF limits must satisfy 0 <= first <= second <= 1")
        for (s in c("empirical", "reference")) {
            q <- d[d$series == s, , drop = FALSE]; q <- q[order(q$coordinate), , drop = FALSE]
            n <- nrow(q)
            if (n < 2L || anyDuplicated(q$coordinate)) .cp_error("Each CDF series needs distinct numeric coordinates and at least two knots")
            if (any(q$second[-n] > q$first[-1L])) .cp_error("CDF knots must be nondecreasing")
            if (s == "empirical" && (q$first[1L] != 0 || q$second[n] != 1 ||
                any(q$second[-n] != q$first[-1L]))) .cp_error("Empirical CDF must include all jumps from zero to one with constant between-knot values")
        }
        # The grid endpoints must be shared to make the comparison window explicit.
        if (!identical(range(d$coordinate[d$series == "empirical"]), range(d$coordinate[d$series == "reference"])))
            .cp_error("CDF series must share the plotted domain endpoints")
    } else {
        if (any(d$coordinate <= 0 | d$coordinate >= 1) || anyDuplicated(d$coordinate))
            .cp_error("QQ probabilities must be distinct and strictly between zero and one")
        q <- d[order(d$coordinate), , drop = FALSE]
        if (nrow(q) < 2L || any(diff(q$first) < 0 | diff(q$second) < 0)) .cp_error("QQ requires at least two ordered, nondecreasing quantile pairs")
    }
    .cp_new_result("reference_comparison", d, key,
        .cp_target(target, "statistic", context, method),
        list(kind = kind, statistic_name = .cp_text(statistic_name, "statistic_name"), reference_name = ref), NULL, provenance)
}

.cp_reference_checks <- function(r) {
    lapply(names(r$uncertainty), function(n) .cp_available(r$uncertainty[[n]], paste0("reference.", n)))
}

.cp_hypothesis_plot_plan <- function(f, d, title, context) {
    u <- f$result$uncertainty
    p <- d[[if (u$decision_basis == "raw") "p_raw" else "p_adjusted"]]
    idx <- as.double(seq_len(nrow(d)))
    labels <- .cp_key_labels(d, sort(f$result$key, method = "radix"))
    alpha_label <- if (is.na(u$alpha)) "[unknown]" else format(u$alpha, digits = 15, trim = TRUE, decimal.mark = ".")
    caption <- paste(context, paste("Calibration:", .cp_known_text(u$calibration)),
        paste("Adjustment:", u$adjustment, "| Decision basis:", u$decision_basis, "| alpha:", alpha_label),
        if (u$adjustment == "none") "No multiplicity adjustment." else paste("Family:", .cp_known_text(u$family), "| Size:", if (is.na(u$family_size)) "[unknown]" else .cp_counts(u$family_size)),
        "Reject when the displayed p-value is <= alpha; no recalibration.", sep = "\n")
    list(data = data.frame(index = idx, value = p), expected = list(data.frame(x = p, y = idx), data.frame(xintercept = u$alpha)),
        ready = !anyNA(p) && !is.na(u$alpha), labels = labels, group_labels = NULL,
        categorical = "y", breaks = idx, mark_colour = "#176B91", reference_line = u$alpha,
        reference_linetype = list(`2` = "dashed"), probability_axis = "x", geom_classes = c("GeomPoint", "GeomVline"),
        labs = list(title = title, x = paste(u$decision_basis, "p-value"), y = "Hypothesis", caption = caption))
}

.cp_reference_plan <- function(f, d, title, context) {
    u <- f$result$uncertainty
    caption <- paste(context, paste("Statistic:", .cp_known_text(u$statistic_name), "| Reference:", u$reference_name), sep = "\n")
    if (u$kind == "qq") {
        q <- d[order(d$coordinate), , drop = FALSE]
        xy <- data.frame(x = q$first, y = q$second)
        return(list(data = xy, expected = list(xy, data.frame(slope = 1, intercept = 0)), ready = TRUE,
            labels = NULL, group_labels = NULL, categorical = NULL, breaks = NULL,
            mark_colour = "#176B91", reference_linetype = list(`2` = "dashed"),
            geom_classes = c("GeomPoint", "GeomAbline"),
            labs = list(title = title, x = paste("Reference quantile:", u$reference_name), y = "Empirical quantile",
                caption = paste(caption, "Supplied quantile pairs at declared probabilities; ties retained. Dashed line: equality.", sep = "\n"))))
    }
    groups <- c("empirical", "reference")
    q <- d[order(match(d$series, groups), d$coordinate), , drop = FALSE]
    g <- match(q$series, groups)
    # Explicit path vertices: each left-limit, then right-continuous value, including zero-size jumps.
    vertices <- data.frame(x = rep(q$coordinate, each = 2L), y = as.double(rbind(q$first, q$second)),
        series = factor(rep(g, each = 2L), levels = 1:2))
    points <- data.frame(x = q$coordinate, y = q$second, series = factor(g, levels = 1:2))
    expected <- function(z) data.frame(x = z$x, y = z$y, group = as.double(z$series))
    list(data = vertices, points = points, expected = list(expected(vertices), expected(points)), ready = TRUE,
        labels = NULL, group_labels = c("Empirical", u$reference_name), categorical = NULL, breaks = NULL,
        series_aesthetics = list(c("colour", "linetype"), c("colour", "shape")), ordered_layers = 1L,
        ordered_fields = c("x", "y", "group"), probability_axis = "y", geom_classes = c("GeomPath", "GeomPoint"),
        labs = list(title = title, x = .cp_known_text(u$statistic_name), y = "CDF", colour = "Distribution", shape = "Distribution", linetype = "Distribution",
            caption = paste(caption, "Vertical jumps: left limit to right value (points). Straight segments between supplied knots; no law certified.", sep = "\n")))
}
