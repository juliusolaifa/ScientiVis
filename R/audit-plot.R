# The supported contract is for built bindings and declared labels, NOT rendered visibility.
.cp_layer_check <- function(actual, expected, id) {
    if (!is.data.frame(actual) || !all(names(expected) %in% names(actual)) || !"PANEL" %in% names(actual))
        return(.cp_check(id, "UNVERIFIED", "Required built-layer fields unavailable"))
    if (nrow(actual) != nrow(expected) || anyNA(actual$PANEL) || any(as.character(actual$PANEL) != "1"))
        return(.cp_check(id, "FAIL", "Record multiplicity or panel assignment differs"))
    a <- actual[names(expected)]
    # Strip ggplot2 position vector attributes; compare exact stored values by keyed tuples.
    for (n in names(expected)) {
        if (!is.numeric(a[[n]])) return(.cp_check(id, "UNVERIFIED", "Unsupported built numeric field"))
        a[[n]] <- as.double(a[[n]])
        expected[[n]] <- as.double(expected[[n]])
    }
    if (anyNA(a)) return(.cp_check(id, "FAIL", "Required built value missing"))
    order_rows <- function(x) do.call(order, c(unname(as.list(x)), list(method = "radix")))
    a <- a[order_rows(a), , drop = FALSE]; b <- expected[order_rows(expected), , drop = FALSE]
    rownames(a) <- rownames(b) <- NULL
    if (!identical(a, b)) return(.cp_check(id, "FAIL", "Built numeric bindings differ from authoritative tuples"))
    .cp_check(id, "PASS", "Built numerical tuples and multiplicity agree")
}
.cp_guide_check <- function(built, aesthetic, values, labels, encoded = NULL) {
    id <- paste0("guide.", aesthetic)
    g <- tryCatch(ggplot2::get_guide_data(built, aesthetic), error = identity)
    if (inherits(g, "error")) return(.cp_check(id, "UNVERIFIED", conditionMessage(g)))
    if (!is.data.frame(g) || !all(c(".value", ".label") %in% names(g)))
        return(.cp_check(id, "UNVERIFIED", "Guide keys unavailable or ambiguous"))
    keys <- as.character(g$.value); wanted <- as.character(values)
    if (anyDuplicated(keys) || !setequal(keys, wanted)) return(.cp_check(id, "FAIL", "Guide identifiers differ"))
    idx <- match(wanted, keys)
    if (!identical(unname(as.character(g$.label[idx])), unname(as.character(labels))))
        return(.cp_check(id, "FAIL", "Guide labels differ"))
    if (!is.null(encoded)) {
        if (!aesthetic %in% names(g)) return(.cp_check(id, "UNVERIFIED", "Guide encoding unavailable"))
        if (!identical(unname(as.character(g[[aesthetic]][idx])), unname(as.character(encoded))))
            return(.cp_check(id, "FAIL", "Guide encoding differs"))
    }
    .cp_check(id, "PASS", "Guide key mapping agrees; rendered visibility not assessed")
}
.cp_plot_checks <- function(p, plan) {
    # Internal diagnostic for the registered construction only. Arbitrary external plots are not certified.
    warnings <- character()
    out <- tryCatch(withCallingHandlers({
        built <- ggplot2::ggplot_build(p)
        checks <- list()
        add <- function(x) checks[[length(checks) + 1L]] <<- x
        if (length(built$data) != length(plan$expected)) {
            add(.cp_check("layer_count", "FAIL", "Required template layer count differs"))
        } else {
            add(.cp_check("layer_count", "PASS", "Expected number of built layers"))
            if (!is.null(plan$geom_classes)) {
                for (i in seq_along(plan$geom_classes))
                    add(.cp_check(paste0("geometry.", i), if (inherits(p$layers[[i]]$geom, plan$geom_classes[[i]])) "PASS" else "FAIL", "Registered geometry class"))
            }
            for (i in seq_along(plan$expected))
                add(.cp_layer_check(built$data[[i]], plan$expected[[i]], paste0("layer.", i)))
            if (!is.null(plan$group_labels)) {
                n <- length(plan$group_labels)
                enc <- plan$encodings
                if (is.null(enc)) enc <- list(colour = .cp_curve_colours[seq_len(n)],
                    shape = .cp_curve_shapes[seq_len(n)], linetype = .cp_curve_lines[seq_len(n)])
                for (i in seq_along(plan$expected)) {
                    a <- built$data[[i]]
                    aesthetics <- if (is.null(plan$series_aesthetics)) c("colour", if (i == 1L) "linetype" else "shape") else plan$series_aesthetics[[i]]
                    if (!length(aesthetics)) next
                    if (!all(c("group", aesthetics) %in% names(a)) ||
                        anyNA(a$group) || any(!a$group %in% seq_len(n))) {
                        add(.cp_check(paste0("encoding.", i), "UNVERIFIED", "Series encoding unavailable"))
                    } else {
                        ok <- all(vapply(aesthetics, function(aes) identical(as.character(a[[aes]]),
                            unname(as.character(enc[[if(aes=="fill") "colour" else aes]][a$group]))), logical(1)))
                        add(.cp_check(paste0("encoding.", i), if (ok) "PASS" else "FAIL", "Compare built series encodings"))
                    }
                }
            }
        }
        if (!is.null(plan$mark_colour) && is.null(plan$group_labels) && length(built$data) == length(plan$expected)) {
            for (i in seq_along(built$data)) {
                a <- built$data[[i]]
                aes <- if (is.null(plan$mark_aesthetics)) "colour" else plan$mark_aesthetics[[i]]
                ok <- aes %in% names(a) && nrow(a) > 0L &&
                    isTRUE(all(as.character(a[[aes]]) == plan$mark_colour))
                add(.cp_check(paste0("mark_colour.", i), if (ok) "PASS" else "FAIL", "Compare fixed mark colour"))
            }
        }
        if (length(built$data) == length(plan$expected) && !is.null(plan$ordered_layers)) {
            for (i in plan$ordered_layers) {
                a <- built$data[[i]]
                fields <- if (is.null(plan$ordered_fields)) "x" else plan$ordered_fields
                ok <- all(fields %in% names(a)) && all(vapply(fields, function(field)
                    identical(as.double(a[[field]]), as.double(plan$expected[[i]][[field]])), logical(1)))
                add(.cp_check(paste0("order.", i), if (ok) "PASS" else "FAIL", "Ordered numeric knots agree"))
            }
        }
        if (!is.null(plan$probability_axis)) {
            scale <- p$scales$get_scales(plan$probability_axis)
            ok <- !is.null(scale) && identical(as.double(scale$limits), c(0, 1))
            add(.cp_check("probability_limits", if (ok) "PASS" else "FAIL", "Registered probability limits"))
        }
        for (a in names(plan$axis_limits)) if(length(plan$axis_limits[[a]])) {
            scale <- p$scales$get_scales(a)
            ok <- !is.null(scale) && identical(as.double(scale$limits),plan$axis_limits[[a]])
            add(.cp_check(paste0("axis_limits.",a),if(ok) "PASS" else "FAIL","Explicit axis limits agree"))
        }
        if (!is.null(plan$reference_linetype) && length(built$data) == length(plan$expected)) {
            for (id in names(plan$reference_linetype)) {
                a <- built$data[[as.integer(id)]]
                ok <- "linetype" %in% names(a) && nrow(a) > 0L && isTRUE(all(as.character(a$linetype) == plan$reference_linetype[[id]]))
                add(.cp_check(paste0("reference_linetype.", id), if (ok) "PASS" else "FAIL", "Declared reference line style"))
                if(length(plan$references)) {
                    colour <- if(!is.null(plan$reference_colour)) plan$reference_colour else if(!is.null(plan$mark_colour)) plan$mark_colour else "#176B91"
                    ok <- "colour" %in% names(a) && isTRUE(all(as.character(a$colour)==colour))
                    add(.cp_check(paste0("reference_colour.",id),if(ok) "PASS" else "FAIL","Declared reference line colour"))
                }
            }
        }
        labs <- ggplot2::get_labs(p)
        for (nm in names(plan$labs)) {
            ok <- identical(labs[[nm]], plan$labs[[nm]])
            add(.cp_check(paste0("label.", nm), if (ok) "PASS" else "FAIL", "Compare declared template label"))
        }
        for (a in names(plan$generic_axes)) {
            g <- plan$generic_axes[[a]]
            if (!is.null(g)) add(.cp_guide_check(built,a,g$breaks,g$labels))
        }
        if (!is.null(plan$category_limits)) {
            sc <- p$scales$get_scales(plan$categorical)
            add(.cp_check("category_limits",if(!is.null(sc)&&identical(as.double(sc$limits),plan$category_limits)) "PASS" else "FAIL","Declared category range"))
        }
        if (!is.null(plan$categorical)) add(.cp_guide_check(built, plan$categorical, plan$breaks, plan$labels))
        if (!is.null(plan$group_labels)) {
            ids <- seq_along(plan$group_labels)
            add(.cp_guide_check(built, "colour", ids, plan$group_labels, if (is.null(plan$encodings)) .cp_curve_colours[ids] else unname(plan$encodings$colour)))
            # The merged guide should expose colour; shape and linetype are also checked in built layers.
        }
        do.call(rbind, checks)
    }, warning = function(w) {
        warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning")
    }), error = function(e) .cp_check("build", "UNVERIFIED", conditionMessage(e)))
    if (length(warnings)) out <- rbind(out, .cp_check("build_warning", "UNVERIFIED", paste(unique(warnings), collapse = "; ")))
    out
}
.cp_figure_audit <- function(checks, contract, scope) {
    a <- .cp_audit(checks, contract, scope)
    a$limitations <- c("Registered package-generated template only; no arbitrary edited ggplot verification.",
        "Specification checks cover built numeric bindings, declared labels and selected guide keys, not visibility, clipping, perceptual quality or audience interpretation.",
        "No underlying scientific validity guarantee. Exact stored binary64 comparisons; curve x coordinates are parsed decimal strings.")
    if (identical(contract$domain, "scientific_data")) a$limitations[3L] <- "Generic coordinate binding only; no underlying scientific validity guarantee. Exact stored numeric comparisons and explicit category mappings."
    a
}
audit_plot <- function(figure, scope = "specification") {
    f <- .cp_validate_figure(figure)
    scope <- .cp_choice(scope, c("specification", "artifact"), "scope")
    content <- audit_result(f$result, f$contract)
    checks <- content$checks; checks$id <- paste0("content.", checks$id)
    if (content$status == "FAIL") {
        checks <- rbind(checks, .cp_check("bindings", "UNVERIFIED", "Plot generation refused for failed content"))
    } else if (f$contract$version != "1.0" || f$contract$domain != f$result$domain) {
        checks <- rbind(checks, .cp_check("bindings", "UNVERIFIED", "Unsupported content contract"))
    } else {
        plan <- .cp_plan(f)
        if (!plan$ready) checks <- rbind(checks, .cp_check("bindings", "UNVERIFIED", "Plotted quantities unavailable or undefined"))
        else checks <- rbind(checks, .cp_plot_checks(.cp_make_plot(f, plan), plan))
    }
    if (scope == "artifact") checks <- rbind(checks, .cp_check("artifact", "UNVERIFIED", "Artifact verification not implemented"))
    .cp_figure_audit(checks, f$contract, scope)
}
compare_semantics <- function(figure_a, figure_b, scope = "specification") {
    a <- .cp_validate_figure(figure_a); b <- .cp_validate_figure(figure_b)
    scope <- .cp_choice(scope, c("specification", "artifact"), "scope")
    if (!identical(a$contract, b$contract)) return(.cp_figure_audit(
        .cp_check("contract", "UNVERIFIED", "No common contract"), a$contract, paste0(scope, "_comparison")))
    ac <- audit_plot(a, scope)$checks; ac$id <- paste0("first.", ac$id)
    bc <- audit_plot(b, scope)$checks; bc$id <- paste0("second.", bc$id)
    cc <- compare_results(a$result, b$result, a$contract)$checks; cc$id <- paste0("compare.", cc$id)
    # A reliability plot communicates a different primary measure, even with the same underlying counts.
    # A curve adds explicit indexing/grouping; do not identify it with an unordered comparison.
    role <- function(f) if (f$geometry %in% c("point_interval", "forest")) "interval" else f$geometry
    same <- identical(role(a), role(b)) && identical(a$x_key, b$x_key) && identical(a$group_key, b$group_key)
    binding <- .cp_check("compare.purpose", if (same) "PASS" else "UNVERIFIED", "Common registered graphical purpose required")
    .cp_figure_audit(rbind(ac, bc, cc, binding), a$contract, paste0(scope, "_comparison"))
}
