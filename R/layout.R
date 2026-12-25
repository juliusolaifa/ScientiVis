# CP3E: opt-in presentation refinement; no change to the original constructors.
# Replace only single spaces between non-whitespace characters by newlines.
.cp_wrap_line <- function(s, limit) {
    out <- character()
    while (nchar(s, type = "chars") > limit) {
        pos <- gregexpr("(?<=\\S) (?=\\S)", s, perl = TRUE)[[1L]]
        if (pos[1L] < 0L) break
        eligible <- pos[pos <= limit]
        cut <- if (length(eligible)) max(eligible) else pos[1L]
        out <- c(out, substr(s, 1L, cut - 1L))
        s <- substring(s, cut + 1L)
    }
    paste(c(out, s), collapse = "\n")
}
.cp_wrap_label <- function(s, limit) {
    # Sentinel preserves trailing empty lines; existing newlines are never removed.
    lines <- strsplit(paste0(s, "\n."), "\n", fixed = TRUE)[[1L]]
    paste(vapply(lines[-length(lines)], .cp_wrap_line, character(1), limit = limit), collapse = "\n")
}
.cp_wrap_equivalent <- function(a, b) {
    identical(gsub("\n", " ", a, fixed = TRUE), gsub("\n", " ", b, fixed = TRUE))
}
.cp_layout_input <- function(figure, profile) {
    if (inherits(figure, "cp_presentation")) {
        x <- .cp_validate_presentation(figure)
        if (!is.null(profile) && !identical(.cp_validate_profile(profile), x$profile))
            .cp_error("Profile is fixed by presentation")
        list(plot = render_plot(x), plan = .cp_presentation_plan(x), profile = x$profile,
            source = audit_presentation(x, if (x$caption == "compact") "bundle" else "specification"),
            companion_required = x$caption == "compact",
            wrap_caption = x$caption == "compact" || x$figure$result$domain %in% c("estimation", "hypothesis", "reference_comparison", "scientific_data", "distribution", "relationship", "comparison"))
    } else {
        f <- .cp_validate_figure(figure)
        pr <- .cp_validate_profile(if (is.null(profile)) "journal_double" else profile)
        list(plot = render_plot(f, pr), plan = .cp_plan(f), profile = pr,
            source = audit_plot(f), companion_required = FALSE, wrap_caption = f$result$domain %in% c("estimation", "hypothesis", "reference_comparison", "scientific_data", "distribution", "relationship", "comparison"))
    }
}
.cp_refine_input <- function(x) {
    pr <- x$profile; p <- x$plot; plan <- x$plan
    # Character budgets are conservative heuristics, not glyph-metric guarantees.
    # Physical width and base font determine horizontal budget; the vertical
    # title targets 35% of page height. No automatic font shrinkage.
    limits <- c(title = max(8, floor(.84 * pr$width * 72 / (1.65 * pr$base_size * .68))),
        x = max(8, floor(.72 * pr$width * 72 / (pr$base_size * .68))),
        y = max(8, floor(.35 * pr$height * 72 / (pr$base_size * .68))),
        caption = max(12, floor(.88 * pr$width * 72 / (pr$caption_size * .68))))
    # Full simulation captions are stress cases: wrapping every accounting
    # row can consume all panel space. Retain them verbatim and flag overflow.
    if (!x$wrap_caption) limits <- limits[names(limits) != "caption"]
    labs <- plan$labs
    for (nm in names(limits)) {
        z <- .cp_wrap_label(labs[[nm]], limits[[nm]])
        if (!.cp_wrap_equivalent(labs[[nm]], z)) .cp_error("Non-preserving label wrap")
        labs[[nm]] <- z
    }
    # Compact whitespace, not font sizes or statistical layer aesthetics.
    p <- p + do.call(ggplot2::labs, labs) + ggplot2::theme(
        plot.title = ggplot2::element_text(margin = ggplot2::margin(b = 3)),
        plot.caption = ggplot2::element_text(margin = ggplot2::margin(t = 3)),
        legend.margin = ggplot2::margin(0, 0, 0, 0),
        legend.box.margin = ggplot2::margin(0, 0, 0, 0),
        legend.box.spacing = grid::unit(2, "bigpts"),
        legend.spacing.x = grid::unit(2, "bigpts"),
        legend.spacing.y = grid::unit(2, "bigpts"))
    plan$labs <- labs
    x$plot <- p; x$plan <- plan; x
}
refine_plot <- function(figure, profile = NULL) {
    .cp_refine_input(.cp_layout_input(figure, profile))$plot
}
.cp_layout_row <- function(id, status, measured = NA_real_, required = NA_real_, detail = "") {
    data.frame(id = id, status = status, measured = measured, required = required,
        detail = detail, stringsAsFactors = FALSE)
}
.cp_layout_text <- function(g) {
    if (inherits(g, "text")) return(list(g))
    if (inherits(g, "gTree") && length(g$children))
        return(unlist(lapply(as.list(g$children), .cp_layout_text), recursive = FALSE))
    list()
}
# gtable encodes child viewport coordinates in t-r-b-l order, not t-l-b-r.
# See gtable R/grid.R vpname(); avoid a call to its unexported function.
.cp_layout_cell_name <- function(z) {
    paste0(z$name, ".", z$t, "-", z$r, "-", z$b, "-", z$l)
}
.cp_layout_screen <- function(p, pr, min_panel_height, min_panel_width) {
    # Device-specific layout screening, not pixel or PDF artifact inspection.
    file <- tempfile(fileext = ".pdf")
    old <- grDevices::dev.cur()
    grDevices::pdf(file, width = pr$width, height = pr$height)
    device <- grDevices::dev.cur()
    on.exit({
        if (device %in% grDevices::dev.list()) grDevices::dev.off(device)
        if (old > 1L && old %in% grDevices::dev.list()) grDevices::dev.set(old)
        unlink(file)
    }, add = TRUE)
    gt <- ggplot2::ggplotGrob(p)
    grid::grid.newpage(); grid::grid.draw(gt); grid::grid.force()
    # gtable cell names are generated from the recorded layout coordinates.
    cell <- function(i) {
        z <- gt$layout[i, ]
        vp <- .cp_layout_cell_name(z)
        grid::upViewport(0); grid::seekViewport(vp)
        c(width = grid::convertWidth(grid::unit(1, "npc"), "bigpts", valueOnly = TRUE),
          height = grid::convertHeight(grid::unit(1, "npc"), "bigpts", valueOnly = TRUE))
    }
    panel <- which(gt$layout$name == "panel")
    if (length(panel) != 1L) .cp_error("Expected one supported panel")
    dims <- cell(panel)
    if (any(!is.finite(dims))) .cp_error("Nonfinite panel dimensions")
    rows <- list()
    add <- function(x) rows[[length(rows)+1L]] <<- x
    for (axis in c("height", "width")) {
        fraction <- dims[[axis]] / (pr[[axis]] * 72)
        required <- if (axis == "height") min_panel_height else min_panel_width
        add(.cp_layout_row(paste0("panel.", axis), if (fraction >= required) "SCREEN_PASS" else "FLAG",
            fraction, required, "Fraction of native page dimension; engineering screen, not a visibility criterion"))
    }
    # Text extent vs cell span; does not prove non-overlap or exact glyph containment.
    specs <- list(title = c("title", "width"), caption = c("caption", "width"),
        x = c("xlab-b", "width"), y = c("ylab-l", "height"))
    for (nm in names(specs)) {
        spec <- specs[[nm]]; i <- which(gt$layout$name == spec[1L])
        if (length(i) != 1L) {
            add(.cp_layout_row(paste0("text.", nm), "UNVERIFIED", detail = "Expected label cell unavailable")); next
        }
        texts <- .cp_layout_text(gt$grobs[[i]])
        if (length(texts) != 1L) {
            add(.cp_layout_row(paste0("text.", nm), "UNVERIFIED", detail = "Expected single text grob unavailable")); next
        }
        avail <- cell(i)[[spec[2L]]]
        g <- texts[[1L]]
        actual <- if (spec[2L] == "width") grid::convertWidth(grid::grobWidth(g), "bigpts", valueOnly = TRUE) else
            grid::convertHeight(grid::grobHeight(g), "bigpts", valueOnly = TRUE)
        if (length(actual) != 1L || !is.finite(actual) || actual < 0 || !is.finite(avail)) {
            add(.cp_layout_row(paste0("text.", nm), "UNVERIFIED", detail = "Text extent unavailable")); next
        }
        # Allow one PDF point as conservative measurement margin, not a tolerance for passing overflow.
        add(.cp_layout_row(paste0("text.", nm), if (actual + 1 <= avail) "SCREEN_PASS" else "FLAG",
            actual + 1, avail, "Required text extent including 1 big-point margin versus allocated cell span (big points)"))
    }
    grid::upViewport(0)
    do.call(rbind, rows)
}
.cp_layout_fraction <- function(x, name) .cp_profile_number(x, name, 1)
layout_diagnostics <- function(figure, profile = NULL, refined = TRUE,
                               min_panel_height = .35, min_panel_width = .45) {
    if (!identical(refined, TRUE) && !identical(refined, FALSE)) .cp_error("refined must be TRUE or FALSE")
    min_panel_height <- .cp_layout_fraction(min_panel_height, "min_panel_height")
    min_panel_width <- .cp_layout_fraction(min_panel_width, "min_panel_width")
    x <- .cp_layout_input(figure, profile)
    if (refined) x <- .cp_refine_input(x)
    checks <- .cp_plot_checks(x$plot, x$plan)
    binding <- .cp_logic(c(x$source$status, checks$status))
    warnings <- character()
    screen <- tryCatch(withCallingHandlers(.cp_layout_screen(x$plot, x$profile, min_panel_height, min_panel_width),
        warning = function(w) { warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning") }),
        error = function(e) .cp_layout_row("device", "UNVERIFIED", detail = conditionMessage(e)))
    if (length(warnings)) screen <- rbind(screen, .cp_layout_row("device.warning", "UNVERIFIED", detail = paste(unique(warnings), collapse = "; ")))
    status <- if (any(screen$status == "FLAG")) "FLAG" else if (all(screen$status == "SCREEN_PASS")) "SCREEN_PASS" else "UNVERIFIED"
    list(status = status, binding_status = binding, binding_checks = checks,
        source_scope = x$source$scope, companion_required = x$companion_required,
        checks = screen, refined = refined, profile = x$profile,
        artifact_status = "UNVERIFIED", limitations = c(
            "Native-size temporary PDF device; not an audit of exported bytes.",
            "Engineering panel fraction and label extent screens only; no general clipping, occlusion, tick/legend overlap or accessibility guarantee.",
            "No automatic font shrinkage, statistical label deletion, or accounting channel change.",
            "Compact presentations still require the complete accounting companion."))
}
