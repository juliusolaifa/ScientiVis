# CP3D: registered structured presentation, not a mutable ggplot or artifact certificate.
present_plot <- function(figure, profile = "journal_double", appearance = "light",
                         palette = NULL, keys = NULL, caption = "full", cap_width = NULL) {
    f <- .cp_validate_figure(figure)
    pr <- .cp_validate_profile(profile)
    appearance <- .cp_choice(appearance, c("light", "warm", "dark", "monochrome"), "appearance")
    if (is.null(palette)) palette <- switch(appearance, dark = "dark", monochrome = "monochrome", "extended")
    palette <- .cp_choice(palette, .cp_categorical, "categorical palette")
    allowed <- switch(appearance, dark = "dark", monochrome = "monochrome", c("classic", "extended", "monochrome"))
    if (!palette %in% allowed) .cp_error("Palette incompatible with appearance")
    caption <- .cp_choice(caption, c("full", "compact"), "caption")
    if (caption == "compact" && f$result$domain != "simulation") .cp_error("Compact accounting applies to simulation figures only")
    plan <- .cp_plan(f)
    capabilities <- .cp_layer_capabilities(.cp_compile_layers(f$geometry, plan))
    if (length(capabilities$interval)) {
        limit <- if (length(capabilities$encodings)) .6/length(plan$group_labels) else 1
        if (is.null(cap_width)) cap_width <- min(.18, limit)
        cap_width <- .cp_profile_number(cap_width, "cap_width", limit)
        if(f$result$domain=="scientific_data") .cp_generic_caps_check(f,cap_width)
    } else if (!is.null(cap_width)) .cp_error("cap_width applies only to interval figures")
    if (length(capabilities$encodings)) {
        labels <- plan$group_labels
        if (is.null(keys)) keys <- labels
        keys <- .cp_palette_keys(keys)
        if (!all(labels %in% keys)) .cp_error("Palette registry omits required group identities")
        scientivis_encodings(keys, palette) # validate capacity, never recycle
    } else if (!is.null(keys)) .cp_error("keys apply only to registered group encodings")
    structure(list(schema_version = "1.0", figure = f, profile = pr, appearance = appearance,
        palette = palette, keys = keys, caption = caption, cap_width = cap_width), class = "cp_presentation")
}
.cp_validate_presentation <- function(x) {
    if (!identical(class(x), "cp_presentation")) .cp_error("Expected cp_presentation")
    .cp_names(x, c("schema_version", "figure", "profile", "appearance", "palette", "keys", "caption", "cap_width"), "presentation")
    y <- present_plot(x$figure, x$profile, x$appearance, x$palette, x$keys, x$caption, x$cap_width)
    if (!identical(x, y)) .cp_error("Presentation is not in validated constructor form")
    y
}
presentation_table <- function(presentation) {
    x <- .cp_validate_presentation(presentation)
    r <- x$figure$result
    if (r$domain != "simulation") .cp_error("Accounting table applies only to simulation results")
    d <- .cp_canonical(r)$records
    # Preserve all record keys, counts and rates, with explicit denominator metadata.
    # Reserved-column collisions prevented by cp_result schema; extra fields kept separate.
    list(records = d, missing = d$eligible - d$observed,
        denominator = r$denominator, metadata = r$metadata)
}
.cp_presentation_plan <- function(x) {
    f <- x$figure; plan <- .cp_plan(f)
    capabilities <- .cp_layer_capabilities(.cp_compile_layers(f$geometry, plan))
    if (length(capabilities$encodings)) {
        enc <- scientivis_encodings(x$keys, x$palette)
        plan$encodings <- lapply(enc, function(v) unname(v[plan$group_labels]))
    } else plan$mark_colour <- scientivis_palette(x$palette, 1L)[1L]
    if (length(plan$references) && !is.null(plan$group_labels)) plan$reference_colour <- if(x$appearance=="dark") "#E5E5E5" else "#555555"
    if (!is.null(x$cap_width)) {
        plan$cap_width <- x$cap_width
        # Verify cap extents in categorical coordinate units, not physical pixels.
        if (f$geometry == "forest") {
            plan$expected[[2L]]$ymin <- plan$breaks - x$cap_width/2
            plan$expected[[2L]]$ymax <- plan$breaks + x$cap_width/2
        } else {
            centers <- if (f$geometry %in% c("grouped_interval", "generic_point_interval", "generic_line_interval")) plan$data$x else plan$breaks
            j <- if(f$geometry=="generic_line_interval") 3L else 2L
            plan$expected[[j]]$xmin <- centers - x$cap_width/2
            plan$expected[[j]]$xmax <- centers + x$cap_width/2
        }
    }
    if (x$caption == "compact") {
        r <- f$result
        plan$labs$caption <- paste0("Context: ", .cp_known_text(r$metadata$context),
            "\nMethod: ", .cp_known_text(r$metadata$method),
            "\nRate denominator: ", r$denominator,
            "\nFull counts: accompanying table required.")
    }
    plan
}
.cp_render_presentation <- function(x) {
    f <- x$figure
    if (audit_result(f$result, f$contract)$status == "FAIL") .cp_error("Cannot render failed content")
    plan <- .cp_presentation_plan(x)
    if (!plan$ready) .cp_error("Required plotted values unavailable or undefined")
    .cp_apply_profile(.cp_make_plot(f, plan), x$profile, x$appearance)
}
# Bundle means the in-memory specification plus its derived table, NOT file delivery.
audit_presentation <- function(presentation, scope = "specification") {
    x <- .cp_validate_presentation(presentation); f <- x$figure
    scope <- .cp_choice(scope, c("specification", "bundle", "artifact"), "scope")
    base <- audit_plot(f, "specification")$checks
    base$id <- paste0("source.", base$id)
    extra <- if (any(base$status == "FAIL")) .cp_check("styled", "UNVERIFIED", "Source checks failed") else
        tryCatch(.cp_plot_checks(.cp_render_presentation(x), .cp_presentation_plan(x)),
            error = function(e) .cp_check("styled", "UNVERIFIED", conditionMessage(e)))
    extra$id <- paste0("presentation.", extra$id)
    checks <- rbind(base, extra)
    if (x$caption == "compact") {
        checks <- rbind(checks, .cp_check("communication.accounting", if (scope == "bundle") "PASS" else "UNVERIFIED",
            if (scope == "bundle") "In-memory derived accounting table is an explicit required companion; delivery not verified"
            else "Compact caption requires accompanying accounting table; standalone communication not verified"))
        # Recheck record alignment and arithmetic independently of the caption.
        tab <- presentation_table(x); r <- f$result; d <- .cp_canonical(r)$records
        ok <- identical(tab$records, d) && identical(tab$denominator, r$denominator) &&
            identical(tab$metadata, r$metadata) && identical(tab$missing, d$eligible - d$observed)
        checks <- rbind(checks, .cp_check("communication.table", if (ok) "PASS" else "FAIL", "Complete keyed accounting table agrees with source"))
    }
    if (scope == "artifact") checks <- rbind(checks, .cp_check("artifact", "UNVERIFIED", "No artifact verification or companion delivery verification"))
    a <- .cp_figure_audit(checks, f$contract, paste0("presentation_", scope))
    a$limitations <- c(a$limitations, "Bundle scope means the in-memory figure specification and derived table; not rendered file delivery.",
        "No contrast, legibility, occlusion or coincident-mark guarantee for this artifact.")
    a
}
