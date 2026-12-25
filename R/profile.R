# CP3C: destination-specific presentation; not artifact certification.
.cp_profile_presets <- list(
    journal_single = c(width = 3.5, height = 2.8, base_size = 9, point_size = 1.7,
        line_width = .5, caption_size = 8, margin_pt = 5, legend_key_mm = 5, dpi = 300),
    journal_double = c(width = 7, height = 4.5, base_size = 11, point_size = 2.3,
        line_width = .65, caption_size = 9, margin_pt = 9, legend_key_mm = 7, dpi = 300),
    presentation = c(width = 10, height = 5.625, base_size = 20, point_size = 4,
        line_width = 1.2, caption_size = 14, margin_pt = 12, legend_key_mm = 10, dpi = 150),
    poster = c(width = 14, height = 9, base_size = 24, point_size = 5,
        line_width = 1.5, caption_size = 17, margin_pt = 16, legend_key_mm = 12, dpi = 300),
    report = c(width = 7, height = 5, base_size = 12, point_size = 2.5,
        line_width = .75, caption_size = 10, margin_pt = 10, legend_key_mm = 8, dpi = 300))
.cp_profile_layouts <- c(journal_single = "compact", journal_double = "compact",
    presentation = "display", poster = "poster_grid", report = "framed")
plot_profiles <- function() names(.cp_profile_presets)
.cp_profile_number <- function(x, name, limit) {
    if (!typeof(x) %in% c("integer", "double") || is.object(x) || length(x) != 1L ||
        !is.null(dim(x)) || !is.finite(x) || x <= 0 || x > limit)
        .cp_error(paste0(name, " must be a finite positive numeric scalar <= ", limit))
    as.double(x)
}
plot_profile <- function(name = "journal_double", layout = NULL, width = NULL,
                         height = NULL, base_size = NULL, base_family = "sans",
                         point_size = NULL, line_width = NULL, caption_size = NULL,
                         margin_pt = NULL, legend_key_mm = NULL, dpi = NULL) {
    name <- .cp_choice(name, plot_profiles(), "name")
    if (is.null(layout)) layout <- unname(.cp_profile_layouts[[name]])
    layout <- .cp_choice(layout, scientivis_themes(), "layout")
    if (!is.character(base_family) || is.object(base_family) || length(base_family) != 1L ||
        !is.null(dim(base_family)) || is.na(base_family) || Encoding(base_family) == "bytes")
        .cp_error("base_family must be a character scalar")
    vals <- list(width = width, height = height, base_size = base_size,
        point_size = point_size, line_width = line_width, caption_size = caption_size,
        margin_pt = margin_pt, legend_key_mm = legend_key_mm, dpi = dpi)
    limits <- c(width = 50, height = 50, base_size = 100, point_size = 30,
        line_width = 20, caption_size = 100, margin_pt = 100, legend_key_mm = 50, dpi = 1200)
    for (k in names(vals)) {
        if (is.null(vals[[k]])) vals[[k]] <- .cp_profile_presets[[name]][[k]]
        vals[[k]] <- .cp_profile_number(vals[[k]], k, limits[[k]])
    }
    if (vals$dpi != floor(vals$dpi)) .cp_error("dpi must be a positive integer")
    structure(c(list(schema_version = "1.0", name = name, layout = layout,
        base_family = base_family), vals), class = "cp_profile")
}
.cp_validate_profile <- function(profile) {
    if (is.character(profile) && !is.object(profile)) return(plot_profile(profile))
    if (!identical(class(profile), "cp_profile")) .cp_error("Expected cp_profile or profile name")
    keys <- c("schema_version", "name", "layout", "base_family", names(.cp_profile_presets[[1L]]))
    .cp_names(profile, keys, "profile")
    if (!identical(profile$schema_version, "1.0")) .cp_error("Unsupported profile schema")
    validated <- do.call(plot_profile, unclass(profile)[setdiff(keys, "schema_version")])
    if (!identical(validated, profile)) .cp_error("Profile is not in validated constructor form")
    validated
}
render_plot <- function(figure, profile = "journal_double") {
    if (inherits(figure, "cp_presentation")) {
        x <- .cp_validate_presentation(figure)
        if (!missing(profile) && !identical(.cp_validate_profile(profile), x$profile))
            .cp_error("Profile is fixed by presentation; construct a new presentation to change it")
        return(.cp_render_presentation(x))
    }
    pr <- .cp_validate_profile(profile)
    if (inherits(figure, "cp_figure")) p <- as_ggplot(figure)
    else if (inherits(figure, "ggplot")) p <- figure
    else .cp_error("Expected cp_figure or ggplot")
    .cp_apply_profile(p, pr)
}
.cp_apply_profile <- function(p, pr, appearance = "native") {
    # Local theme defaults: mapped and fixed aesthetics are not explicitly overwritten.
    # Other existing theme settings may be replaced by the selected complete theme.
    p + theme_scientivis(pr$layout, pr$base_size, pr$base_family, appearance) + ggplot2::theme(
        geom = ggplot2::element_geom(pointsize = pr$point_size, linewidth = pr$line_width),
        plot.caption = ggplot2::element_text(size = pr$caption_size),
        plot.margin = ggplot2::margin(pr$margin_pt, pr$margin_pt, pr$margin_pt, pr$margin_pt),
        legend.key.width = grid::unit(pr$legend_key_mm, "mm"),
        legend.key.height = grid::unit(pr$legend_key_mm, "mm"))
}
export_plot <- function(figure, filename, profile = "journal_double", overwrite = FALSE,
                        preserve_style = FALSE) {
    if (!identical(preserve_style, TRUE) && !identical(preserve_style, FALSE))
        .cp_error("preserve_style must be TRUE or FALSE")
    if (preserve_style && (!inherits(figure, "ggplot") ||
        inherits(figure, "cp_figure") || inherits(figure, "cp_presentation")))
        .cp_error("preserve_style requires an ordinary ggplot; use as_ggplot() explicitly for a structured figure")
    if (inherits(figure, "cp_presentation")) {
        x <- .cp_validate_presentation(figure)
        if (x$caption == "compact") .cp_error("Compact presentation requires its accounting table; standalone export refused")
        if (!missing(profile) && !identical(.cp_validate_profile(profile), x$profile))
            .cp_error("Profile is fixed by presentation")
        pr <- x$profile
    } else pr <- .cp_validate_profile(profile)
    if (!is.character(filename) || is.object(filename) || length(filename) != 1L ||
        is.na(filename) || !nzchar(filename) || grepl("%", filename, fixed = TRUE))
        .cp_error("filename must be a single nonempty path without percent characters")
    if (!identical(overwrite, TRUE) && !identical(overwrite, FALSE)) .cp_error("overwrite must be TRUE or FALSE")
    filename <- path.expand(filename)
    ext <- tolower(tools::file_ext(filename))
    if (!ext %in% c("pdf", "png")) .cp_error("Export supports PDF and PNG only")
    if (!dir.exists(dirname(filename))) .cp_error("Output directory must already exist")
    if (dir.exists(filename) || (file.exists(filename) && !overwrite)) .cp_error("Output exists; explicit overwrite required for files")
    if (ext == "png" && (pr$width * pr$dpi < 1 || pr$height * pr$dpi < 1 ||
        pr$width * pr$height * pr$dpi^2 > 1e8)) .cp_error("PNG must have at least one pixel per side and at most 100 million pixels")
    p <- if (preserve_style) figure else render_plot(figure, pr)
    tmp <- tempfile(pattern = ".scientivis-", tmpdir = dirname(filename), fileext = paste0(".", ext))
    on.exit(unlink(tmp), add = TRUE)
    ggplot2::ggsave(filename = tmp, plot = p, device = ext, width = pr$width,
        height = pr$height, units = "in", dpi = pr$dpi, limitsize = TRUE)
    if (!isTRUE(file.info(tmp)$size > 0)) .cp_error("Graphics device produced no output")
    if (!isTRUE(file.copy(tmp, filename, overwrite = overwrite))) .cp_error("Could not copy rendered output to destination")
    invisible(list(file = normalizePath(filename, mustWork = TRUE), profile = pr,
        format = ext, bytes = unname(file.info(filename)$size), artifact_status = "UNVERIFIED"))
}
