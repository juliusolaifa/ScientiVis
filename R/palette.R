# CP3B: explicit, bounded palettes; never certify arbitrary edited plots.
.cp_palettes <- list(
    classic = c("#A83D00", "#242424", "#757575", "#8D5D36"),
    extended = c("#176B91", "#B84A00", "#16867D", "#7561AE", "#555555", "#9B336D"),
    monochrome = c("#171717", "#505050", "#777777", "#929292"),
    dark = c("#FF914D", "#74C5E8", "#65D8B3", "#C5B3FF", "#F0A5C7", "#E5E5E5"),
    sequential = c("#F1EEF6", "#BDC9E1", "#74A9CF", "#2B8CBE", "#045A8D"),
    diverging = c("#2166AC", "#F7F7F7", "#B2182B")
)
.cp_categorical <- c("classic", "extended", "monochrome", "dark")
.cp_palette_name <- function(palette) .cp_choice(palette, names(.cp_palettes), "palette")
.cp_palette_size <- function(n, max_n) {
    if (!typeof(n) %in% c("integer", "double") || is.object(n) ||
        length(n) != 1L || !is.null(dim(n)) || !is.finite(n) ||
        n != floor(n) || n < 1 || n > max_n)
        .cp_error("n must be an integer from 1 to ", max_n, "; palettes are not recycled")
    as.integer(n)
}

scientivis_palette <- function(palette = "extended", n = NULL) {
    palette <- .cp_palette_name(palette)
    colours <- .cp_palettes[[palette]]
    if (is.null(n)) return(colours)
    if (!palette %in% .cp_categorical) .cp_error("n is only supported for categorical palettes; continuous palettes return anchors")
    colours[seq_len(.cp_palette_size(n, length(colours)))]
}

.cp_palette_keys <- function(keys) {
    if (!is.character(keys) || is.object(keys) || !is.null(dim(keys)) ||
        !length(keys) || anyNA(keys) || any(!nzchar(trimws(keys))) ||
        any(Encoding(keys) == "bytes")) .cp_error("keys must be nonempty character identities")
    keys <- enc2utf8(unname(keys))
    if (anyDuplicated(keys)) .cp_error("Duplicate palette keys")
    keys
}

scientivis_encodings <- function(keys, palette = "extended") {
    keys <- .cp_palette_keys(keys)
    palette <- .cp_choice(palette, .cp_categorical, "categorical palette")
    n <- length(keys)
    list(colour = stats::setNames(scientivis_palette(palette, n), keys),
         shape = stats::setNames(c(16, 17, 15, 18, 3, 7)[seq_len(n)], keys),
         linetype = stats::setNames(c("solid", "dashed", "dotted", "dotdash", "longdash", "twodash")[seq_len(n)], keys))
}

.cp_hex <- function(x, name) {
    if (!is.character(x) || is.object(x) || length(x) != 1L || !is.null(dim(x)) ||
        is.na(x) || !grepl("^#[0-9A-Fa-f]{6}$", x)) .cp_error(name, " must be an opaque #RRGGBB colour")
    toupper(unname(x))
}

.cp_colour_scale <- function(aesthetic, palette, keys, midpoint, name, na.value) {
    palette <- .cp_palette_name(palette)
    na.value <- .cp_hex(na.value, "na.value")
    if (palette %in% .cp_categorical) {
        if (!is.null(midpoint)) .cp_error("midpoint is only supported for a diverging scale")
        enc <- scientivis_encodings(keys, palette)
        fun <- if (aesthetic == "colour") ggplot2::scale_colour_manual else ggplot2::scale_fill_manual
        # Explicit identity-to-colour mapping, stable under input row permutations.
        return(fun(values = enc$colour, limits = names(enc$colour), breaks = names(enc$colour),
                   name = name, na.value = na.value))
    }
    if (!is.null(keys)) .cp_error("keys are only supported for categorical scales")
    colours <- scientivis_palette(palette)
    if (palette == "sequential") {
        if (!is.null(midpoint)) .cp_error("midpoint is only supported for a diverging scale")
        fun <- if (aesthetic == "colour") ggplot2::scale_colour_gradientn else ggplot2::scale_fill_gradientn
        return(fun(colours = colours, name = name, na.value = na.value))
    }
    if (!typeof(midpoint) %in% c("integer", "double") || is.object(midpoint) ||
        length(midpoint) != 1L || !is.null(dim(midpoint)) || !is.finite(midpoint))
        .cp_error("Diverging scales require an explicit finite numeric midpoint")
    fun <- if (aesthetic == "colour") ggplot2::scale_colour_gradient2 else ggplot2::scale_fill_gradient2
    fun(low = colours[1L], mid = colours[2L], high = colours[3L], midpoint = midpoint,
        name = name, na.value = na.value)
}

scale_colour_scientivis <- function(palette = "extended", keys = NULL, midpoint = NULL,
                                name = ggplot2::waiver(), na.value = "#777777") {
    .cp_colour_scale("colour", palette, keys, midpoint, name, na.value)
}
scale_fill_scientivis <- function(palette = "extended", keys = NULL, midpoint = NULL,
                              name = ggplot2::waiver(), na.value = "#777777") {
    .cp_colour_scale("fill", palette, keys, midpoint, name, na.value)
}

.cp_rgb <- function(colours) t(grDevices::col2rgb(colours))/255
.cp_luminance <- function(colours) {
    rgb <- .cp_rgb(colours)
    lin <- ifelse(rgb <= .04045, rgb/12.92, ((rgb + .055)/1.055)^2.4)
    as.double(lin %*% c(.2126, .7152, .0722))
}
.cp_contrast <- function(colours, background) {
    a <- .cp_luminance(colours); b <- .cp_luminance(background)
    (pmax(a, b) + .05)/(pmin(a, b) + .05)
}

palette_diagnostics <- function(palette = "extended", n = NULL, background = NULL,
                                contrast_floor = 3, cvd = TRUE) {
    palette <- .cp_palette_name(palette)
    colours <- scientivis_palette(palette, n)
    if (is.null(background)) background <- if (palette == "dark") "#181A1D" else "#FFFFFF"
    background <- .cp_hex(background, "background")
    if (!typeof(contrast_floor) %in% c("integer", "double") || is.object(contrast_floor) ||
        length(contrast_floor) != 1L || !is.null(dim(contrast_floor)) || !is.finite(contrast_floor) ||
        contrast_floor < 1 || contrast_floor > 21) .cp_error("contrast_floor must be between 1 and 21")
    if (!is.logical(cvd) || length(cvd) != 1L || is.na(cvd) || is.object(cvd) || !is.null(dim(cvd)))
        .cp_error("cvd must be TRUE or FALSE")
    all_colours <- c(colours, background)
    views <- list(original = all_colours)
    cvd_status <- "not_requested"
    if (cvd) {
        if (requireNamespace("colorspace", quietly = TRUE)) {
            views$deutan <- colorspace::deutan(all_colours, severity = 1, linear = TRUE)
            views$protan <- colorspace::protan(all_colours, severity = 1, linear = TRUE)
            views$tritan <- colorspace::tritan(all_colours, severity = 1, linear = TRUE)
            cvd_status <- "simulated"
        } else cvd_status <- "unavailable"
    }
    k <- length(colours)
    contrast <- do.call(rbind, lapply(names(views), function(view) {
        values <- views[[view]][seq_len(k)]; bg <- views[[view]][k + 1L]
        ratios <- .cp_contrast(values, bg)
        data.frame(view = view, index = seq_len(k), colour = unname(values), background = unname(bg),
                   ratio = ratios, meets_floor = ratios >= contrast_floor, stringsAsFactors = FALSE)
    }))
    pairs <- do.call(rbind, lapply(names(views), function(view) {
        values <- views[[view]][seq_len(k)]
        if (k < 2L) return(data.frame(view = character(), first = integer(), second = integer(),
                                      delta_e76 = double(), exact_rgb_collision = logical()))
        ix <- utils::combn(k, 2L)
        rgb <- .cp_rgb(values)
        lab <- grDevices::convertColor(rgb, from = "sRGB", to = "Lab")
        a <- ix[1L, ]; b <- ix[2L, ]
        data.frame(view = view, first = a, second = b,
                   delta_e76 = sqrt(rowSums((lab[a, , drop = FALSE] - lab[b, , drop = FALSE])^2)),
                   exact_rgb_collision = rowSums(abs(rgb[a, , drop = FALSE] - rgb[b, , drop = FALSE])) == 0)
    }))
    rownames(contrast) <- NULL; rownames(pairs) <- NULL
    list(palette = palette, background = background, contrast_floor = contrast_floor,
         cvd_status = cvd_status, contrast = contrast, pairs = pairs,
         scope = "Opaque colour swatches/anchors on uniform backgrounds only; descriptive diagnostics, not accessibility or semantic certification")
}
