# CP3A: local presentation themes; no scales, geoms or global theme changes.
.cp_theme_names <- c("standard", "display", "faceted", "compact", "poster_grid", "framed")

scientivis_themes <- function() .cp_theme_names

# Design tokens are internal until the palette/profile API is qualified.
.cp_theme_tokens <- function(layout, appearance = "native") {
    base <- list(ink = "#242424", muted = "#515151", accent = "#A83D00",
        canvas = "#FFFFFF", panel = "#FFFFFF", grid = "#E1E1E1",
        border = "#747474", strip = "#F2F2F2")
    if (layout == "compact") base$accent <- "#333333"
    if (layout == "poster_grid") {
        base$canvas <- "#FFF7F0"; base$grid <- "#E5DDD6"; base$strip <- "#FCE5D4"
    }
    if (layout == "framed") {
        base$grid <- "#E5E7EB"; base$strip <- "#EEF0F2"; base$border <- "#A5A8AD"
    }
    if (appearance == "light") { base$canvas <- "#FFFFFF"; base$strip <- "#F2F2F2"; base$grid <- "#E1E1E1" }
    if (appearance == "warm") base$canvas <- "#FFF7F0"
    if (appearance == "dark") base <- list(ink = "#EEEEEE", muted = "#D0D0D0",
        accent = "#FF914D", canvas = "#181A1D", panel = "#181A1D", grid = "#414449",
        border = "#A5A8AD", strip = "#303238")
    if (appearance == "monochrome") base <- list(ink = "#242424", muted = "#515151",
        accent = "#333333", canvas = "#FFFFFF", panel = "#FFFFFF", grid = "#DDDDDD",
        border = "#747474", strip = "#F2F2F2")
    base
}

theme_scientivis <- function(layout = "standard", base_size = 11, base_family = "sans", appearance = "native") {
    layout <- .cp_choice(layout, .cp_theme_names, "layout")
    if (!typeof(base_size) %in% c("double", "integer") || is.object(base_size) ||
        length(base_size) != 1L || !is.null(dim(base_size)) || !is.finite(base_size) || base_size <= 0)
        .cp_error("base_size must be a finite positive numeric scalar")
    if (!is.character(base_family) || is.object(base_family) || length(base_family) != 1L ||
        !is.null(dim(base_family)) || is.na(base_family) || Encoding(base_family) == "bytes")
        .cp_error("base_family must be a character scalar (empty is allowed)")
    appearance <- .cp_choice(appearance, c("native", "light", "warm", "dark", "monochrome"), "appearance")
    t <- .cp_theme_tokens(layout, appearance)
    eltext <- ggplot2::element_text
    elline <- ggplot2::element_line
    elrect <- ggplot2::element_rect
    blank <- ggplot2::element_blank
    m <- ggplot2::margin
    common <- list(
        plot.background = elrect(fill = t$canvas, colour = NA),
        panel.background = elrect(fill = t$panel, colour = NA),
        panel.grid.major.x = blank(),
        panel.grid.major.y = elline(colour = t$grid, linewidth = .35),
        panel.grid.minor = blank(),
        axis.line = elline(colour = t$border, linewidth = .45),
        axis.ticks = elline(colour = t$border, linewidth = .35),
        axis.text = eltext(colour = t$muted),
        axis.title = eltext(colour = t$ink, face = "plain"),
        plot.title = eltext(colour = t$accent, face = "bold", size = base_size * 1.35,
            hjust = 0, margin = m(b = 5)),
        plot.subtitle = eltext(colour = t$muted, hjust = 0, margin = m(b = 7)),
        plot.caption = eltext(colour = t$muted, size = base_size * .85,
            hjust = 0, margin = m(t = 8), lineheight = 1.05),
        plot.title.position = "plot", plot.caption.position = "plot",
        plot.margin = m(12, 14, 12, 14),
        legend.position = "bottom",
        legend.background = elrect(fill = t$canvas, colour = NA),
        legend.key = elrect(fill = t$canvas, colour = NA),
        legend.title = eltext(colour = t$ink, face = "bold"),
        legend.text = eltext(colour = t$ink),
        strip.background = elrect(fill = t$strip, colour = NA),
        strip.text = eltext(colour = t$ink, face = "bold")
    )
    variant <- switch(layout,
        standard = list(axis.line.x = elline(colour = t$accent, linewidth = .65)),
        display = list(
            plot.title = eltext(colour = t$accent, face = "bold", size = base_size * 1.65,
                hjust = .5, margin = m(b = 10)),
            plot.subtitle = eltext(colour = t$muted, hjust = .5, margin = m(b = 8)),
            axis.line = elline(colour = t$ink, linewidth = .8),
            axis.title = eltext(colour = t$ink, face = "bold"),
            plot.margin = m(18, 18, 14, 18)),
        faceted = list(
            plot.title = eltext(colour = t$ink, face = "bold", size = base_size * 1.25,
                hjust = 0, margin = m(b = 6)),
            panel.border = elrect(fill = NA, colour = t$border, linewidth = .5),
            axis.line = blank(),
            panel.grid.major.x = elline(colour = t$grid, linewidth = .3),
            legend.position = "right"),
        compact = list(
            plot.title = eltext(colour = t$ink, face = "plain", size = base_size * 1.2,
                hjust = 0, margin = m(b = 6)),
            panel.grid.major = blank(), panel.grid.major.y = blank(),
            axis.line = elline(colour = t$border, linewidth = .35),
            plot.margin = m(8, 10, 8, 10)),
        poster_grid = list(
            plot.title = eltext(colour = t$accent, face = "bold", size = base_size * 1.5,
                hjust = 0, margin = m(b = 8)),
            panel.border = elrect(fill = NA, colour = t$accent, linewidth = .65),
            axis.line = blank(),
            axis.title = eltext(colour = t$ink, face = "bold"),
            strip.background = elrect(fill = t$strip, colour = t$accent, linewidth = .4),
            plot.margin = m(18, 20, 18, 20)),
        framed = list(
            plot.title = eltext(colour = t$ink, face = "bold", size = base_size * 1.3,
                hjust = 0, margin = m(b = 7)),
            plot.background = elrect(fill = t$canvas, colour = t$border, linewidth = .5),
            axis.line.x = elline(colour = t$accent, linewidth = .8),
            panel.grid.major.x = elline(colour = t$grid, linewidth = .25),
            legend.position = "right", plot.margin = m(14, 18, 14, 18))
    )
    common[names(variant)] <- variant
    ggplot2::theme_minimal(base_size = base_size, base_family = base_family) +
        do.call(ggplot2::theme, common)
}
