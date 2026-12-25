# Regression for the CP3E.2 asymmetric-cell viewport naming failure.
library(scientivis)
cell_name <- getFromNamespace(".cp_layout_cell_name", "scientivis")
stopifnot(identical(cell_name(data.frame(name = "title", t = 3L, l = 3L,
    b = 3L, r = 11L)), "title.3-11-3-3"))
stopifnot(identical(cell_name(data.frame(name = "panel", t = 9L, l = 7L,
    b = 9L, r = 7L)), "panel.9-7-9-7"))
# Verify the names against a real drawn ggplot gtable, including asymmetric
# title/caption spans, without using any unexported gtable implementation.
check_viewports <- function() {
    file <- tempfile(fileext = ".pdf")
    old <- grDevices::dev.cur()
    grDevices::pdf(file, width = 7, height = 5)
    device <- grDevices::dev.cur()
    on.exit({
        if (device %in% grDevices::dev.list()) grDevices::dev.off(device)
        if (old > 1L && old %in% grDevices::dev.list()) grDevices::dev.set(old)
        unlink(file)
    }, add = TRUE)
    p <- ggplot2::ggplot(data.frame(x = 1:3, y = 1:3), ggplot2::aes(x, y)) +
        ggplot2::geom_point() + ggplot2::labs(title = "Viewport regression", x = "X",
            y = "Y", caption = "Caption regression") +
        ggplot2::theme_minimal() + ggplot2::theme(plot.title.position = "plot",
            plot.caption.position = "plot")
    gt <- ggplot2::ggplotGrob(p)
    grid::grid.newpage(); grid::grid.draw(gt); grid::grid.force()
    ids <- c("panel", "title", "caption", "xlab-b", "ylab-l")
    for (nm in ids) {
        i <- which(gt$layout$name == nm)
        stopifnot(length(i) == 1L)
        z <- gt$layout[i, ]
        if (nm %in% c("title", "caption")) stopifnot(z$l < z$r)
        vp <- cell_name(z)
        grid::upViewport(0); grid::seekViewport(vp)
        dims <- c(grid::convertWidth(grid::unit(1, "npc"), "bigpts", valueOnly = TRUE),
                  grid::convertHeight(grid::unit(1, "npc"), "bigpts", valueOnly = TRUE))
        stopifnot(all(is.finite(dims)), all(dims > 0))
        cat(nm, vp, paste(format(dims), collapse = " x "), "big points\n")
    }
    grid::upViewport(0)
}
old_device <- grDevices::dev.cur()
check_viewports()
stopifnot(identical(grDevices::dev.cur(), old_device))
cat("CP3E asymmetric viewport regression passed\n")
