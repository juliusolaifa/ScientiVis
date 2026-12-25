library(scientivis)
n <- 0L
check <- function(x) { stopifnot(isTRUE(x)); n <<- n + 1L }
error <- function(expr) check(inherits(tryCatch(force(expr), error = identity), "error"))
wrap <- getFromNamespace(".cp_wrap_label", "scientivis")
equiv <- getFromNamespace(".cp_wrap_equivalent", "scientivis")
for (s in c("Events per observed outcome", "a  b   c", " leading and trailing ", "alpha\nbeta\n", "", "a\tb c", "unbreakabletoken")) {
    w <- wrap(s, 8L); check(equiv(s, w)); check(identical(w, wrap(s, 8L)))
}
check(identical(wrap("Events per observed outcome", 12L), "Events per\nobserved\noutcome"))
check(identical(wrap("unbreakabletoken", 8L), "unbreakabletoken"))
check(!equiv("Events per observed outcome", "Events per eligible outcome"))
d <- data.frame(id = c("A", "B", "C"), v = c(2, 2.5, 1.8), lo = c(1.2, 1.9, .9), hi = c(2.8, 3.1, 2.7))
r <- estimation_result(d, "id", "v", "lo", "hi", "Treatment effect", "confidence_interval", .95, "units", "Synthetic", "A/B/C", "Wald", "pointwise")
s <- data.frame(method = rep(c("A", "B"), each = 4), effect = rep(c("0", "0.2", "0.4", "0.6"), 2), N = 1000,
    O = rep(c(1000, 800), each = 4), events = c(50, 250, 650, 900, 40, 120, 320, 640))
s$rate <- s$events/s$O
sr <- simulation_result(s, c("method", "effect"), "N", "O", "events", "rate", "observed", "Rejection event", "Synthetic grid", "A/B")
figs <- list(scientific_plot(r), scientific_plot(r, "forest"), scientific_plot(sr),
    scientific_plot(sr, "line_point", x_key = "effect", group_key = "method"), scientific_plot(sr, "reliability"))
old <- ggplot2::get_theme(); dev <- grDevices::dev.cur()
# All five supported templates, both native and integrated inputs, all profiles represented.
for (i in seq_along(figs)) {
    f <- figs[[i]]; pr <- plot_profiles()[i]
    for (x in list(f, present_plot(f, pr, appearance = if (i == 4L) "dark" else "light",
            caption = if (i > 2L) "compact" else "full"))) {
        snap <- serialize(x, NULL)
        p <- render_plot(x, pr); q <- refine_plot(x, pr)
        a <- ggplot2::get_labs(p); b <- ggplot2::get_labs(q)
        for (nm in c("title", "x", "y", "caption")) check(equiv(a[[nm]], b[[nm]]))
        for (j in seq_along(ggplot2::ggplot_build(p)$data))
            check(identical(ggplot2::get_layer_data(p, j), ggplot2::get_layer_data(q, j)))
        z <- layout_diagnostics(x, pr)
        check(z$binding_status == "PASS"); check(z$artifact_status == "UNVERIFIED")
        check(identical(serialize(x, NULL), snap))
        check(z$companion_required == (inherits(x, "cp_presentation") && i > 2L))
    }
}
f <- figs[[4L]]
full <- layout_diagnostics(f, "journal_single", refined = FALSE)
compact <- present_plot(f, "journal_single", caption = "compact")
before <- layout_diagnostics(compact, refined = FALSE)
after <- layout_diagnostics(compact)
print(full$checks); print(before$checks); print(after$checks)
# Mandatory measurement preflight: the previously observed full-caption stress
# fixture must be flagged, not treated as a passing or unavailable screen.
check(any(full$checks$id == "panel.height" & full$checks$status == "FLAG"))
for (a in list(before, after)) {
    check(all(c("panel.height", "panel.width", "text.title", "text.x", "text.y", "text.caption") %in% a$checks$id))
    check(!any(a$checks$status == "UNVERIFIED")); check(a$binding_status == "PASS")
}
# The targeted compact examples must actually clear the vertical-title screen.
check(any(after$checks$id == "text.y" & after$checks$status == "SCREEN_PASS"))
check(after$checks$measured[after$checks$id == "panel.height"] > before$checks$measured[before$checks$id == "panel.height"])
dark <- layout_diagnostics(present_plot(f, "presentation", "dark", caption = "compact"))
print(dark$checks)
check(any(dark$checks$id == "text.y" & dark$checks$status == "SCREEN_PASS"))
check(dark$binding_status == "PASS")
check(identical(ggplot2::get_labs(refine_plot(f, "journal_single"))$caption,
    ggplot2::get_labs(render_plot(f, "journal_single"))$caption))
# Strict panel requirement is a negative control independent of label text.
strict <- layout_diagnostics(compact, min_panel_height = 1, min_panel_width = 1)
check(strict$status == "FLAG"); check(strict$binding_status == "PASS")
check(identical(presentation_table(compact), presentation_table(present_plot(f, "journal_single", caption = "compact"))))
file <- tempfile(fileext = ".pdf"); error(export_plot(compact, file)); check(!file.exists(file))
error(layout_diagnostics(compact, "poster")); error(layout_diagnostics(f, refined = NA)); error(layout_diagnostics(f, min_panel_height = 0))
error(refine_plot(ggplot2::ggplot())); check(identical(ggplot2::get_theme(), old)); check(identical(grDevices::dev.cur(), dev))
cat("CP3E layout assertions passed:", n, "\n")
