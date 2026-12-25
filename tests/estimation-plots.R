library(scientivis)
n <- 0L
check <- function(x) { stopifnot(isTRUE(x)); n <<- n + 1L }
status <- function(x, expected) { if (!identical(x$status, expected)) print(x); check(identical(x$status, expected)) }
error <- function(x) check(inherits(tryCatch(force(x), error = identity), "error"))
make <- function(d, keys, scope = "pointwise", level = .95) estimation_result(d, keys, "v", "lo", "hi",
    "Effect", "confidence_interval", level, "units", "Synthetic grid", "Declared method", "Supplied intervals", scope)
d <- data.frame(term = c("C", "A", "B", "A", "C"), method = c("B", "A", "A", "B", "A"),
    v = c(4, 1, 2, 1.5, 3), lo = c(3, 0, 1, .5, 2), hi = c(5, 2, 3, 2.5, 4))
grouped <- function(d = d0, scope = "pointwise") scientific_plot(make(d, c("term", "method"), scope), "grouped_interval", x_key = "term", group_key = "method")
d0 <- d; g <- grouped()
b <- data.frame(x = c("10", "0", "2"), v = c(3, 1, 2), lo = c(1.5, .5, 1), hi = c(4, 1.5, 3))
band <- function(b = b0, scope = "pointwise", level = .95) scientific_plot(make(b, "x", scope, level), "interval_band", x_key = "x")
b0 <- b; f <- band()
for (z in list(g, f, band(scope = "simultaneous"))) {
    status(audit_plot(z), "PASS"); status(audit_plot(z, "artifact"), "UNVERIFIED")
}
status(compare_semantics(g, grouped(d[5:1, ])), "PASS")
status(compare_semantics(f, band(b[3:1, ])), "PASS")
status(compare_semantics(f, band(scope = "simultaneous")), "FAIL")
status(compare_semantics(f, scientific_plot(f$result)), "UNVERIFIED")
# Independent fixed coordinates (not derived via plan).
a <- ggplot2::get_layer_data(as_ggplot(g), 1); e <- ggplot2::get_layer_data(as_ggplot(g), 2)
i <- order(a$x); j <- order(e$x)
check(isTRUE(all.equal(as.double(a$x[i]), c(.8, 1.2, 1.8, 2.8, 3.2), tolerance = 1e-15)))
check(identical(as.double(a$y[i]), c(1, 1.5, 2, 3, 4)))
check(identical(as.double(a$group[i]), c(1, 2, 1, 1, 2)))
check(identical(as.double(e$ymin[j]), c(0, .5, 1, 2, 3)))
check(identical(as.double(e$ymax[j]), c(2, 2.5, 3, 4, 5)))
check(isTRUE(all.equal(as.double(e$xmax[j] - e$xmin[j]), rep(.18, 5), tolerance = 1e-14)))
rib <- ggplot2::get_layer_data(as_ggplot(f), 1)
check(identical(as.double(rib$x), c(0, 2, 10)))
check(identical(as.double(rib$ymin), c(.5, 1, 1.5)))
check(identical(as.double(rib$ymax), c(1.5, 3, 4)))
check(identical(as.double(ggplot2::get_layer_data(as_ggplot(f), 2)$y), c(1, 2, 3)))
check(grepl("no between-knot coverage asserted", ggplot2::get_labs(as_ggplot(f))$caption, fixed = TRUE))
check(grepl("scope: simultaneous", ggplot2::get_labs(as_ggplot(band(scope = "simultaneous")))$caption, fixed = TRUE))
# Explicit negative controls.
missing <- b; missing$hi[1] <- NA_real_; status(audit_plot(band(missing)), "UNVERIFIED"); error(as_ggplot(band(missing)))
status(audit_plot(band(level = NA_real_)), "UNVERIFIED")
error(band(b[1, , drop = FALSE])); alias <- b; alias$x <- c("0", "0.0", "2"); error(band(alias))
nonnum <- b; nonnum$x[1] <- "abc"; error(band(nonnum))
error(scientific_plot(g$result, "grouped_interval", x_key = "term"))
error(scientific_plot(g$result, "interval_band", x_key = "term"))
error(present_plot(g, cap_width = .4)); error(present_plot(f, cap_width = .1))
error(present_plot(g, keys = "A")); error(present_plot(f, keys = "A"))
inspect <- getFromNamespace(".cp_plot_checks", "scientivis")
plan <- getFromNamespace(".cp_plan", "scientivis")
p <- as_ggplot(g); p$data$lo[1] <- -4
check(any(inspect(p, plan(g))$status == "FAIL"))
p <- as_ggplot(f); p$data$hi[1] <- 9
check(any(inspect(p, plan(f))$status == "FAIL"))
p <- as_ggplot(f); p$layers <- p$layers[c(2, 1, 3)]
check(any(inspect(p, plan(f))$status == "FAIL"))
p <- as_ggplot(f) + ggplot2::labs(caption = "Simultaneous band")
check(any(inspect(p, plan(f))$status == "FAIL"))
# Integrate all six layouts and all four appearance modes.
for (layout in scientivis_themes()) for (ap in c("light", "warm", "dark", "monochrome")) for (z in list(g, f)) {
    pr <- plot_profile("journal_double", layout = layout)
    x <- present_plot(z, pr, ap)
    status(audit_presentation(x), "PASS")
}
x <- present_plot(g, keys = c("B", "A"), palette = "classic", cap_width = .2)
status(audit_presentation(x), "PASS")
a <- ggplot2::get_layer_data(render_plot(x), 1)
check(all(a$colour[a$group == 1] == "#242424")); check(all(a$shape[a$group == 1] == 17))
status(audit_presentation(x, "artifact"), "UNVERIFIED")
for (z in list(g, f)) {
    x <- present_plot(z); diag <- layout_diagnostics(x)
    check(identical(diag$binding_status, "PASS"))
    tmp <- tempfile(fileext = ".pdf"); out <- export_plot(x, tmp)
    check(file.info(tmp)$size > 0); check(identical(out$artifact_status, "UNVERIFIED")); unlink(tmp)
}
cat("CP5A estimation plot assertions passed:", n, "\n")
