library(scientivis)
n <- 0L
check <- function(x) { stopifnot(isTRUE(x)); n <<- n + 1L }
error <- function(expr) check(inherits(tryCatch(force(expr), error = identity), "error"))
presets <- c("journal_single", "journal_double", "presentation", "poster", "report")
check(identical(plot_profiles(), presets))
expected <- rbind(c(3.5, 2.8, 9), c(7, 4.5, 11), c(10, 5.625, 20), c(14, 9, 24), c(7, 5, 12))
for (i in seq_along(presets)) {
    pr <- plot_profile(presets[i])
    check(identical(class(pr), "cp_profile"))
    check(identical(unname(unlist(pr[c("width", "height", "base_size")])), expected[i, ]))
}
error(plot_profile("unknown")); error(plot_profile(layout = "other"))
for (val in list(0, -1, Inf, NA_real_, TRUE, "7", c(1, 2), matrix(2))) error(plot_profile(width = val))
error(plot_profile(width = 51)); error(plot_profile(dpi = 1.5)); error(plot_profile(dpi = 1201))
error(plot_profile(base_family = NA_character_)); error(plot_profile(line_width = 0))
pr <- plot_profile("report", width = 8, layout = "standard", point_size = 3, line_width = 1)
check(pr$width == 8 && pr$layout == "standard" && pr$point_size == 3 && pr$line_width == 1)
old_theme <- ggplot2::get_theme()
p <- ggplot2::ggplot(data.frame(x = 1:3, y = 2:4), ggplot2::aes(x, y)) +
    ggplot2::geom_point() + ggplot2::geom_line() + ggplot2::labs(caption = "Keep this caption")
pp <- render_plot(p, pr)
check(all(ggplot2::get_layer_data(pp, 1)$size == 3))
check(all(ggplot2::get_layer_data(pp, 2)$linewidth == 1))
check(identical(ggplot2::get_labs(p), ggplot2::get_labs(pp)))
fixed <- ggplot2::ggplot(data.frame(x = 1:3, y = 2:4), ggplot2::aes(x, y)) + ggplot2::geom_point(size = 7)
check(all(ggplot2::get_layer_data(render_plot(fixed, pr), 1)$size == 7))
mapped <- ggplot2::ggplot(data.frame(x = 1:3, y = 2:4, s = 3:5), ggplot2::aes(x, y, size = s)) + ggplot2::geom_point()
check(identical(ggplot2::get_layer_data(mapped, 1)$size, ggplot2::get_layer_data(render_plot(mapped, pr), 1)$size))
bad <- pr; bad$width <- -1; error(render_plot(p, bad))
bad <- pr; bad$schema_version <- "2.0"; error(render_plot(p, bad))
error(render_plot(list(), pr))
# Five registered templates x five profiles: use the existing inspection routine and
# independently compare built values/identities, including unchanged interval caps.
d <- data.frame(id = c("A", "B", "C"), v = c(2, 2.5, 1.8), lo = c(1.2, 1.9, .9), hi = c(2.8, 3.1, 2.7))
r <- estimation_result(d, "id", "v", "lo", "hi", "Treatment effect", "confidence_interval", .95, "units", "Synthetic", "A/B/C", "Wald", "pointwise")
s <- data.frame(method = rep(c("A", "B"), each = 2), effect = rep(c("0", "1"), 2),
    N = 1000, O = rep(c(1000, 800), each = 2), events = c(50, 900, 40, 640))
s$rate <- s$events/s$O
sr <- simulation_result(s, c("method", "effect"), "N", "O", "events", "rate", "observed", "Rejection event", "Synthetic grid", "A/B")
figs <- list(scientific_plot(r), scientific_plot(r, "forest"), scientific_plot(sr),
    scientific_plot(sr, "line_point", x_key = "effect", group_key = "method"), scientific_plot(sr, "reliability"))
inspect <- getFromNamespace(".cp_plot_checks", "scientivis")
plan_for <- getFromNamespace(".cp_plan", "scientivis")
for (f in figs) {
    snap <- serialize(f, NULL); original <- as_ggplot(f); plan <- plan_for(f)
    check(identical(audit_plot(f)$status, "PASS"))
    for (nm in presets) {
        q <- render_plot(f, nm)
        checks <- inspect(q, plan)
        if (!all(checks$status == "PASS")) print(list(profile = nm, geometry = f$geometry, checks = checks))
        check(all(checks$status == "PASS"))
        for (i in seq_along(plan$expected)) {
            a <- ggplot2::get_layer_data(original, i); b <- ggplot2::get_layer_data(q, i)
            keys <- unique(c(names(plan$expected[[i]]), "PANEL", "group", "colour",
                intersect(c("shape", "linetype", "xmin", "xmax", "ymin", "ymax"), names(a))))
            check(identical(a[keys], b[keys]))
        }
        check(identical(ggplot2::get_labs(q), ggplot2::get_labs(original)))
        check(identical(serialize(f, NULL), snap))
    }
    check(identical(audit_plot(f, scope = "artifact")$status, "UNVERIFIED"))
}
check(identical(ggplot2::get_theme(), old_theme))
# Native-size file export tests. PDF MediaBox is in points, allowing one point
# of device quantization. This verifies dimensions, not semantic visibility.
check_pdf <- function(file, width, height) {
    raw <- readBin(file, "raw", n = file.info(file)$size)
    raw[as.integer(raw) > 127L | as.integer(raw) == 0L] <- as.raw(32)
    txt <- rawToChar(raw)
    # PDF has binary stream bytes; use byte matching for ASCII page geometry.
    hit <- regmatches(txt, regexpr("/MediaBox[[:space:]]*\\[[^]]+\\]", txt, useBytes = TRUE))
    if (length(hit) != 1L) return(FALSE)
    vals <- scan(text = sub("^.*\\[", "", sub("\\]$", "", hit)), quiet = TRUE)
    length(vals) == 4L && all(abs(c(vals[3] - vals[1], vals[4] - vals[2]) - 72*c(width, height)) <= 1)
}
for (nm in presets) {
    pr <- plot_profile(nm); dest <- tempfile(fileext = ".pdf")
    out <- export_plot(figs[[1]], dest, pr)
    check(identical(out$artifact_status, "UNVERIFIED")); check(file.info(dest)$size > 0)
    check(check_pdf(dest, pr$width, pr$height))
    before <- tools::md5sum(dest); error(export_plot(figs[[1]], dest, pr)); check(identical(tools::md5sum(dest), before))
    check(export_plot(figs[[1]], dest, pr, overwrite = TRUE)$bytes > 0); unlink(dest)
}
error(export_plot(p, tempfile(fileext = ".jpg")))
error(export_plot(p, tempfile(fileext = "%03d.pdf")))
error(export_plot(p, file.path(tempfile(), "test.pdf")))
error(export_plot(p, tempfile(fileext = ".png"), plot_profile(width = 50, height = 50, dpi = 1200)))
if (capabilities("png")) {
    dest <- tempfile(fileext = ".png"); pr <- plot_profile("journal_single", width = 4, height = 3, dpi = 100)
    out <- export_plot(p, dest, pr)
    con <- file(dest, "rb"); header <- readBin(con, "raw", 24); close(con)
    check(identical(as.integer(header[1:8]), c(137L, 80L, 78L, 71L, 13L, 10L, 26L, 10L)))
    int32 <- function(x) sum(as.integer(x)*256^(3:0))
    check(int32(header[17:20]) == 400 && int32(header[21:24]) == 300)
    check(identical(out$artifact_status, "UNVERIFIED")); unlink(dest)
} else cat("PNG test skipped: graphics device unavailable\n")
cat("CP3C profile assertions passed:", n, "\n")
