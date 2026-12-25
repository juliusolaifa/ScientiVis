library(scientivis)
n <- 0L
check <- function(x) { stopifnot(isTRUE(x)); n <<- n + 1L }
status <- function(x, expected) {
    if (!identical(x$status, expected)) print(x)
    check(identical(x$status, expected))
}
error <- function(expr) check(inherits(tryCatch(force(expr), error = identity), "error"))
d <- data.frame(id = c("C", "A", "B"), v = c(1.8, 2, 2.5), lo = c(.9, 1.2, 1.9), hi = c(2.7, 2.8, 3.1))
est <- function(d = d0, level = .95, type = "confidence_interval") estimation_result(d, "id", "v", "lo", "hi", "effect", type, level, "units", "population", "methods A/B/C", "Wald", "pointwise")
d0 <- d
r <- est(); f <- scientific_plot(r); h <- scientific_plot(r, "forest")
status(audit_plot(f), "PASS"); status(audit_plot(h), "PASS")
status(compare_semantics(f, h), "PASS")
status(audit_plot(f, "artifact"), "UNVERIFIED")
status(compare_semantics(f, h, "artifact"), "UNVERIFIED")
status(compare_semantics(f, scientific_plot(est(d[3:1, ]))), "PASS")
status(compare_semantics(f, scientific_plot(est(level = .90))), "FAIL")
status(compare_semantics(f, scientific_plot(est(type = "credible_interval"))), "FAIL")
status(audit_plot(scientific_plot(est(level = NA_real_))), "UNVERIFIED")
status(audit_plot(scientific_plot(r, contract = semantic_contract("estimation", "2.0"))), "UNVERIFIED")
# Independent numerical reference, fixed expected tuples (not produced by package plan).
p <- as_ggplot(f); q <- as_ggplot(h)
a <- ggplot2::get_layer_data(p, 1); b <- ggplot2::get_layer_data(p, 2)
check(identical(as.double(a$x), c(1, 2, 3)))
check(identical(as.double(a$y), c(2, 2.5, 1.8)))
check(identical(as.double(b$ymin), c(1.2, 1.9, .9)))
check(identical(as.double(b$ymax), c(2.8, 3.1, 2.7)))
a <- ggplot2::get_layer_data(q, 1); b <- ggplot2::get_layer_data(q, 2)
check(identical(as.double(a$x), c(2, 2.5, 1.8)))
check(identical(as.double(a$y), c(1, 2, 3)))
check(identical(as.double(b$xmin), c(1.2, 1.9, .9)))
check(identical(as.double(b$xmax), c(2.8, 3.1, 2.7)))
# Deliberate corruption of actual registered-template candidates, private diagnostic only.
plan <- getFromNamespace(".cp_plan", "scientivis")(f)
inspect <- getFromNamespace(".cp_plot_checks", "scientivis")
check(any(inspect(p + ggplot2::labs(caption = "95% credible intervals"), plan)$status == "FAIL"))
check(any(inspect(p + ggplot2::labs(caption = NULL), plan)$status == "FAIL"))
wrong <- as_ggplot(f); wrong$data$value <- rev(wrong$data$value)
check(any(inspect(wrong, plan)$status == "FAIL"))
wrong <- as_ggplot(f); wrong$layers <- wrong$layers[1]
check(any(inspect(wrong, plan)$status == "FAIL"))
wrong <- as_ggplot(f); wrong$data <- wrong$data[-1, , drop = FALSE]
check(any(inspect(wrong, plan)$status == "FAIL"))
wrong <- suppressMessages(p + ggplot2::scale_x_continuous(breaks = 1:3, labels = c("B", "A", "C")))
check(any(inspect(wrong, plan)$status == "FAIL"))
error(audit_plot(p)); error(scientific_plot(r, "line_point"))
mut <- f; mut$schema_version <- "2.0"; error(audit_plot(mut))
missing <- d; missing$v[1] <- NA_real_
fm <- scientific_plot(est(missing)); status(audit_plot(fm), "UNVERIFIED"); error(as_ggplot(fm))
# Simulation: independent counts and rates, including a deliberately unsorted numeric key.
s <- data.frame(method = c("B", "A", "A", "B"), effect = c("10", "10", "2", "2"),
    eligible = c(100, 100, 100, 100), observed = c(80, 100, 100, 80), events = c(40, 80, 10, 8), rate = c(.5, .8, .1, .1))
sim <- function(data = s0, denominator = "observed") simulation_result(data, c("method", "effect"), "eligible", "observed", "events", "rate", denominator, "Rejection event", "Scenario grid", "A/B")
s0 <- s; sr <- sim()
sp <- scientific_plot(sr); sc <- scientific_plot(sr, "line_point", x_key = "effect", group_key = "method"); sf <- scientific_plot(sr, "reliability")
status(audit_plot(sp), "PASS"); status(audit_plot(sc), "PASS"); status(audit_plot(sf), "PASS")
status(compare_semantics(sc, scientific_plot(sim(s[4:1, ]), "line_point", x_key = "effect", group_key = "method")), "PASS")
status(compare_semantics(sp, sf), "UNVERIFIED")
status(compare_semantics(sp, sc), "UNVERIFIED")
l <- ggplot2::get_layer_data(as_ggplot(sc), 1)
check(identical(as.double(l$x), c(2, 10, 2, 10)))
check(identical(as.double(l$y), c(.1, .8, .1, .5)))
check(identical(as.integer(l$group), c(1L, 1L, 2L, 2L)))
l <- ggplot2::get_layer_data(as_ggplot(sf), 1)
check(identical(as.double(l$y), c(0, .2, 0, .2)))
check(grepl("missing=20", ggplot2::get_labs(as_ggplot(sp))$caption, fixed = TRUE))
bad <- scientific_plot(sim(denominator = "eligible")); status(audit_plot(bad), "FAIL"); error(as_ggplot(bad))
z <- s; z$observed[1] <- z$events[1] <- 0; z$rate[1] <- NA_real_
fz <- scientific_plot(sim(z)); status(audit_plot(fz), "UNVERIFIED"); error(as_ggplot(fz))
status(audit_plot(scientific_plot(sim(z), "reliability")), "PASS")
error(scientific_plot(sr, "line_point", x_key = "effect"))
error(scientific_plot(sr, "line_point", x_key = "method", group_key = "effect"))
alias <- s; alias$effect[1] <- "10.0"
error(scientific_plot(sim(alias), "line_point", x_key = "effect", group_key = "method"))
# Actual PDF generation smoke tests are not artifact verification.
tmp <- tempfile(fileext = ".pdf"); ggplot2::ggsave(tmp, as_ggplot(f), width = 7, height = 5); check(file.info(tmp)$size > 0); unlink(tmp)
tmp <- tempfile(fileext = ".pdf"); ggplot2::ggsave(tmp, as_ggplot(sc), width = 9, height = 7); check(file.info(tmp)$size > 0); unlink(tmp)
cat("CP2B graphical assertions passed:", n, "\n")
