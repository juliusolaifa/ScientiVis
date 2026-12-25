library(scientivis)
private <- function(n) getFromNamespace(n, "scientivis")
compile <- private(".cp_compile_layers"); caps <- private(".cp_layer_capabilities")
render <- private(".cp_render_layer"); layer <- private(".cp_layer")
check_error <- function(expr) stopifnot(inherits(tryCatch(force(expr), error=identity), "error"))
# Independent template inventory: this does not use the compiler to establish expectations.
expected <- list(point_interval=c("point","interval"), forest=c("point","interval"),
    grouped_interval=c("point","interval"), interval_band=c("ribbon","line","point"),
    p_value=c("point","vline"), qq=c("point","abline"), cdf=c("path","point"),
    line_point=c("line","point"), point="point", reliability="point")
for (nm in names(expected)) {
    l <- compile(nm, list(reference_line=.05, points=data.frame(x=0,y=1,series=factor(1))))
    stopifnot(identical(vapply(l, function(z) z$type, character(1)), expected[[nm]]))
    want <- if (nm %in% c("cdf","line_point")) c("colour","shape","linetype") else
        if (nm=="grouped_interval") c("colour","shape") else character()
    stopifnot(identical(caps(l)$encodings,want), identical(caps(l)$interval,which(expected[[nm]]=="interval")))
}
check_error(compile("unknown",list()))
check_error(render(layer("unknown")))
check_error(render(layer("point", list(x=quote(sqrt(x)),y="y"))))
# Generic internal primitive accepts column names unrelated to a statistical domain.
d <- data.frame("elapsed hours"=c(0,2), "degrees C"=c(18,21), check.names=FALSE)
p <- ggplot2::ggplot(d) + render(layer("point",list(x="elapsed hours",y="degrees C")))
b <- ggplot2::ggplot_build(p)$data[[1]]
stopifnot(identical(as.double(b$x),c(0,2)), identical(as.double(b$y),c(18,21)))
# An explicit data override must not silently bind to the primary data.
p <- p + render(layer("point",list(x="elapsed hours",y="degrees C"),data=d[2,,drop=FALSE]))
stopifnot(identical(as.double(ggplot2::ggplot_build(p)$data[[2]]$x),2))
cat("CP5R1 primitive inventory, invalid mapping and data override checks passed\n")
