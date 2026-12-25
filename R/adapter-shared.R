# CP4G: shared internal operations for validated, nonempty keyed records.
.cp_group_rows <- function(data, key, within = character(), indices = TRUE) {
    o <- do.call(order, c(unname(as.list(data[c(key, within)])), list(method = "radix")))
    d <- data[o, , drop = FALSE]
    n <- nrow(d)
    start <- rep(FALSE, n); start[1L] <- TRUE
    if (n > 1L) for (field in key)
        start[-1L] <- start[-1L] | d[[field]][-1L] != d[[field]][-n]
    group <- cumsum(start)
    list(data = d, order = o, group = group, groups = if (indices) split(seq_len(n), group) else NULL,
         heads = d[start, key, drop = FALSE])
}
.cp_text_column <- function(x, name) {
    if (!is.character(x) || is.object(x) || !is.null(dim(x)))
        .cp_error(name, " must be a plain character column")
    unname(vapply(x, .cp_text, character(1), name = name, USE.NAMES = FALSE))
}
