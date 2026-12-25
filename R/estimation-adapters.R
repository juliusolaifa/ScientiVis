# CP4A: bridge declared external intervals and a narrow base-R model class.
# No transformations of scale, inference certification, or new result schema.
estimation_from_table <- function(data, target, uncertainty, level,
                                  unit = NA_character_, context = NA_character_,
                                  method = NA_character_, interval_method = NA_character_,
                                  scope = NA_character_, provenance = NA_character_,
                                  key = "term", estimate = "estimate",
                                  lower = "conf.low", upper = "conf.high") {
    # Deliberately reuse the exact constructor validation, including unique
    # character keys and no numerical or missing-value coercion.
    estimation_result(data, key, estimate, lower, upper, target, uncertainty,
        level, unit, context, method, interval_method, scope, provenance)
}

estimation_from_lm <- function(object, level, target, unit = NA_character_,
                               context = NA_character_, provenance = NA_character_,
                               terms = NULL) {
    if (!identical(class(object), "lm"))
        .cp_error("CP4A requires a plain univariate lm object")
    if (!is.null(object$weights) || !is.null(object$offset))
        .cp_error("Weighted or offset lm fits are outside CP4A scope; use an explicitly declared interval table")
    level <- .cp_level(level)
    if (is.na(level)) .cp_error("The lm adapter requires an explicit known confidence level")
    df <- object$df.residual
    if (!is.numeric(df) || length(df) != 1L || !is.finite(df) || df <= 0 || df != floor(df) || is.null(object$qr))
        .cp_error("The lm adapter requires positive residual degrees of freedom and a retained QR decomposition")
    cf <- stats::coef(object)
    ids <- names(cf)
    if (!is.numeric(cf) || !is.null(dim(cf)) || !length(cf) || is.null(ids) ||
        anyNA(ids) || any(!nzchar(trimws(ids))) || anyDuplicated(ids))
        .cp_error("Invalid lm coefficient identities")
    .cp_num(cf, "lm coefficients")
    if (is.null(terms)) terms <- ids
    if (!is.character(terms) || is.object(terms) || !is.null(dim(terms)) ||
        !length(terms) || anyNA(terms) || anyDuplicated(terms) || !all(terms %in% ids))
        .cp_error("terms must be unique existing coefficient names")
    terms <- unname(terms)
    val <- unname(cf[terms])
    lo <- hi <- rep(NA_real_, length(terms))
    known <- !is.na(val)
    if (any(known)) {
        # Delegate the classical pointwise t intervals to the registered stats
        # method. Preserve native values, and require explicit row identities.
        ci <- stats::confint(object, parm = terms[known], level = level)
        if (!is.matrix(ci) || !identical(dim(ci), c(as.integer(sum(known)), 2L)) ||
            !identical(rownames(ci), terms[known]))
            .cp_error("Unexpected lm interval dimensions or coefficient identities")
        lo[known] <- ci[, 1L]
        hi[known] <- ci[, 2L]
    }
    d <- data.frame(term = terms, estimate = val, conf.low = lo, conf.high = hi,
                    stringsAsFactors = FALSE, check.names = FALSE)
    estimation_from_table(d, target, "confidence_interval", level, unit,
        context, "ordinary least squares (lm)", "classical Student t (stats::confint.lm)",
        "pointwise", provenance)
}
