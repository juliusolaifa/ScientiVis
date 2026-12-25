# Canonical unordered keyed records. Source values and provenance are not modified.
.cp_canonical <- function(r) {
    x <- r$records
    # Composite key field names are semantic identifiers; normalize their order.
    keys <- sort(r$key, method = "radix")
    roles <- setdiff(names(x), r$key)
    idx <- do.call(order, c(unname(as.list(x[keys])), list(method = "radix")))
    x <- x[idx, c(keys, roles), drop = FALSE]
    rownames(x) <- NULL
    list(schema_version = r$schema_version, domain = r$domain, key = keys,
         metadata = r$metadata, uncertainty = r$uncertainty, denominator = r$denominator,
         records = x)
}
.cp_compare_field <- function(a, b, id, undefined = NULL) {
    if (length(a) != length(b)) return(.cp_check(id, "FAIL", "Different field lengths"))
    if (is.null(undefined)) undefined <- rep(FALSE, length(a))
    known <- !is.na(a) & !is.na(b)
    if (any(a[known] != b[known])) return(.cp_check(id, "FAIL", "Known values differ"))
    if (any((is.na(a) | is.na(b)) & !undefined))
        return(.cp_check(id, "UNVERIFIED", "Required comparison value unavailable"))
    .cp_check(id, "PASS", "Stored values agree (including jointly defined undefined states, if applicable)")
}
compare_results <- function(result_a, result_b, contract = NULL) {
    a <- .cp_validate_result(result_a)
    b <- .cp_validate_result(result_b)
    contract <- .cp_validate_contract(contract, a$domain)
    if (contract$version != "1.0" || a$domain != contract$domain || b$domain != contract$domain)
        return(.cp_audit(.cp_check("contract", "UNVERIFIED", "No common supported contract"), contract, "content_comparison"))
    ca <- .cp_canonical(a); cb <- .cp_canonical(b)
    aa <- .cp_content_checks(a); aa$id <- paste0("first.", aa$id)
    bb <- .cp_content_checks(b); bb$id <- paste0("second.", bb$id)
    checks <- list(aa, bb)
    for (n in names(ca$metadata)) checks <- c(checks, list(.cp_compare_field(ca$metadata[[n]], cb$metadata[[n]], paste0("compare.metadata.", n))))
    raw_only <- a$domain == "hypothesis" && ca$uncertainty$adjustment == "none" && cb$uncertainty$adjustment == "none"
    for (n in union(names(ca$uncertainty), names(cb$uncertainty))) {
        undef <- if (raw_only && n %in% c("family", "family_size")) TRUE else NULL
        if (a$domain == "prediction" && n == "threshold" &&
            ca$uncertainty$outcome_type == "continuous" && cb$uncertainty$outcome_type == "continuous") undef <- TRUE
        checks <- c(checks, list(.cp_compare_field(ca$uncertainty[[n]], cb$uncertainty[[n]],
            paste0("compare.uncertainty.", n), undef)))
    }
    if (a$domain == "simulation") checks <- c(checks, list(.cp_compare_field(ca$denominator, cb$denominator, "compare.denominator")))
    if (!identical(ca$key, cb$key) || !identical(ca$records[ca$key], cb$records[cb$key])) {
        checks <- c(checks, list(.cp_check("compare.keys", "FAIL", "Different keyed record identities")))
    } else {
        checks <- c(checks, list(.cp_check("compare.keys", "PASS", "Same unordered keyed record identities")))
        for (n in setdiff(names(ca$records), ca$key)) {
            undef <- NULL
            if (n == "rate" && a$domain == "simulation")
                undef <- .cp_rate_state(ca$records, ca$denominator) == "undefined" & .cp_rate_state(cb$records, cb$denominator) == "undefined"
            if (raw_only && n == "p_adjusted") undef <- rep(TRUE, nrow(ca$records))
            if (a$domain == "comparison" && n %in% c("lower","upper") &&
                !a$uncertainty$kind %in% c("bar_interval","dot_interval") && !b$uncertainty$kind %in% c("bar_interval","dot_interval")) undef <- rep(TRUE,nrow(ca$records))
            if (a$domain == "scientific_data") {
                if (n %in% c("lower", "upper") && ca$uncertainty$bounds == "no" && cb$uncertainty$bounds == "no") undef <- rep(TRUE,nrow(ca$records))
                if (!identical(typeof(ca$records[[n]]),typeof(cb$records[[n]])) ||
                    !identical(is.na(ca$records[[n]]),is.na(cb$records[[n]]))) {
                    checks <- c(checks,list(.cp_check(paste0("compare.records.",n),"FAIL","Coordinate type or availability differs")))
                    next
                }
            }
            checks <- c(checks, list(.cp_compare_field(ca$records[[n]], cb$records[[n]], paste0("compare.records.", n), undef)))
        }
    }
    .cp_audit(do.call(rbind, checks), contract, "content_comparison")
}
