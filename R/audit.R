.cp_check <- function(id, status, detail) {
    data.frame(id = id, status = status, detail = detail, stringsAsFactors = FALSE)
}
.cp_logic <- function(status, op = "AND") {
    if (!is.character(status) || !length(status) || anyNA(status) ||
        !all(status %in% c("PASS", "FAIL", "UNVERIFIED"))) .cp_error("Invalid audit status")
    op <- .cp_choice(op, c("AND", "OR"), "logic operator")
    if (op == "AND") {
        if (any(status == "FAIL")) return("FAIL")
        if (all(status == "PASS")) return("PASS")
    } else {
        if (any(status == "PASS")) return("PASS")
        if (all(status == "FAIL")) return("FAIL")
    }
    "UNVERIFIED"
}
.cp_audit <- function(checks, contract, scope) {
    structure(list(scope = scope, status = .cp_logic(checks$status),
        contract = contract, checks = checks,
        limitations = c("Declared statistical content only; no graphical or artifact verification.",
            "No verification of the underlying scientific analysis or user declarations.",
            "Numeric comparisons use exact stored binary64 values, not exact real arithmetic.")),
        class = "cp_audit")
}
print.cp_audit <- function(x, ...) {
    cat("ScientiVis ", x$scope, " audit: ", x$status, "\n", sep = "")
    print(x$checks, row.names = FALSE)
    invisible(x)
}
.cp_available <- function(x, name) {
    if (anyNA(x)) .cp_check(name, "UNVERIFIED", "Required value or declaration unavailable")
    else .cp_check(name, "PASS", "Required value or declaration present")
}
.cp_rate_state <- function(records, denominator) {
    d <- records[[denominator]]
    ifelse(is.na(records$rate), ifelse(d == 0, "undefined", "unknown"), "known")
}
.cp_rate_checks <- function(r) {
    x <- r$records
    d <- x[[r$denominator]]
    expected <- rep(NA_real_, length(d))
    good <- d > 0
    expected[good] <- x$events[good] / d[good]
    # The contract specifies the binary64 quotient, not an arbitrary tolerance.
    invalid <- (!good & !is.na(x$rate)) | (good & !is.na(x$rate) & x$rate != expected)
    unknown <- good & is.na(x$rate)
    if (any(invalid)) .cp_check("rate_arithmetic", "FAIL", "Reported rate differs from the declared stored quotient or is numeric with zero denominator")
    else if (any(unknown)) .cp_check("rate_arithmetic", "UNVERIFIED", "Rate unavailable despite nonzero denominator")
    else .cp_check("rate_arithmetic", "PASS", "Rates match stored quotients; zero denominators are undefined")
}
.cp_content_checks <- function(r) {
    checks <- lapply(names(r$metadata), function(n) .cp_available(r$metadata[[n]], paste0("metadata.", n)))
    if (r$domain == "estimation") {
        checks <- c(checks, lapply(names(r$uncertainty), function(n) .cp_available(r$uncertainty[[n]], paste0("uncertainty.", n))),
            lapply(c("estimate", "lower", "upper"), function(n) .cp_available(r$records[[n]], paste0("records.", n))))
    } else if (r$domain == "hypothesis") {
        checks <- c(checks, .cp_hypothesis_checks(r))
    } else if (r$domain == "continuous_simulation") {
        checks <- c(checks, .cp_continuous_checks(r))
    } else if (r$domain == "prediction") {
        checks <- c(checks, .cp_prediction_checks(r))
    } else if (r$domain == "model_comparison") {
        checks <- c(checks, .cp_model_checks(r))
    } else if (r$domain == "computation") {
        checks <- c(checks, .cp_computation_checks(r))
    } else if (r$domain == "reference_comparison") {
        checks <- c(checks, .cp_reference_checks(r))
    } else if (r$domain == "scientific_data") {
        checks <- c(checks, .cp_generic_checks(r))
    } else if (r$domain == "comparison") {
        fields <- c("category_value","series_value","value",if(r$uncertainty$kind %in% c("bar_interval","dot_interval"))c("lower","upper"))
        checks <- c(checks,lapply(fields,function(n) .cp_available(r$records[[n]],paste0("records.",n))))
    } else if (r$domain == "relationship") {
        checks <- c(checks,lapply(c("first_value","second_value","series_value"),function(n) .cp_available(r$records[[n]],paste0("records.",n))))
    } else if (r$domain == "distribution") {
        checks <- c(checks,list(.cp_available(r$records$observation,"records.observation")))
    } else {
        checks <- c(checks, list(.cp_rate_checks(r)))
    }
    do.call(rbind, checks)
}
audit_result <- function(result, contract = NULL) {
    result <- .cp_validate_result(result)
    contract <- .cp_validate_contract(contract, result$domain)
    if (contract$domain != result$domain || contract$version != "1.0") {
        return(.cp_audit(.cp_check("contract", "UNVERIFIED", "Unsupported contract domain or version"), contract, "content"))
    }
    .cp_audit(.cp_content_checks(result), contract, "content")
}
