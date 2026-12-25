# CP4B: imported hypothesis-test content; no recalibration or inference certification.
# The common cp_result uncertainty slot carries a domain-specific test descriptor.
.cp_family_size <- function(x) {
    if (!typeof(x) %in% c("integer", "double") || is.object(x) ||
        length(x) != 1L || !is.null(dim(x)) || is.nan(x) ||
        (!is.na(x) && (!is.finite(x) || x < 1 || x > 2^53 - 1 || x != floor(x))))
        .cp_error("family_size must be a positive exact integer <= 2^53-1 or NA_real_")
    as.double(x)
}
hypothesis_result <- function(data, key, statistic, p_raw, null_hypothesis,
                              alternative, target, statistic_name, calibration,
                              alpha, adjustment, decision_basis,
                              p_adjusted = NULL, family = NA_character_,
                              family_size = NA_real_, context = NA_character_,
                              method = NA_character_, provenance = NA_character_) {
    roles <- c("statistic", "p_raw", "p_adjusted", "null_hypothesis", "alternative", "decision")
    bindings <- list(statistic = statistic, p_raw = p_raw)
    if (!is.null(p_adjusted)) bindings$p_adjusted <- p_adjusted
    # Validate each binding before combining it with other columns.
    text_bindings <- vapply(list(null_hypothesis, alternative), .cp_text,
        character(1), name = "hypothesis binding", unknown = FALSE)
    numeric_bindings <- vapply(bindings, .cp_text, character(1),
        name = "numeric binding", unknown = FALSE)
    records <- .cp_records(data, key, bindings)
    if (any(key %in% roles) || anyDuplicated(c(key, numeric_bindings, text_bindings)) ||
        !all(text_bindings %in% names(data))) .cp_error("Missing, ambiguous or reserved hypothesis role binding")
    if (is.null(p_adjusted)) records$p_adjusted <- rep(NA_real_, nrow(records))
    for (n in c("p_raw", "p_adjusted")) {
        if (any(records[[n]] < 0 | records[[n]] > 1, na.rm = TRUE))
            .cp_error(n, " must be in [0,1] or NA")
    }
    records$null_hypothesis <- .cp_text_column(data[[text_bindings[1L]]], "null_hypothesis")
    records$alternative <- .cp_text_column(data[[text_bindings[2L]]], "alternative")
    adjustment <- .cp_text(adjustment, "adjustment", FALSE)
    decision_basis <- .cp_choice(decision_basis, c("raw", "adjusted"), "decision_basis")
    family <- .cp_text(family, "family")
    family_size <- .cp_family_size(family_size)
    alpha <- .cp_level(alpha)
    if (adjustment == "none") {
        if (decision_basis != "raw" || any(!is.na(records$p_adjusted)) ||
            !is.na(family) || !is.na(family_size))
            .cp_error("Unadjusted tests require raw decisions and no adjustment family or adjusted probabilities")
    } else if (!is.na(family_size) && family_size < nrow(records)) {
        .cp_error("family_size cannot be smaller than the represented record count")
    }
    p <- records[[if (decision_basis == "raw") "p_raw" else "p_adjusted"]]
    # This is only the explicitly registered deterministic threshold rule.
    records$decision <- rep(NA_character_, length(p))
    if (!is.na(alpha)) {
        known <- !is.na(p)
        records$decision[known] <- ifelse(p[known] <= alpha, "reject", "do_not_reject")
    }
    descriptor <- list(statistic_name = .cp_text(statistic_name, "statistic_name"),
        calibration = .cp_text(calibration, "calibration"), alpha = alpha,
        adjustment = adjustment, decision_basis = decision_basis,
        family = family, family_size = family_size)
    .cp_new_result("hypothesis", records, key,
        .cp_target(target, "test-specific", context, method), descriptor, NULL, provenance)
}

hypothesis_from_table <- function(data, target, statistic_name, calibration,
                                  alpha, adjustment, decision_basis,
                                  family = NA_character_, family_size = NA_real_,
                                  context = NA_character_, method = NA_character_,
                                  provenance = NA_character_, key = "hypothesis_id",
                                  statistic = "statistic", p_raw = "p.value",
                                  null_hypothesis = "null_hypothesis", alternative = "alternative",
                                  p_adjusted = NULL) {
    hypothesis_result(data, key, statistic, p_raw, null_hypothesis, alternative,
        target, statistic_name, calibration, alpha, adjustment, decision_basis,
        p_adjusted, family, family_size, context, method, provenance)
}

.cp_hypothesis_checks <- function(r) {
    u <- r$uncertainty
    fields <- names(u)
    roles <- c("statistic", "p_raw", "p_adjusted", "null_hypothesis", "alternative", "decision")
    if (u$adjustment == "none") {
        fields <- setdiff(fields, c("family", "family_size"))
        roles <- setdiff(roles, "p_adjusted")
    }
    c(lapply(fields, function(n) .cp_available(u[[n]], paste0("test.", n))),
        lapply(roles, function(n) .cp_available(r$records[[n]], paste0("records.", n))),
        list(.cp_check("decision_rule", if (anyNA(r$records$decision)) "UNVERIFIED" else "PASS",
            "Derived deterministic p <= alpha decisions; no verification of calibration or adjustment validity")))
}
