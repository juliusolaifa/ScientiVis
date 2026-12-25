# CP2A: deliberately restricted, declarative result objects.
.cp_error <- function(...) stop(..., call. = FALSE)
.cp_text <- function(x, name, unknown = TRUE) {
    if (!is.character(x) || length(x) != 1L || is.object(x) ||
        (!unknown && is.na(x)) || (!is.na(x) && !nzchar(trimws(x))))
        .cp_error(name, " must be a nonempty character scalar", if (unknown) " or NA_character_")
    if (is.na(x)) return(NA_character_)
    if (Encoding(x) == "bytes") .cp_error(name, " cannot be byte-encoded")
    enc2utf8(unname(x))
}
.cp_level <- function(x) {
    if (!typeof(x) %in% c("integer", "double") || is.object(x) || length(x) != 1L || is.nan(x) ||
        (!is.na(x) && (!is.finite(x) || x <= 0 || x >= 1)))
        .cp_error("level must be a number strictly between 0 and 1, or NA_real_")
    as.double(x)
}
.cp_choice <- function(x, choices, name) {
    x <- .cp_text(x, name, FALSE)
    if (!x %in% choices) .cp_error("Unsupported ", name, ": ", x)
    x
}
.cp_names <- function(x, expected, name) {
    if (!is.list(x) || !identical(names(x), expected)) .cp_error("Invalid ", name, " schema")
}
.cp_keys <- function(data, keys) {
    if (!is.data.frame(data) || !identical(class(data), "data.frame") || nrow(data) < 1L ||
        anyDuplicated(names(data)) || anyNA(names(data))) .cp_error("Use a nonempty plain data.frame with unique columns")
    if (!is.character(keys) || !length(keys) || anyNA(keys) || anyDuplicated(keys) ||
        !all(nzchar(keys)) || !all(keys %in% names(data))) .cp_error("Invalid key columns")
    out <- lapply(keys, function(k) {
        x <- data[[k]]
        if (!is.character(x) || is.object(x) || !is.null(dim(x)) || anyNA(x) || any(!nzchar(trimws(x))))
            .cp_error("Keys must be nonempty character values: ", k)
        if (any(Encoding(x) == "bytes")) .cp_error("Keys cannot be byte-encoded")
        enc2utf8(unname(x))
    })
    out <- as.data.frame(unname(out), stringsAsFactors = FALSE, check.names = FALSE)
    names(out) <- unname(keys)
    if (anyDuplicated(out)) .cp_error("Duplicate statistical record keys")
    out
}
.cp_num <- function(x, name, counts = FALSE) {
    if (!typeof(x) %in% c("integer", "double") || is.object(x) || !is.null(dim(x)) || any(is.nan(x)) || any(is.infinite(x)))
        .cp_error(name, " must contain finite numeric values or NA")
    x <- as.double(x)
    if (counts && any(is.na(x) | x < 0 | x > 2^53 - 1 | x != floor(x)))
        .cp_error(name, " must contain exact nonnegative integer counts <= 2^53-1")
    x
}
.cp_records <- function(data, key, bindings, count_roles = character()) {
    keys <- .cp_keys(data, key)
    cols <- vapply(bindings, .cp_text, character(1), name = "role binding", unknown = FALSE)
    if (!all(cols %in% names(data)) || anyDuplicated(c(key, cols))) .cp_error("Missing or ambiguous role binding")
    if (any(key %in% names(bindings))) .cp_error("Key names cannot collide with reserved numerical roles")
    for (role in names(bindings)) keys[[role]] <- .cp_num(data[[cols[[role]]]], role, role %in% count_roles)
    keys
}
.cp_target <- function(target, unit, context, method) {
    list(target = .cp_text(target, "target"), unit = .cp_text(unit, "unit"),
         context = .cp_text(context, "context"), method = .cp_text(method, "method"))
}
.cp_new_result <- function(domain, records, key, metadata, uncertainty, denominator, provenance) {
    structure(list(schema_version = "1.0", domain = domain, records = records,
        key = unname(key), metadata = metadata, uncertainty = uncertainty,
        denominator = denominator, provenance = .cp_text(provenance, "provenance")), class = "cp_result")
}

estimation_result <- function(data, key, estimate, lower, upper, target,
                              uncertainty, level = NA_real_, unit = NA_character_,
                              context = NA_character_, method = NA_character_,
                              interval_method = NA_character_, scope = NA_character_,
                              provenance = NA_character_) {
    records <- .cp_records(data, key, list(estimate = estimate, lower = lower, upper = upper))
    if (any(records$lower > records$upper, na.rm = TRUE)) .cp_error("Interval lower endpoint exceeds upper endpoint")
    uncertainty <- .cp_text(uncertainty, "uncertainty")
    if (!is.na(uncertainty)) uncertainty <- .cp_choice(uncertainty,
        c("confidence_interval", "credible_interval", "prediction_interval"), "uncertainty")
    scope <- .cp_text(scope, "scope")
    if (!is.na(scope)) scope <- .cp_choice(scope, c("pointwise", "simultaneous"), "scope")
    .cp_new_result("estimation", records, key, .cp_target(target, unit, context, method),
        list(type = uncertainty, level = .cp_level(level),
             construction = .cp_text(interval_method, "interval_method"), scope = scope),
        NULL, provenance)
}

simulation_result <- function(data, key, eligible, observed, events, rate,
                              denominator, target, context = NA_character_,
                              method = NA_character_, provenance = NA_character_) {
    records <- .cp_records(data, key, list(eligible = eligible, observed = observed,
        events = events, rate = rate), c("eligible", "observed", "events"))
    if (any(records$events > records$observed | records$observed > records$eligible))
        .cp_error("Require events <= observed <= eligible")
    if (any(records$rate < 0 | records$rate > 1, na.rm = TRUE)) .cp_error("rate must be in [0,1] or NA")
    denominator <- .cp_choice(denominator, c("observed", "eligible"), "denominator")
    # Eligible denominator means observed events per eligible replication, not imputed rejection decisions.
    .cp_new_result("simulation", records, key, .cp_target(target, "proportion", context, method),
        NULL, denominator, provenance)
}

# Reconstruct and validate at every trust boundary; no mutable cached PASS.
.cp_validate_result <- function(x) {
    if (!identical(class(x), "cp_result")) .cp_error("Expected cp_result")
    .cp_names(x, c("schema_version", "domain", "records", "key", "metadata", "uncertainty", "denominator", "provenance"), "result")
    if (!identical(x$schema_version, "1.0")) .cp_error("Unsupported result schema version")
    .cp_names(x$metadata, c("target", "unit", "context", "method"), "metadata")
    m <- x$metadata
    if (identical(x$domain, "estimation")) {
        .cp_names(x$uncertainty, c("type", "level", "construction", "scope"), "uncertainty")
        u <- x$uncertainty
        if (!is.null(x$denominator)) .cp_error("Unexpected estimation denominator")
        y <- estimation_result(x$records, x$key, "estimate", "lower", "upper", m$target,
            u$type, u$level, m$unit, m$context, m$method, u$construction, u$scope, x$provenance)
    } else if (identical(x$domain, "simulation")) {
        if (!is.null(x$uncertainty) || !identical(m$unit, "proportion")) .cp_error("Invalid simulation metadata")
        y <- simulation_result(x$records, x$key, "eligible", "observed", "events", "rate",
            x$denominator, m$target, m$context, m$method, x$provenance)
    } else if (identical(x$domain, "hypothesis")) {
        .cp_names(x$uncertainty, c("statistic_name", "calibration", "alpha", "adjustment",
            "decision_basis", "family", "family_size"), "test descriptor")
        u <- x$uncertainty
        if (!is.null(x$denominator) || !identical(m$unit, "test-specific"))
            .cp_error("Invalid hypothesis metadata")
        y <- hypothesis_result(x$records, x$key, "statistic", "p_raw", "null_hypothesis",
            "alternative", m$target, u$statistic_name, u$calibration, u$alpha,
            u$adjustment, u$decision_basis, "p_adjusted", u$family, u$family_size,
            m$context, m$method, x$provenance)
    } else if (identical(x$domain, "continuous_simulation")) {
        .cp_names(x$uncertainty, c("replication", "sampling"), "continuous simulation descriptor")
        u <- x$uncertainty
        if (!is.null(x$denominator) || !u$replication %in% x$key)
            .cp_error("Invalid continuous simulation metadata")
        y <- continuous_simulation_result(x$records, setdiff(x$key, u$replication),
            u$replication, "estimate", "truth", m$target, m$unit,
            m$context, m$method, x$provenance, u$sampling)
    } else if (identical(x$domain, "prediction")) {
        .cp_names(x$uncertainty, c("observation", "outcome_type", "evaluation", "threshold"), "prediction descriptor")
        u <- x$uncertainty
        if (!is.null(x$denominator) || !u$observation %in% x$key) .cp_error("Invalid prediction metadata")
        y <- prediction_result(x$records, setdiff(x$key,u$observation), u$observation,
            "actual", "predicted", m$target, m$unit, u$outcome_type, u$evaluation,
            u$threshold, m$context, m$method, x$provenance)
    } else if (identical(x$domain, "model_comparison")) {
        .cp_names(x$uncertainty,c("data_id","likelihood_convention","sample_size_definition","likelihood_status","comparability"),"model descriptor")
        u <- x$uncertainty
        if (!is.null(x$denominator) || !identical(m$unit,"log-likelihood")) .cp_error("Invalid model comparison metadata")
        y <- model_comparison_result(x$records,x$key,"log_likelihood","parameters","sample_size",
            m$target,u$data_id,u$likelihood_convention,u$sample_size_definition,u$likelihood_status,
            u$comparability,m$context,m$method,x$provenance)
    } else if (identical(x$domain, "computation")) {
        .cp_names(x$uncertainty,c("convergence_criterion","error_measure","error_reference","environment","workload"),"computation descriptor")
        u <- x$uncertainty
        if (!is.null(x$denominator)) .cp_error("Invalid computation metadata")
        y <- computation_result(x$records,x$key,"runtime","iterations","numerical_error","tolerance","time_budget",
            "convergence","failure_category",m$target,m$unit,u$convergence_criterion,u$error_measure,
            u$error_reference,u$environment,u$workload,m$context,m$method,x$provenance)
    } else if (identical(x$domain, "reference_comparison")) {
        .cp_names(x$uncertainty, c("kind", "statistic_name", "reference_name"), "reference descriptor")
        u <- x$uncertainty
        if (!is.null(x$denominator) || !identical(m$unit, "statistic")) .cp_error("Invalid reference comparison metadata")
        y <- reference_comparison_result(x$records, x$key, "coordinate", "first", "second", u$kind,
            m$target, u$statistic_name, u$reference_name, m$context, m$method, x$provenance)
    } else if (identical(x$domain, "scientific_data")) {
        if (!is.null(x$denominator)) .cp_error("Unexpected generic denominator")
        y <- .cp_generic_result(x$records, x$key, m, x$uncertainty, x$provenance)
    } else if (identical(x$domain,"comparison")) {
        if (!is.null(x$denominator)) .cp_error("Unexpected comparison denominator")
        y <- .cp_comparison_result(x$records,x$key,m,x$uncertainty,x$provenance)
    } else if (identical(x$domain,"relationship")) {
        if (!is.null(x$denominator)) .cp_error("Unexpected relationship denominator")
        y <- .cp_relationship_result(x$records,x$key,m,x$uncertainty,x$provenance)
    } else if (identical(x$domain, "distribution")) {
        if (!is.null(x$denominator)) .cp_error("Unexpected distribution denominator")
        y <- .cp_distribution_result(x$records,x$key,m,x$uncertainty,x$provenance)
    } else .cp_error("Unsupported result domain")
    if (!identical(x, y)) .cp_error("Result is not in validated constructor form")
    y
}
