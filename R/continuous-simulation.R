# CP4D: replication-level continuous errors, with observed-case summaries.
# The sampling declaration applies to observed errors within each configuration.
continuous_simulation_result <- function(data, key, replication, estimate, truth,
                                         target, unit, context = NA_character_,
                                         method = NA_character_, provenance = NA_character_,
                                         sampling = "none") {
    replication <- .cp_text(replication, "replication", FALSE)
    if (!is.character(key) || !length(key) || anyNA(key) ||
        anyDuplicated(c(key, replication))) .cp_error("Invalid configuration or replication keys")
    roles <- c("estimate", "truth", "error", "available")
    if (any(c(key, replication) %in% roles)) .cp_error("Keys collide with continuous simulation roles")
    records <- .cp_records(data, c(key, replication), list(estimate = estimate, truth = truth))
    if (anyNA(records$truth)) .cp_error("Every replication requires a known finite truth")
    records$error <- records$estimate - records$truth
    if (any(!is.finite(records$error[!is.na(records$estimate)])))
        .cp_error("Estimation error is outside supported finite numeric range")
    records$available <- as.double(!is.na(records$estimate))
    sampling <- .cp_choice(sampling, c("none", "iid_observed_errors"), "sampling")
    .cp_new_result("continuous_simulation", records, c(key, replication),
        .cp_target(target, unit, context, method),
        list(replication = replication, sampling = sampling), NULL, provenance)
}

.cp_continuous_checks <- function(r) {
    list(.cp_check("replication_accounting", "PASS",
        "Unique declared eligible replications; finite truths; availability and errors derived from estimates"),
        .cp_check("estimate_availability", if (any(r$records$available == 0)) "UNVERIFIED" else "PASS",
            "Missing estimates are retained; their unknown errors are not certified"),
        .cp_check("sampling_declaration", "PASS", "Explicit sampling choice; sampling validity is not verified"))
}

continuous_simulation_diagnostics <- function(result) {
    r <- .cp_validate_result(result)
    if (r$domain != "continuous_simulation") .cp_error("Expected a continuous simulation result")
    # Canonical order makes floating point reductions reproducible under row permutation.
    d <- .cp_canonical(r)$records
    key <- sort(setdiff(r$key, r$uncertainty$replication), method = "radix")
    roles <- c("eligible", "observed", "missing", "availability", "truth_min", "truth_max",
        "bias", "error_variance", "error_sd", "mse", "rmse", "mae", "variance_component",
        "decomposition_residual", "mcse_bias", "mcse_mse", "mcse_rmse_delta", "mcse_mae", "sampling")
    if (any(key %in% roles)) .cp_error("Configuration keys collide with diagnostic columns")
    g <- .cp_group_rows(d, key, r$uncertainty$replication)
    d <- g$data
    out <- g$heads; rownames(out) <- NULL
    values <- lapply(g$groups, function(i) {
        e <- d$error[i]; e <- e[!is.na(e)]; m <- length(e); N <- length(i)
        ans <- stats::setNames(rep(NA_real_, length(roles)-1L), roles[roles != "sampling"])
        ans[c("eligible", "observed", "missing", "availability", "truth_min", "truth_max")] <-
            c(N, m, N-m, m/N, min(d$truth[i]), max(d$truth[i]))
        if (m > 0L) {
            sq <- e^2
            if (any(!is.finite(sq)) || any(e != 0 & sq == 0))
                .cp_error("Squared errors outside supported numeric range")
            ans[c("bias", "mse", "rmse", "mae")] <- c(mean(e), mean(sq), sqrt(mean(sq)), mean(abs(e)))
            # m=1 has a zero centered empirical second moment but no sample variance.
            ans["variance_component"] <- 0
            if (m > 1L) {
                v <- stats::var(e)
                ans[c("error_variance", "error_sd", "variance_component")] <- c(v, sqrt(v), (m-1)/m*v)
                if (r$uncertainty$sampling == "iid_observed_errors") {
                    ans[c("mcse_bias", "mcse_mse", "mcse_mae")] <-
                        c(sqrt(v), stats::sd(sq), stats::sd(abs(e)))/sqrt(m)
                    if (ans["rmse"] > 0)
                        ans["mcse_rmse_delta"] <- ans["mcse_mse"]/(2*ans["rmse"])
                }
            }
            ans["decomposition_residual"] <- ans["mse"] - ans["bias"]^2 - ans["variance_component"]
        }
        if (any(is.infinite(ans) | is.nan(ans))) .cp_error("Summary arithmetic outside supported finite numeric range")
        ans
    })
    mat <- do.call(rbind, values)
    for (field in colnames(mat)) out[[field]] <- unname(mat[,field])
    out$sampling <- r$uncertainty$sampling
    out
}
