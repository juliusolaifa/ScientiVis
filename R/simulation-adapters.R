# CP4C: count and replication bridges to the original simulation domain.
simulation_from_counts <- function(data, key, denominator, target,
                                   context = NA_character_, method = NA_character_,
                                   provenance = NA_character_, eligible = "eligible",
                                   observed = "observed", events = "events") {
    d <- .cp_records(data, key, list(eligible = eligible, observed = observed,
        events = events), c("eligible", "observed", "events"))
    if ("rate" %in% key) .cp_error("Key names cannot collide with rate")
    if (any(d$events > d$observed | d$observed > d$eligible))
        .cp_error("Require events <= observed <= eligible")
    denominator <- .cp_choice(denominator, c("observed", "eligible"), "denominator")
    n <- d[[denominator]]
    d$rate <- rep(NA_real_, nrow(d))
    good <- n > 0
    d$rate[good] <- d$events[good] / n[good]
    simulation_result(d, key, "eligible", "observed", "events", "rate",
        denominator, target, context, method, provenance)
}

simulation_from_replications <- function(data, key, replication, outcome,
                                         denominator, target, context = NA_character_,
                                         method = NA_character_, provenance = NA_character_) {
    # Every supplied row is an eligible replication. NA is a missing outcome.
    # No omitted rows, eligibility weights, or failure definitions are inferred.
    replication <- .cp_text(replication, "replication", FALSE)
    outcome <- .cp_text(outcome, "outcome", FALSE)
    if (!is.character(key) || !length(key) || anyNA(key) ||
        anyDuplicated(c(key, replication, outcome))) .cp_error("Invalid or overlapping replication bindings")
    ids <- .cp_keys(data, c(key, replication))
    if (!outcome %in% names(data)) .cp_error("Missing outcome column")
    y <- data[[outcome]]
    if (is.logical(y) && !is.object(y) && is.null(dim(y))) y <- as.double(y)
    y <- .cp_num(y, "outcome")
    if (any(!is.na(y) & !y %in% c(0, 1))) .cp_error("Outcomes must be logical or numeric 0, 1, NA")
    if (any(key %in% c("eligible", "observed", "events", "rate")))
        .cp_error("Key names cannot collide with reserved numerical roles")
    # Sort exact composite identities, not delimiter-joined strings.
    g <- .cp_group_rows(ids, key, indices = FALSE)
    y <- y[g$order]; group <- g$group
    d <- g$heads; rownames(d) <- NULL
    ng <- nrow(d)
    d$eligible <- as.double(tabulate(group, nbins = ng))
    d$observed <- as.double(tabulate(group[!is.na(y)], nbins = ng))
    d$events <- as.double(tabulate(group[which(y == 1)], nbins = ng))
    simulation_from_counts(d, key, denominator, target, context, method, provenance)
}

simulation_diagnostics <- function(result, sampling = "none") {
    r <- .cp_validate_result(result)
    if (r$domain != "simulation") .cp_error("Expected a simulation result")
    sampling <- .cp_choice(sampling, c("none", "iid_bernoulli"), "sampling")
    if (.cp_rate_checks(r)$status != "PASS")
        .cp_error("Diagnostics require consistent and available declared rates")
    d <- .cp_canonical(r)$records
    fields <- c("missing", "availability", "conditional_rate", "eligible_event_rate",
        "completion_lower", "completion_upper", "denominator", "sampling", "mcse")
    if (any(r$key %in% fields)) .cp_error("Key names collide with diagnostic columns")
    quotient <- function(a, b) {
        v <- rep(NA_real_, length(b)); ok <- b > 0
        v[ok] <- a[ok] / b[ok]; v
    }
    d$missing <- d$eligible - d$observed
    d$availability <- quotient(d$observed, d$eligible)
    d$conditional_rate <- quotient(d$events, d$observed)
    d$eligible_event_rate <- quotient(d$events, d$eligible)
    d$completion_lower <- d$eligible_event_rate
    d$completion_upper <- quotient(d$eligible - (d$observed - d$events), d$eligible)
    d$denominator <- r$denominator
    d$sampling <- sampling
    d$mcse <- rep(NA_real_, nrow(d))
    if (sampling == "iid_bernoulli") {
        good <- d[[r$denominator]] > 0
        p <- d$rate[good]
        d$mcse[good] <- sqrt(p * (1 - p) / d[[r$denominator]][good])
    }
    d
}
