# CP4E: paired predictions and observations, not a fitting or calibration engine.
prediction_result <- function(data, key, observation, actual, predicted, target, unit,
                              outcome_type, evaluation, threshold = NA_real_,
                              context = NA_character_, method = NA_character_,
                              provenance = NA_character_) {
    observation <- .cp_text(observation, "observation", FALSE)
    if (!is.character(key) || !length(key) || anyNA(key) ||
        anyDuplicated(c(key, observation))) .cp_error("Invalid configuration or observation keys")
    roles <- c("actual", "predicted", "actual_available", "prediction_available")
    if (any(c(key, observation) %in% roles)) .cp_error("Keys collide with prediction roles")
    d <- .cp_records(data, c(key, observation), list(actual=actual, predicted=predicted))
    outcome_type <- .cp_choice(outcome_type, c("continuous", "binary"), "outcome_type")
    threshold <- .cp_num(threshold, "threshold")
    if (length(threshold) != 1L) .cp_error("Threshold must be scalar")
    if (outcome_type == "binary") {
        if (any(!is.na(d$actual) & !d$actual %in% c(0,1))) .cp_error("Binary actual must be 0, 1 or NA")
        if (any(d$predicted < 0 | d$predicted > 1, na.rm=TRUE)) .cp_error("Predicted probabilities must be in [0,1]")
        if (is.na(threshold) || threshold < 0 || threshold > 1) .cp_error("Binary classification requires explicit threshold in [0,1]")
        if (!identical(.cp_text(unit,"unit",FALSE), "probability")) .cp_error("Binary predictions require unit='probability'")
    } else if (!is.na(threshold)) .cp_error("Threshold is inapplicable to continuous predictions")
    d$actual_available <- as.double(!is.na(d$actual))
    d$prediction_available <- as.double(!is.na(d$predicted))
    .cp_new_result("prediction", d, c(key,observation), .cp_target(target,unit,context,method),
        list(observation=observation, outcome_type=outcome_type,
             evaluation=.cp_text(evaluation,"evaluation"), threshold=threshold), NULL, provenance)
}
.cp_prediction_checks <- function(r) {
    list(.cp_check("pair_accounting", "PASS", "Unique declared observation identities and derived availability indicators"),
         .cp_check("pair_availability", if (any(r$records$actual_available==0 | r$records$prediction_available==0)) "UNVERIFIED" else "PASS",
             "Missing actuals or predictions are retained; unknown pairs are not certified"),
         .cp_available(r$uncertainty$evaluation,"evaluation"),
         .cp_check("prediction_type", "PASS", "Declared type and threshold validated; predictive validity and evaluation design not verified"))
}
.cp_prediction_groups <- function(r, reserved) {
    d <- .cp_canonical(r)$records
    key <- sort(setdiff(r$key,r$uncertainty$observation),method="radix")
    if (any(key %in% reserved)) .cp_error("Configuration keys collide with diagnostic columns")
    g <- .cp_group_rows(d, key, r$uncertainty$observation)
    list(data = g$data, key = key, groups = g$groups, heads = g$heads)
}
.cp_pred_ratio <- function(a,b) if (b==0) NA_real_ else a/b
prediction_diagnostics <- function(result) {
    r <- .cp_validate_result(result)
    if (r$domain!="prediction") .cp_error("Expected prediction result")
    base <- c("eligible","actual_observed","prediction_observed","paired","unpaired","pair_availability")
    binary <- r$uncertainty$outcome_type=="binary"
    metrics <- if (binary) c("brier","mean_probability","event_rate","tp","fp","tn","fn","accuracy","sensitivity","specificity","precision") else c("mean_error","mae","mse","rmse")
    g <- .cp_prediction_groups(r,c(base,metrics,"threshold","outcome_type","evaluation"))
    vals <- lapply(g$groups,function(i) {
        a <- g$data$actual[i]; p <- g$data$predicted[i]; ok <- !is.na(a)&!is.na(p); m <- sum(ok); N <- length(i)
        ans <- stats::setNames(rep(NA_real_,length(c(base,metrics))),c(base,metrics))
        ans[base] <- c(N,sum(!is.na(a)),sum(!is.na(p)),m,N-m,m/N)
        a <- a[ok]; p <- p[ok]
        if (binary) {
            c1 <- p>=r$uncertainty$threshold
            tp <- sum(c1 & a==1); fp <- sum(c1 & a==0); tn <- sum(!c1 & a==0); fn <- sum(!c1 & a==1)
            ans[c("tp","fp","tn","fn")] <- c(tp,fp,tn,fn)
            ans[c("accuracy","sensitivity","specificity","precision")] <- c(.cp_pred_ratio(tp+tn,m),.cp_pred_ratio(tp,tp+fn),.cp_pred_ratio(tn,tn+fp),.cp_pred_ratio(tp,tp+fp))
            if (m>0) ans[c("brier","mean_probability","event_rate")] <- c(mean((p-a)^2),mean(p),mean(a))
        } else if (m>0) {
            e <- p-a; sq <- e^2
            if (any(!is.finite(e)|!is.finite(sq)) || any(e!=0 & sq==0)) .cp_error("Prediction errors outside supported numeric range")
            ans[metrics] <- c(mean(e),mean(abs(e)),mean(sq),sqrt(mean(sq)))
        }
        if (any(is.nan(ans)|is.infinite(ans))) .cp_error("Prediction summary outside supported numeric range")
        ans
    })
    out <- g$heads; rownames(out) <- NULL; mat <- do.call(rbind,vals)
    for (field in colnames(mat)) out[[field]] <- unname(mat[,field])
    out$outcome_type <- r$uncertainty$outcome_type; out$evaluation <- r$uncertainty$evaluation
    if (binary) out$threshold <- r$uncertainty$threshold
    out
}
prediction_calibration <- function(result, breaks) {
    r <- .cp_validate_result(result)
    if (r$domain!="prediction" || r$uncertainty$outcome_type!="binary") .cp_error("Calibration requires binary probability predictions")
    breaks <- .cp_num(breaks,"breaks")
    if (length(breaks)<2L || anyNA(breaks) || breaks[1L]!=0 || breaks[length(breaks)]!=1 || any(diff(breaks)<=0)) .cp_error("Breaks must strictly increase from 0 to 1")
    fields <- c("bin","lower","upper","paired","events","mean_probability","event_rate","evaluation")
    g <- .cp_prediction_groups(r,fields); k <- length(breaks)-1L
    rows <- lapply(seq_along(g$groups),function(j) {
        i <- g$groups[[j]]; a <- g$data$actual[i]; p <- g$data$predicted[i]; ok <- !is.na(a)&!is.na(p); a <- a[ok]; p <- p[ok]
        bin <- findInterval(p,breaks,rightmost.closed=TRUE,all.inside=TRUE)
        out <- g$heads[rep(j,k),,drop=FALSE]; rownames(out) <- NULL
        out$bin <- seq_len(k); out$lower <- breaks[-length(breaks)]; out$upper <- breaks[-1L]
        out$paired <- out$events <- numeric(k); out$mean_probability <- out$event_rate <- rep(NA_real_,k)
        for (b in seq_len(k)) {
            use <- bin==b; n <- sum(use); out$paired[b] <- n; out$events[b] <- sum(a[use])
            if (n>0) { out$mean_probability[b] <- mean(p[use]); out$event_rate[b] <- mean(a[use]) }
        }
        out$evaluation <- r$uncertainty$evaluation; out
    })
    out <- do.call(rbind,rows); rownames(out) <- NULL; out
}
