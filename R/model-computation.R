# CP4F: imported model-fit and computational evidence, not certification.
.cp_optional_count <- function(x, name, minimum=0) {
    x <- .cp_num(x,name)
    if (any(x < minimum | x > 2^53-1 | x != floor(x),na.rm=TRUE))
        .cp_error(name," must contain exact integer counts in range or NA")
    x
}
model_comparison_result <- function(data, key, log_likelihood, parameters, sample_size,
                                    target, data_id, likelihood_convention, sample_size_definition,
                                    likelihood_status, comparability,
                                    context=NA_character_, method=NA_character_, provenance=NA_character_) {
    d <- .cp_records(data,key,list(log_likelihood=log_likelihood,parameters=parameters,sample_size=sample_size))
    d$parameters <- .cp_optional_count(d$parameters,"parameters")
    d$sample_size <- .cp_optional_count(d$sample_size,"sample_size",1)
    u <- list(data_id=.cp_text(data_id,"data_id"),
        likelihood_convention=.cp_text(likelihood_convention,"likelihood_convention"),
        sample_size_definition=.cp_text(sample_size_definition,"sample_size_definition"),
        likelihood_status=.cp_choice(likelihood_status,c("reported_maximum","evaluated"),"likelihood_status"),
        comparability=.cp_choice(comparability,c("declared_comparable","not_comparable","unknown"),"comparability"))
    .cp_new_result("model_comparison",d,key,.cp_target(target,"log-likelihood",context,method),u,NULL,provenance)
}
.cp_model_checks <- function(r) {
    c(lapply(names(r$uncertainty),function(n) .cp_available(r$uncertainty[[n]],paste0("model.",n))),
      lapply(c("log_likelihood","parameters","sample_size"),function(n) .cp_available(r$records[[n]],paste0("records.",n))),
      list(.cp_check("comparability_declaration",if (r$uncertainty$comparability=="unknown") "UNVERIFIED" else "PASS",
         "Comparability is a declaration, not a verified property; reported maxima are not certified")))
}
model_comparison_diagnostics <- function(result, reference=NULL) {
    r <- .cp_validate_result(result)
    if (r$domain!="model_comparison") .cp_error("Expected model_comparison result")
    d <- .cp_canonical(r)$records; u <- r$uncertainty; keys <- sort(r$key,method="radix")
    if (any(keys %in% c("aic","bic","delta_aic","delta_bic","reference"))) .cp_error("Key collides with diagnostic column")
    d$aic <- d$bic <- rep(NA_real_,nrow(d))
    if (u$likelihood_status=="reported_maximum") {
        d$aic <- -2*d$log_likelihood+2*d$parameters
        d$bic <- -2*d$log_likelihood+d$parameters*log(d$sample_size)
        if (any(is.infinite(d$aic)|is.nan(d$aic)|is.infinite(d$bic)|is.nan(d$bic)))
            .cp_error("Nonfinite information criterion arithmetic")
    }
    if (!is.null(reference)) {
        if (u$likelihood_status!="reported_maximum" || u$comparability!="declared_comparable" ||
            anyNA(c(u$data_id,u$likelihood_convention,u$sample_size_definition)) ||
            anyNA(d$sample_size) || length(unique(d$sample_size))!=1L)
            .cp_error("Reference differences require declared comparable maxima, known declarations and common sample size")
        if (!is.character(reference) || is.object(reference) || !is.null(dim(reference)) ||
            length(reference)!=length(keys) || is.null(names(reference)) || anyNA(names(reference)) ||
            anyDuplicated(names(reference)) || !setequal(names(reference),keys) || anyNA(reference))
            .cp_error("Reference must be a named character vector with exactly the key fields")
        hit <- rep(TRUE,nrow(d))
        for (k in keys) hit <- hit & d[[k]]==.cp_text(reference[[k]],"reference key",FALSE)
        if (sum(hit)!=1L || anyNA(c(d$aic[hit],d$bic[hit]))) .cp_error("Reference is absent or has unavailable criteria")
        d$reference <- hit
        d$delta_aic <- d$aic-d$aic[hit]; d$delta_bic <- d$bic-d$bic[hit]
        if (any(is.infinite(d$delta_aic)|is.nan(d$delta_aic)|is.infinite(d$delta_bic)|is.nan(d$delta_bic)))
            .cp_error("Nonfinite reference difference arithmetic")
    }
    d
}

computation_result <- function(data,key,runtime,iterations,numerical_error,tolerance,time_budget,
                               convergence,failure_category,target,time_unit,convergence_criterion,
                               error_measure,error_reference,environment,workload,
                               context=NA_character_,method=NA_character_,provenance=NA_character_) {
    bindings <- list(runtime=runtime,iterations=iterations,numerical_error=numerical_error,
        tolerance=tolerance,time_budget=time_budget)
    cols <- vapply(bindings,.cp_text,character(1),name="numeric binding",unknown=FALSE)
    txt <- vapply(list(convergence,failure_category),.cp_text,character(1),name="text binding",unknown=FALSE)
    d <- .cp_records(data,key,bindings)
    if (any(key %in% c("convergence","failure_category")) || anyDuplicated(c(key,cols,txt)) ||
        !all(txt %in% names(data))) .cp_error("Missing, ambiguous or reserved computational role binding")
    d$iterations <- .cp_optional_count(d$iterations,"iterations")
    for (n in c("runtime","numerical_error","tolerance","time_budget"))
        if (any(d[[n]]<0,na.rm=TRUE)) .cp_error(n," must be nonnegative or NA")
    d$convergence <- .cp_text_column(data[[txt[1L]]],"convergence")
    d$failure_category <- .cp_text_column(data[[txt[2L]]],"failure_category")
    if (any(!is.na(d$convergence) & !d$convergence %in% c("converged","not_converged","failed")))
        .cp_error("Unsupported reported convergence status")
    if (any((d$convergence=="converged" & d$failure_category!="none") |
            (d$convergence=="failed" & d$failure_category=="none"),na.rm=TRUE))
        .cp_error("Contradictory convergence and failure category declarations")
    time_unit <- .cp_choice(time_unit,c("seconds","milliseconds","minutes","hours"),"time_unit")
    u <- list(convergence_criterion=.cp_text(convergence_criterion,"convergence_criterion"),
        error_measure=.cp_text(error_measure,"error_measure"),error_reference=.cp_text(error_reference,"error_reference"),
        environment=.cp_text(environment,"environment"),workload=.cp_text(workload,"workload"))
    .cp_new_result("computation",d,key,.cp_target(target,time_unit,context,method),u,NULL,provenance)
}
.cp_computation_checks <- function(r) {
    c(lapply(names(r$uncertainty),function(n) .cp_available(r$uncertainty[[n]],paste0("computation.",n))),
      lapply(setdiff(names(r$records),r$key),function(n) .cp_available(r$records[[n]],paste0("records.",n))),
      list(.cp_check("scope", "PASS", "Reported convergence, error and resource declarations only; no global-optimality or accuracy certification")))
}
computation_diagnostics <- function(result) {
    r <- .cp_validate_result(result)
    if (r$domain!="computation") .cp_error("Expected computation result")
    d <- .cp_canonical(r)$records
    if (any(r$key %in% c("error_screen","budget_screen"))) .cp_error("Key collides with diagnostic column")
    screen <- function(value,limit) {
        out <- rep("UNVERIFIED",length(value)); known <- !is.na(value)&!is.na(limit)
        out[known] <- ifelse(value[known]<=limit[known],"MEETS","EXCEEDS")
        out
    }
    d$error_screen <- screen(d$numerical_error,d$tolerance)
    if (anyNA(c(r$uncertainty$error_measure,r$uncertainty$error_reference))) d$error_screen[] <- "UNVERIFIED"
    d$budget_screen <- screen(d$runtime,d$time_budget)
    d
}
