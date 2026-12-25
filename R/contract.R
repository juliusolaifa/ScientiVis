# Fixed, versioned content contracts only. No user-defined obligations in CP2A.
semantic_contract <- function(domain, version = "1.0") {
    domain <- .cp_choice(domain, c("estimation", "simulation", "hypothesis", "continuous_simulation", "prediction", "model_comparison", "computation", "reference_comparison", "scientific_data", "distribution", "relationship", "comparison"), "contract domain")
    version <- .cp_text(version, "version", FALSE)
    structure(list(id = paste0(domain, "_content"), version = version,
                   domain = domain), class = "cp_contract")
}
.cp_validate_contract <- function(contract, domain) {
    if (is.null(contract)) contract <- semantic_contract(domain)
    if (!identical(class(contract), "cp_contract")) .cp_error("Expected cp_contract")
    .cp_names(contract, c("id", "version", "domain"), "contract")
    if (!identical(contract, semantic_contract(contract$domain, contract$version)))
        .cp_error("Invalid contract")
    contract
}
