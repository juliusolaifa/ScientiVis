library(scientivis)

# Developer-authored sentinels. Expected outcomes are fixed in this file.
n <- 0L
check <- function(x) {
    stopifnot(isTRUE(x)); n <<- n + 1L
}
status <- function(x, expected) check(identical(x$status, expected))
error <- function(expr) check(inherits(tryCatch(force(expr), error = identity), "error"))
d <- data.frame(method_id = c("A", "B", "C"), value = c(2, 2.5, 1.8),
                lo = c(1.2, 1.9, .9), hi = c(2.8, 3.1, 2.7))
est <- function(data = d, level = .95, type = "confidence_interval", unit = "outcome units",
                target = "treatment effect", provenance = "source A", context = "population A") {
    estimation_result(data, "method_id", "value", "lo", "hi", target, type, level,
        unit, context, "registered methods A/B/C", "Wald", "pointwise", provenance)
}
a <- est()
status(audit_result(a), "PASS") # S01
status(compare_results(a, est(d[c(3,1,2), ])), "PASS") # S02
status(audit_result(est(level = NA_real_)), "UNVERIFIED") # S03
status(compare_results(a, est(level = .90)), "FAIL") # S04
status(compare_results(a, est(type = "credible_interval")), "FAIL") # S05
status(compare_results(est(level = NA_real_), est(level = NA_real_)), "UNVERIFIED")
status(compare_results(a, est(provenance = "source B")), "PASS")
status(compare_results(a, est(unit = "other units")), "FAIL")
status(compare_results(a, est(target = "different target", level = NA_real_)), "FAIL")
status(compare_results(a, est(context = "population B")), "FAIL")
status(compare_results(a, est(d[-1, ])), "FAIL")
changed <- d; changed$value[1] <- changed$value[1] + 1e-10
status(compare_results(a, est(changed)), "FAIL")
changed <- d; changed$method_id <- c("B", "A", "C")
status(compare_results(a, est(changed)), "FAIL")
changed <- d; changed$value[1] <- NA_real_
status(audit_result(est(changed)), "UNVERIFIED")
changed <- d; changed$value[1] <- 10 # estimate need not lie inside interval
status(audit_result(est(changed)), "PASS")
error(est(d[c(1,1,2), ])) # S09
changed <- d; changed$lo[1] <- 20; error(est(changed))
changed <- d; changed$value[1] <- Inf; error(est(changed))
changed <- d; changed$value[1] <- NaN; error(est(changed))
changed <- d; changed$value <- as.complex(changed$value); error(est(changed))
error(est(level = 1)); error(est(level = 0)); error(est(level = NaN))
error(est(type = "invented"))
mutated <- a; mutated$records$upper[1] <- -10; error(audit_result(mutated))
mutated <- a; mutated$records$extra <- 1; error(audit_result(mutated))
mutated <- a; mutated$metadata$target <- NULL; error(audit_result(mutated))
status(audit_result(a, semantic_contract("estimation", "2.0")), "UNVERIFIED")
status(audit_result(a, semantic_contract("simulation")), "UNVERIFIED")
# Binary simulation arithmetic and zero denominator semantics.
s <- data.frame(method_id = "B", N = 1000, O = 800, Y = 40, p = .05)
sim <- function(data = s, denominator = "observed") {
    simulation_result(data, "method_id", "N", "O", "Y", "p", denominator,
        "rejection event", "scenario S01", "method B")
}
b <- sim()
status(audit_result(b), "PASS") # S06
status(audit_result(sim(denominator = "eligible")), "FAIL") # S07
zero <- data.frame(method_id = "B", N = 1000, O = 0, Y = 0, p = 0)
status(audit_result(sim(zero)), "FAIL") # S08
zero$p <- NA_real_; z <- sim(zero)
status(audit_result(z), "PASS") # correctly declared mathematically undefined, not numeric
status(compare_results(z, z), "PASS")
missing <- s; missing$p <- NA_real_
status(audit_result(sim(missing)), "UNVERIFIED")
status(compare_results(sim(missing), sim(missing)), "UNVERIFIED")
correct <- s; correct$p <- .04
status(audit_result(sim(correct, "eligible")), "PASS")
status(compare_results(b, sim(correct, "eligible")), "FAIL")
status(compare_results(a, b), "UNVERIFIED")
for (bad in c(-1, .5, 2^53, NA_real_)) {
    changed <- s; changed$Y <- bad; error(sim(changed))
}
changed <- s; changed$Y <- 801; error(sim(changed))
changed <- s; changed$O <- 1001; error(sim(changed))
changed <- s; changed$p <- 1.1; error(sim(changed))
# Composite keys: identity and field order are stable; row order is irrelevant.
s2 <- rbind(s, s); s2$scenario <- c("s1", "s2")
make2 <- function(x, keys) simulation_result(x, keys, "N", "O", "Y", "p", "observed",
    "rejection event", "two scenarios", "method B")
status(compare_results(make2(s2, c("method_id", "scenario")),
                       make2(s2[2:1, ], c("scenario", "method_id"))), "PASS")
error(make2(s2[c(1,1), ], c("method_id", "scenario")))
# Exhaustive three-input truth-table reference, using Boolean completions.
logic <- getFromNamespace(".cp_logic", "scientivis")
labels <- c("PASS", "FAIL", "UNVERIFIED")
poss <- list(PASS = TRUE, FAIL = FALSE, UNVERIFIED = c(FALSE, TRUE))
for (i in labels) for (j in labels) for (k in labels) {
    combos <- expand.grid(poss[[i]], poss[[j]], poss[[k]])
    for (op in c("AND", "OR")) {
        truth <- apply(combos, 1, if (op == "AND") all else any)
        expected <- if (all(truth)) "PASS" else if (!any(truth)) "FAIL" else "UNVERIFIED"
        check(identical(logic(c(i,j,k), op), expected))
    }
}
error(logic(character())); error(logic(c("PASS", "???")))
cat("CP2A assertions passed:", n, "\n")
