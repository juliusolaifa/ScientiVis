library(scientivis)
n <- 0L
check <- function(x) { stopifnot(isTRUE(x)); n <<- n + 1L }
status <- function(x, expected) check(identical(x$status, expected))
error <- function(x) check(inherits(tryCatch(force(x), error = identity), "error"))
d <- data.frame(hypothesis_id = c("A", "B", "C", "D"), statistic = c(9, 5, 3, 1),
    p.value = c(.001, .012, .05, .4), null_hypothesis = paste0(LETTERS[1:4], " = 0"),
    alternative = paste0(LETTERS[1:4], " != 0"), stringsAsFactors = FALSE)
d$holm <- stats::p.adjust(d$p.value, method = "holm")
d$bh <- stats::p.adjust(d$p.value, method = "BH")
original <- serialize(d, NULL)
# Independently predetermined Holm/BH rational fixture; R floating error tolerance only here.
check(max(abs(d$holm - c(.004, .036, .1, .4))) < 1e-15)
check(max(abs(d$bh - c(.004, .024, 1/15, .4))) < 1e-15)
make <- function(data = d, adjustment = "none", basis = "raw", adjusted = NULL,
                 family = NA_character_, size = NA_real_, alpha = .05,
                 calibration = "Externally declared nonstandard null law",
                 statistic_name = "Synthetic test statistic", context = "Synthetic comparison",
                 method = "External test", provenance = "fixture") {
    hypothesis_from_table(data, "Effects", statistic_name, calibration, alpha,
        adjustment, basis, family, size, context, method, provenance, p_adjusted = adjusted)
}
raw <- make()
holm <- make(adjustment = "Holm", basis = "adjusted", adjusted = "holm", family = "F1", size = 4)
bh <- make(adjustment = "BH", basis = "adjusted", adjusted = "bh", family = "F1", size = 4)
status(audit_result(raw), "PASS"); status(audit_result(holm), "PASS"); status(audit_result(bh), "PASS")
check(identical(raw$records$decision, c("reject", "reject", "reject", "do_not_reject")))
check(identical(holm$records$decision, c("reject", "reject", "do_not_reject", "do_not_reject")))
check(identical(bh$records$decision, holm$records$decision))
check(identical(holm$records$p_adjusted, d$holm)); check(identical(holm$records$p_raw, d$p.value))
check(identical(raw$records$statistic, d$statistic)); check(identical(raw$records$null_hypothesis, d$null_hypothesis))
check(all(is.na(raw$records$p_adjusted)))
check(identical(names(raw$records), c("hypothesis_id", "statistic", "p_raw", "p_adjusted", "null_hypothesis", "alternative", "decision")))
manual <- hypothesis_result(d, "hypothesis_id", "statistic", "p.value", "null_hypothesis", "alternative",
    "Effects", "Synthetic test statistic", "Externally declared nonstandard null law", .05,
    "none", "raw", context = "Synthetic comparison", method = "External test", provenance = "fixture")
check(identical(raw, manual)); check(identical(serialize(d, NULL), original))
status(compare_results(raw, make(d[4:1, ])), "PASS")
status(compare_results(holm, make(d[4:1, ], "Holm", "adjusted", "holm", "F1", 4)), "PASS")
status(compare_results(raw, make(provenance = "elsewhere")), "PASS")
status(compare_results(raw, holm), "FAIL"); status(compare_results(holm, bh), "FAIL")
status(compare_results(raw, make(alpha = .01)), "FAIL")
status(compare_results(raw, make(calibration = "Chi-bar-square with declared zero atom")), "FAIL")
status(compare_results(raw, make(statistic_name = "Different statistic")), "FAIL")
status(compare_results(raw, make(method = "Other test")), "FAIL")
status(compare_results(raw, make(context = "Other population")), "FAIL")
status(compare_results(holm, make(d, "Holm", "raw", "holm", "F1", 4)), "FAIL")
status(compare_results(holm, make(d, "Holm", "adjusted", "holm", "F2", 4)), "FAIL")
status(compare_results(holm, make(d, "Holm", "adjusted", "holm", "F1", 10)), "FAIL")
sub <- make(d[2:3, ], "Holm", "adjusted", "holm", "F1", 4)
status(audit_result(sub), "PASS"); check(identical(sub$records$p_adjusted, d$holm[2:3]))
status(compare_results(holm, sub), "FAIL")
for (col in c("p.value", "statistic", "null_hypothesis", "alternative")) {
    bad <- d; bad[[col]][1L] <- NA
    r <- make(bad); status(audit_result(r), "UNVERIFIED"); status(compare_results(r, r), "UNVERIFIED")
}
for (r in list(make(alpha = NA_real_), make(calibration = NA_character_), make(method = NA_character_),
    make(d, "Holm", "adjusted", "holm", NA_character_, 4), make(d, "Holm", "adjusted", "holm", "F1", NA_real_),
    make(d, "Holm", "adjusted", NULL, "F1", 4))) {
    status(audit_result(r), "UNVERIFIED"); status(compare_results(r, r), "UNVERIFIED")
}
changed <- d; changed$holm[1] <- NA_real_; r <- make(changed, "Holm", "adjusted", "holm", "F1", 4)
status(audit_result(r), "UNVERIFIED"); check(is.na(r$records$decision[1]))
changed <- d; changed$p.value[1] <- 0; changed$p.value[2] <- 1
r <- make(changed); status(audit_result(r), "PASS"); check(identical(r$records$p_raw[1:2], c(0,1)))
check(identical(r$records$decision[1:2], c("reject", "do_not_reject")))
changed <- d; changed$p.value[1] <- .00100000000001
status(compare_results(raw, make(changed)), "FAIL")
changed <- d; changed$null_hypothesis[1] <- "A <= 0"
status(compare_results(raw, make(changed)), "FAIL")
changed <- d; changed$alternative[1] <- "A > 0"
status(compare_results(raw, make(changed)), "FAIL")
# Explicit no-recalibration check: a supplied but inconsistent adjustment is preserved,
# not certified. The content audit only concerns completeness and structure.
changed <- d; changed$holm[1] <- .9
r <- make(changed, "Holm", "adjusted", "holm", "F1", 4)
status(audit_result(r), "PASS"); status(compare_results(r, holm), "FAIL")
for (bad_value in c(-.1, 1.1, Inf, NaN)) {
    changed <- d; changed$p.value[1] <- bad_value; error(make(changed))
    changed <- d; changed$holm[1] <- bad_value; error(make(changed, "Holm", "adjusted", "holm", "F1", 4))
}
for (bad_size in c(0, -1, 3, 4.5, Inf, NaN, 2^53))
    error(make(d, "Holm", "adjusted", "holm", "F1", bad_size))
error(make(alpha = 0)); error(make(alpha = 1)); error(make(alpha = NaN))
error(make(basis = "critical_region")); error(make(basis = "adjusted")); error(make(adjusted = "holm"))
error(make(family = "F1")); error(make(size = 4)); error(make(adjustment = NA_character_))
error(make(d[c(1,1), ])); error(make(d[FALSE, ]))
changed <- d; changed$null_hypothesis <- factor(changed$null_hypothesis); error(make(changed))
changed <- d; changed$alternative[1] <- " "; error(make(changed))
changed <- d; changed$hypothesis_id[1] <- NA_character_; error(make(changed))
changed <- d; changed$statistic[1] <- Inf; error(make(changed))
error(hypothesis_from_table(d, "Effects", "T", "Declared", .05, "none", "raw", alternative = "null_hypothesis"))
error(hypothesis_from_table(d, "Effects", "T", "Declared", .05, "none", "raw", statistic = "p.value"))
changed <- d; changed$decision <- changed$hypothesis_id
error(hypothesis_from_table(changed, "Effects", "T", "Declared", .05, "none", "raw", key = "decision"))
# Composite key order canonicalization.
changed <- d; changed$scenario <- "S1"
a <- hypothesis_from_table(changed, "Effects", "T", "Declared", .05, "none", "raw",
    context = "C", method = "M", key = c("scenario", "hypothesis_id"))
b <- hypothesis_from_table(changed[4:1, ], "Effects", "T", "Declared", .05, "none", "raw",
    context = "C", method = "M", key = c("hypothesis_id", "scenario"))
status(compare_results(a,b), "PASS")
mutated <- raw; mutated$records$decision[1] <- "do_not_reject"; error(audit_result(mutated))
mutated <- holm; mutated$uncertainty$alpha <- .0001; error(audit_result(mutated))
mutated <- raw; mutated$records$p_adjusted[1] <- .5; error(audit_result(mutated))
mutated <- raw; mutated$records$extra <- 1; error(audit_result(mutated))
status(audit_result(raw, semantic_contract("hypothesis", "2.0")), "UNVERIFIED")
status(audit_result(raw, semantic_contract("estimation")), "UNVERIFIED")
# New domain must never fall through to existing simulation graphical semantics.
status(audit_plot(scientific_plot(raw)), "PASS"); error(scientific_plot(raw, "point")); error(scientific_plot(raw, "forest"))
cat("CP4B hypothesis adapter assertions passed:", n, "\n")
