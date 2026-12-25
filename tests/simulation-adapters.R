library(scientivis)
n <- 0L
check <- function(x) { stopifnot(isTRUE(x)); n <<- n + 1L }
status <- function(x, expected) check(identical(x$status, expected))
error <- function(x) check(inherits(tryCatch(force(x), error = identity), "error"))
d <- data.frame(method = c("A", "B", "C", "D"), eligible = c(1000, 1000, 100, 0),
    observed = c(1000, 800, 0, 0), events = c(900, 640, 0, 0))
make <- function(data = d, denominator = "observed", target = "Empirical power")
    simulation_from_counts(data, "method", denominator, target, "Synthetic alternative", "Example test", "fixture")
r <- make(); e <- make(denominator = "eligible")
status(audit_result(r), "PASS"); status(audit_result(e), "PASS")
check(identical(r$records$rate, c(.9,.8,NA_real_,NA_real_)))
check(identical(e$records$rate, c(.9,.64,0,NA_real_)))
status(compare_results(r, e), "FAIL")
status(compare_results(r, make(d[4:1, ])), "PASS")
status(compare_results(r, make(target = "Empirical size")), "FAIL")
manual <- d; manual$rate <- c(.9,.8,NA_real_,NA_real_)
check(identical(r, simulation_result(manual, "method", "eligible", "observed", "events", "rate",
    "observed", "Empirical power", "Synthetic alternative", "Example test", "fixture")))
# Aggregated and individual-outcome inputs agree, including entirely missing groups.
replicate_rows <- function(i) {
    data.frame(method = d$method[i], rep_id = as.character(seq_len(d$eligible[i])),
        outcome = c(rep(1,d$events[i]),rep(0,d$observed[i]-d$events[i]),rep(NA_real_,d$eligible[i]-d$observed[i])))
}
rows <- do.call(rbind, lapply(1:3, replicate_rows)); saved <- serialize(rows,NULL)
agg <- function(data = rows, denom = "observed") simulation_from_replications(data, "method", "rep_id", "outcome",
    denom, "Empirical power", "Synthetic alternative", "Example test", "fixture")
a <- agg(); status(compare_results(a, make(d[1:3, ])), "PASS")
status(compare_results(agg(rows[nrow(rows):1, ]), a), "PASS")
status(compare_results(agg(denom="eligible"), make(d[1:3, ], "eligible")), "PASS")
check(identical(serialize(rows,NULL),saved))
logical_rows <- rows; logical_rows$outcome <- as.logical(rows$outcome)
status(compare_results(agg(logical_rows), a), "PASS")
# Composite key values containing delimiters remain distinct, no concatenation collisions.
z <- data.frame(a=c("a|b","a","a|b","a"), b=c("c","b|c","c","b|c"), id=c("1","1","2","2"), y=c(1,0,NA,0))
zr <- simulation_from_replications(z,c("a","b"),"id","y","observed","Event","Fixture","Test")
check(nrow(zr$records)==2L); check(identical(zr$records$eligible,c(2,2)))
check(identical(zr$records$rate,c(0,1)))
q <- simulation_diagnostics(r); s <- simulation_diagnostics(r,"iid_bernoulli"); t <- simulation_diagnostics(e,"iid_bernoulli")
check(all(is.na(q$mcse))); check(identical(q$missing,c(0,200,100,0)))
check(identical(q$availability,c(1,.8,0,NA_real_)))
check(identical(q$conditional_rate,c(.9,.8,NA_real_,NA_real_)))
check(identical(q$eligible_event_rate,c(.9,.64,0,NA_real_)))
check(identical(q$completion_lower,c(.9,.64,0,NA_real_)))
check(identical(q$completion_upper,c(.9,.84,1,NA_real_)))
check(abs(s$mcse[2] - sqrt(.0002)) < 1e-15)
check(abs(t$mcse[2] - sqrt(.0002304)) < 1e-15)
check(all(is.na(s$mcse[3:4]))); check(t$mcse[3]==0 && is.na(t$mcse[4]))
check(all(s$denominator=="observed")); check(all(t$denominator=="eligible"))
# Exact large-count upper-bound numerator avoids adding counts beyond 2^53-1.
big <- data.frame(method="A", eligible=2^53-1, observed=2^53-2, events=2^53-2)
check(simulation_diagnostics(make(big))$completion_upper==1)
for (val in list(-1, .5, Inf, NaN, NA_real_, 1001)) {
    bad <- d; bad$events[1] <- val; error(make(bad))
}
error(make(rbind(d,d[1, ]))); error(make(denominator="unconditional")); error(make(d[FALSE, ]))
error(agg(rbind(rows,rows[1, ])))
for (val in list(-1,.5,2,NaN,Inf)) {
    bad <- rows; bad$outcome[1] <- val; error(agg(bad))
}
bad <- rows; bad$outcome <- as.character(bad$outcome); error(agg(bad))
bad <- rows; bad$rep_id[1] <- NA_character_; error(agg(bad))
error(simulation_from_replications(rows,"method","rep_id","rep_id","observed","Event"))
error(simulation_diagnostics(r,"unknown"))
bad <- manual; bad$rate[1] <- .91
wrong <- simulation_result(bad,"method","eligible","observed","events","rate","observed","Event","Fixture","Test")
status(audit_result(wrong),"FAIL"); error(simulation_diagnostics(wrong))
# Known complete graphical subset; undefined rates stay unavailable in larger figure.
for (denom in c("observed","eligible")) {
    g <- make(d[1:2, ],denom)
    for (geom in c("point","reliability")) {
        f <- scientific_plot(g,geom); status(audit_plot(f),"PASS")
        status(audit_plot(f,"artifact"),"UNVERIFIED")
    }
    l <- ggplot2::get_layer_data(as_ggplot(scientific_plot(g,"point")),1)
    check(identical(as.double(l$y), if (denom=="observed") c(.9,.8) else c(.9,.64)))
}
status(audit_plot(scientific_plot(r,"point")),"UNVERIFIED")
cat("CP4C simulation adapter assertions passed:",n,"\n")
