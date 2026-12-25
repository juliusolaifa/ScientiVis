library(scientivis)
# Fixed independent expected outcomes; no expectation derived from audit output.
ledger <- data.frame(case=character(), expected=character(), actual=character(), stringsAsFactors=FALSE)
record <- function(id, expected, actual) {
    stopifnot(is.character(actual), length(actual)==1L, identical(actual,expected))
    ledger[nrow(ledger)+1L,] <<- list(id,expected,actual)
}
check <- function(id, value) record(id,"TRUE",if (isTRUE(value)) "TRUE" else "FALSE")
status <- function(id, value, expected) record(id,expected,value$status)
error <- function(id, expr) check(id,inherits(tryCatch(force(expr),error=identity),"error"))
# Complete two-row fixtures in every domain. Metadata intentionally known.
e <- data.frame(g=c("g","g"),id=c("A","B"),est=c(1,2),lo=c(0,1),hi=c(2,3))
s <- data.frame(g=e$g,id=e$id,eligible=c(4,4),observed=c(4,2),events=c(3,1))
h <- data.frame(g=e$g,id=e$id,stat=c(1,2),p=c(.1,.05),null=c("zero","zero"),alt=c("positive","positive"))
cd_input <- data.frame(g=e$g,id=e$id,rep=c("1","1"),est=c(2,3),truth=c(1,1))
p <- data.frame(g=e$g,id=e$id,obs=c("1","1"),actual=c(0,1),pred=c(.2,.8))
m <- data.frame(g=e$g,id=e$id,ll=c(-10,-11),k=c(2,3),size=c(20,20))
x <- data.frame(g=e$g,id=e$id,run=c(1,2),it=c(4,8),err=c(.1,.2),tol=c(.1,.1),budget=c(2,2),conv=c("converged","not_converged"),failure=c("none","limit"))
keys <- c("g","id")
make <- list(
 estimation=function(d=e,key=keys) estimation_result(d,key,"est","lo","hi","effect","confidence_interval",.95,"units","fixture","method","Wald","pointwise"),
 simulation=function(d=s,key=keys) simulation_from_counts(d,key,"observed","event","fixture","method"),
 hypothesis=function(d=h,key=keys) hypothesis_result(d,key,"stat","p","null","alt","test","statistic","supplied",.05,"none","raw",context="fixture",method="method"),
 continuous_simulation=function(d=cd_input,key=keys) continuous_simulation_result(d,key,"rep","est","truth","effect","units","fixture","method"),
 prediction=function(d=p,key=keys) prediction_result(d,key,"obs","actual","pred","event","probability","binary","held-out",.5,"fixture","method"),
 model_comparison=function(d=m,key=keys) model_comparison_result(d,key,"ll","k","size","selection","dataset","ML","observations","reported_maximum","declared_comparable","fixture","method"),
 computation=function(d=x,key=keys) computation_result(d,key,"run","it","err","tol","budget","conv","failure","benchmark","seconds","criterion","absolute error","reference","machine","workload","fixture","method"))
inputs <- list(e,s,h,cd_input,p,m,x); names(inputs) <- names(make)
results <- lapply(make,function(f) f())
for (domain in names(results)) {
    r <- results[[domain]]; f <- make[[domain]]; d <- inputs[[domain]]
    status(paste0(domain,".complete"),audit_result(r),"PASS")
    status(paste0(domain,".self"),compare_results(r,r),"PASS")
    status(paste0(domain,".reorder"),compare_results(r,f(d[2:1,],rev(keys))),"PASS")
    other <- r; other$metadata$target <- "different target"
    status(paste0(domain,".target"),compare_results(r,other),"FAIL")
    other <- r; other$metadata$context <- NA_character_
    status(paste0(domain,".unknown"),audit_result(other),"UNVERIFIED")
    status(paste0(domain,".unknown_self"),compare_results(other,other),"UNVERIFIED")
    other$metadata$target <- "different target"
    status(paste0(domain,".fail_dominates"),compare_results(r,other),"FAIL")
    other <- r; other$provenance <- "different operational provenance"
    status(paste0(domain,".provenance"),compare_results(r,other),"PASS")
    status(paste0(domain,".keys"),compare_results(r,f(d[1,,drop=FALSE])),"FAIL")
    status(paste0(domain,".unknown_version"),audit_result(r,semantic_contract(domain,"2.0")),"UNVERIFIED")
    bad <- r; bad$records$extra <- 0
    error(paste0(domain,".extra_role"),audit_result(bad))
    error(paste0(domain,".duplicate"),f(rbind(d,d[1,])))
    for (other_domain in setdiff(names(results),domain))
        status(paste(domain,other_domain,"cross_domain",sep="."),compare_results(r,results[[other_domain]]),"UNVERIFIED")
    if (domain == "hypothesis") {
        status(paste0(domain,".plot_support"),audit_plot(scientific_plot(r)),"PASS")
    } else if (!domain %in% c("estimation","simulation")) error(paste0(domain,".plot_refusal"),scientific_plot(r))
}
# Explicitly distinguish unavailable from structurally undefined states.
z <- s[1,,drop=FALSE]; z$observed <- z$events <- 0
zr <- make$simulation(z)
status("zero_rate.audit",audit_result(zr),"PASS")
status("zero_rate.compare",compare_results(zr,zr),"PASS")
check("zero_rate.na",is.na(zr$records$rate))
# Shared group path: delimiter collision adversary, row/key permutations, missingness.
d <- data.frame(a=c("a|b","a","a|b","a"),b=c("c","b|c","c","b|c"),rep=c("2","1","1","2"),y=c(1,0,NA,1),est=c(4,1,NA,3),truth=c(2,2,2,2))
ks <- c("a","b")
bs <- function(data,key) simulation_from_replications(data,key,"rep","y","observed","event","fixture","method")
cs <- function(data,key) continuous_simulation_result(data,key,"rep","est","truth","effect","units","fixture","method")
ps <- function(data,key) prediction_result(data,key,"rep","truth","est","response","units","continuous","held-out",context="fixture",method="method")
bd <- simulation_diagnostics(bs(d,ks)); cd <- continuous_simulation_diagnostics(cs(d,ks)); pd <- prediction_diagnostics(ps(d,ks))
check("group.binary.counts",identical(bd$eligible,c(2,2)) && identical(bd$observed,c(2,1)) && identical(bd$events,c(1,1)))
check("group.continuous.errors",identical(cd$bias,c(0,2)) && identical(cd$observed,c(2,1)))
check("group.prediction.errors",identical(pd$mean_error,c(0,2)) && identical(pd$paired,c(2,1)))
check("group.binary.permutation",identical(bd,simulation_diagnostics(bs(d[4:1,],rev(ks)))))
check("group.continuous.permutation",identical(cd,continuous_simulation_diagnostics(cs(d[4:1,],rev(ks)))))
check("group.prediction.permutation",identical(pd,prediction_diagnostics(ps(d[4:1,],rev(ks)))))
# Installed capability registry is checked against actual exports and dispatch.
reg <- utils::read.csv(system.file("extdata","statistical-capabilities.csv",package="scientivis"),stringsAsFactors=FALSE)
check("registry.domains",identical(reg$domain,c(names(results),"reference_comparison")))
exports <- getNamespaceExports("scientivis")
for (i in seq_len(nrow(reg))) {
    fields <- unlist(strsplit(unlist(reg[i,c("constructor","adapters","diagnostics")]),";",fixed=TRUE),use.names=FALSE)
    check(paste0("registry.exports.",reg$domain[i]),all(setdiff(fields,"none") %in% exports))
}
check("registry.estimation.geometry",identical(reg$geometries[reg$domain=="estimation"],"point_interval;forest;grouped_interval;interval_band"))
check("registry.simulation.geometry",identical(reg$geometries[reg$domain=="simulation"],"point;line_point;reliability"))
check("registry.unsupported.geometry",all(reg$geometries[!reg$domain %in% c("estimation","simulation","hypothesis","reference_comparison")]=="none"))
check("registry.hypothesis.geometry",identical(reg$geometries[reg$domain=="hypothesis"],"p_value"))
check("registry.reference.geometry",identical(reg$geometries[reg$domain=="reference_comparison"],"cdf;qq"))
for (geometry in c("point_interval","forest")) status(paste0("geometry.",geometry),audit_plot(scientific_plot(results$estimation,geometry)),"PASS")
for (geometry in c("point","reliability")) status(paste0("geometry.",geometry),audit_plot(scientific_plot(results$simulation,geometry)),"PASS")
curve <- data.frame(x=c("0","1"),eligible=c(4,4),observed=c(4,2),events=c(3,1))
curve_r <- simulation_from_counts(curve,"x","observed","event","fixture","method")
status("geometry.line_point",audit_plot(scientific_plot(curve_r,"line_point",x_key="x")),"PASS")
stopifnot(!anyDuplicated(ledger$case))
out <- Sys.getenv("CP4G_EVIDENCE_DIR",unset="")
if (nzchar(out)) {
    stopifnot(dir.exists(out))
    utils::write.csv(ledger,file.path(out,"cross-domain-checks.csv"),row.names=FALSE)
    utils::write.csv(reg,file.path(out,"statistical-capabilities.csv"),row.names=FALSE)
    utils::write.csv(bd,file.path(out,"group-binary.csv"),row.names=FALSE)
    utils::write.csv(cd,file.path(out,"group-continuous.csv"),row.names=FALSE)
    utils::write.csv(pd,file.path(out,"group-prediction.csv"),row.names=FALSE)
    utils::write.csv(d,file.path(out,"group-input.csv"),row.names=FALSE)
}
cat("CP4G cross-domain assertions passed:",nrow(ledger),"\n")
