library(scientivis)
n <- 0L
check <- function(x) { stopifnot(isTRUE(x)); n <<- n + 1L }
status <- function(x, expected) { if (!identical(x$status, expected)) print(x); check(identical(x$status, expected)) }
error <- function(x) check(inherits(tryCatch(force(x), error = identity), "error"))
h <- data.frame(id = LETTERS[1:4], stat = c(9,5,3,1), p = c(0,.012,.05,.4), adj = c(0,.036,.1,.4), null = "zero", alt = "nonzero")
make_h <- function(d=h, basis="raw", alpha=.05) hypothesis_result(d,"id","stat","p","null","alt","Effects","Statistic","Supplied law",alpha,"Holm",basis,"adj","F1",4,"Fixture","Declared test")
a <- scientific_plot(make_h()); b <- scientific_plot(make_h(basis="adjusted"))
status(audit_plot(a),"PASS"); status(audit_plot(b),"PASS"); status(compare_semantics(a,b),"FAIL")
status(compare_semantics(a,scientific_plot(make_h(h[4:1,]))),"PASS")
check(identical(as.double(ggplot2::get_layer_data(as_ggplot(a),1)$x),h$p))
check(identical(as.double(ggplot2::get_layer_data(as_ggplot(b),1)$x),h$adj))
check(identical(as.double(ggplot2::get_layer_data(as_ggplot(a),2)$xintercept),.05))
check(identical(a$result$records$decision,c("reject","reject","reject","do_not_reject")))
check(identical(b$result$records$decision,c("reject","reject","do_not_reject","do_not_reject")))
unknown <- scientific_plot(make_h(alpha=NA_real_)); status(audit_plot(unknown),"UNVERIFIED"); error(as_ggplot(unknown))
z <- h; z$p[1] <- NA_real_; unknown <- scientific_plot(make_h(z)); status(audit_plot(unknown),"UNVERIFIED"); error(as_ggplot(unknown))
error(scientific_plot(a$result,"cdf")); error(scientific_plot(a$result,x_key="id"))
# Exact reference fixture: half point mass at zero, half uniform on [0,2].
emp <- data.frame(series="empirical",knot=as.character(0:2),x=0:2,l=c(0,.25,.75),r=c(.25,.75,1))
ref <- data.frame(series="reference",knot=as.character(0:2),x=0:2,l=c(0,.75,1),r=c(.5,.75,1))
d <- rbind(emp,ref)
make_c <- function(d0=d, name="Half atom + uniform") reference_comparison_result(d0,c("series","knot"),"x","l","r","cdf","Null comparison","Statistic",name,"Four observations","Exact supplied knots")
cdf <- scientific_plot(make_c()); status(audit_plot(cdf),"PASS")
status(compare_semantics(cdf,scientific_plot(make_c(d[6:1,]))),"PASS")
status(compare_semantics(cdf,scientific_plot(make_c(name="Different law"))),"FAIL")
path <- ggplot2::get_layer_data(as_ggplot(cdf),1)
check(identical(as.double(path$x),as.double(rep(rep(0:2,each=2),2))))
check(identical(as.double(path$y),c(0,.25,.25,.75,.75,1,0,.5,.75,.75,1,1)))
check(identical(as.double(path$group),rep(c(1,2),each=6)))
check(nrow(ggplot2::get_layer_data(as_ggplot(cdf),2))==6L)
# Continuous and discrete supplied reference laws use the same path engine.
for (values in list(list(l=c(0,.5,1),r=c(0,.5,1)),list(l=c(0,.25,.75),r=c(.25,.75,1)))) {
    other <- ref; other$l <- values$l; other$r <- values$r
    status(audit_plot(scientific_plot(make_c(rbind(emp,other)))),"PASS")
}
z <- d; z$l[5] <- .2; error(make_c(z)); z <- d; z$l[2] <- .1; error(make_c(z))
z <- d; z$x[6] <- 3; error(make_c(z)); z <- d; z$x[5] <- 0; error(make_c(z))
z <- d; z$r[4] <- 1.1; error(make_c(z)); z <- d; z$l[1] <- NA_real_; error(make_c(z))
error(make_c(d[1:3,])); error(scientific_plot(cdf$result,"qq"))
q <- data.frame(id=as.character(1:4),p=c(.125,.375,.625,.875),t=c(0,0,.5,1.5),e=c(0,1,1,2))
make_q <- function(q0=q, method="Order statistics; plotting positions (i-.5)/n") reference_comparison_result(q0,"id","p","t","e","qq","Quantile comparison","Statistic","Half atom + uniform","Four observations",method)
qq <- scientific_plot(make_q()); status(audit_plot(qq),"PASS")
status(compare_semantics(qq,scientific_plot(make_q(q[4:1,]))),"PASS")
status(compare_semantics(qq,scientific_plot(make_q(method="Other convention"))),"FAIL")
check(identical(as.double(ggplot2::get_layer_data(as_ggplot(qq),1)$x),q$t))
check(identical(as.double(ggplot2::get_layer_data(as_ggplot(qq),1)$y),q$e))
line <- ggplot2::get_layer_data(as_ggplot(qq),2); check(identical(as.double(line$slope),1)); check(identical(as.double(line$intercept),0))
z <- q; z$e[2] <- 0; status(audit_plot(scientific_plot(make_q(z))),"PASS") # coincident tuples retained
z <- q; z$p[1] <- 0; error(make_q(z)); z <- q; z$p[2] <- z$p[1]; error(make_q(z)); z <- q; z$t[3] <- -1; error(make_q(z))
status(compare_results(qq$result,cdf$result),"FAIL")
plan <- getFromNamespace(".cp_plan","scientivis"); inspect <- getFromNamespace(".cp_plot_checks","scientivis")
p <- as_ggplot(cdf); p$data$y[2] <- .1; check(any(inspect(p,plan(cdf))$status=="FAIL"))
p <- as_ggplot(cdf); p$data <- p$data[c(2,1,3:nrow(p$data)),]; check(any(inspect(p,plan(cdf))$status=="FAIL"))
p <- as_ggplot(a); p$layers[[2]]$data$xintercept <- .1; check(any(inspect(p,plan(a))$status=="FAIL"))
p <- as_ggplot(qq); p$layers[[2]]$data$slope <- 2; check(any(inspect(p,plan(qq))$status=="FAIL"))
p <- suppressMessages(as_ggplot(a)+ggplot2::scale_x_continuous(limits=c(0,.9))); check(any(inspect(p,plan(a))$status=="FAIL"))
for (layout in scientivis_themes()) for (ap in c("light","warm","dark","monochrome")) for (f in list(a,b,cdf,qq)) {
    status(audit_presentation(present_plot(f,plot_profile("journal_double",layout=layout),ap)),"PASS")
}
for (f in list(a,b,cdf,qq)) {
    x <- present_plot(f); status(audit_plot(f,"artifact"),"UNVERIFIED")
    check(identical(layout_diagnostics(x)$binding_status,"PASS"))
    tmp <- tempfile(fileext=".pdf"); out <- export_plot(x,tmp); check(file.info(tmp)$size>0); check(identical(out$artifact_status,"UNVERIFIED")); unlink(tmp)
}
cat("CP5B hypothesis and distribution plot assertions passed:",n,"\n")
