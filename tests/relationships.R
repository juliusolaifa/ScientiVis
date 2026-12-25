library(scientivis)
n <- 0L
check <- function(z) {stopifnot(isTRUE(z));n <<- n+1L}
status <- function(a,s) {if(!identical(a$status,s)) print(a);check(identical(a$status,s))}
error <- function(z) check(inherits(tryCatch(force(z),error=identity),"error"))
d <- data.frame(id=letters[1:5],a=c(2,4,4,6,8),b=c(1,5,5,7,11),g=c("A","A","B","B","B"))
make <- function(k="paired",data=d,group=NULL,multiplier=NULL) relationship_result(data,"a","b",k,key="id",group=group,unit="mm",multiplier=multiplier)
r <- make(); s <- relationship_summary(r);check(identical(s$pairs$plot_x,d$a));check(identical(s$pairs$plot_y,d$b));check(nrow(s$pairs)==5L)
status(compare_results(r,make(data=d[5:1,])),"PASS")
z<-d;z$b[2]<-6;status(compare_results(r,make(data=z)),"FAIL")
status(compare_results(r,make("deviation")),"FAIL")
status(compare_results(r,make(group="g")),"FAIL")
z<-d;z$b[1]<-NA_real_;error(make(data=z));z$b[1]<-Inf;error(make(data=z))
error(make(multiplier=2));error(make("mean_difference",group="g"));error(make("mean_difference",multiplier=0));error(make("mean_difference",data=d[1,,drop=FALSE],multiplier=2))
q <- make("deviation");sq <- relationship_summary(q);check(identical(sq$pairs$plot_y,c(-1,1,1,1,3)));check(identical(unname(sq$h_reference),0))
m <- make("mean_difference",multiplier=2);sm <- relationship_summary(m);check(identical(sm$pairs$plot_x,c(1.5,4.5,4.5,6.5,9.5)));check(sm$metrics$mean_difference==1);check(abs(sm$metrics$sample_sd-sqrt(2))<1e-15);check(abs(sm$metrics$lower-(1-2*sqrt(2)))<1e-15);check(abs(sm$metrics$upper-(1+2*sqrt(2)))<1e-15)
status(compare_results(m,make("mean_difference",data=d[5:1,],multiplier=2)),"PASS");status(compare_results(m,make("mean_difference",multiplier=3)),"FAIL")
cst <- d;cst$b<-cst$a+1;constant <- make("mean_difference",data=cst,multiplier=2);check(length(relationship_summary(constant)$h_reference)==1L);status(audit_plot(scientific_plot(constant)),"PASS")
cal <- data.frame(id=letters[1:6],a=rep(c(.125,.5,.875),2),b=c(.25,.5,1,0,.375,.75),g=rep(c("A","B"),each=3))
cr <- function(data=cal) relationship_result(data,"a","b","calibration",key="id",group="g",unit="probability")
c <- cr();z<-cal;z$a[1]<-1.1;error(cr(z));z<-cal;z$a[1]<-.5;error(cr(z));error(relationship_result(cal,"a","b","calibration",key="id",group="g",unit="mm"))
for(r in list(make(),make(group="g"),q,m,c)) {
 f<-scientific_plot(r);status(audit_plot(f),"PASS");status(audit_plot(f,"artifact"),"UNVERIFIED")
 for(a in c("light","dark","warm","monochrome")) status(audit_presentation(present_plot(f,appearance=a)),"PASS")
}
lin <- data.frame(x=0:2,y=c(1,3,5));lf <- function(ref=list(label="Benchmark",intercept=1,slope=2)) scientific_figure(lin,"x","y",linear_reference=ref)
f<-lf();status(audit_plot(f),"PASS");status(compare_semantics(f,lf(list(label="Benchmark",intercept=1,slope=1))),"FAIL")
error(lf(list(label="Bad",intercept=100,slope=2)));error(lf(list(label="Bad",intercept=1,slope=Inf)));error(scientific_figure(data.frame(x=c("A","B"),y=1:2),"x","y",linear_reference=list(label="Bad",intercept=0,slope=1)))
for(a in c("light","dark","warm","monochrome")) status(audit_presentation(present_plot(f,appearance=a)),"PASS")
# Built tampering must be caught by independent reference binding checks.
private<-function(n)getFromNamespace(n,"scientivis")
p<-as_ggplot(f);plan<-private(".cp_plan")(f);p$layers[[2]]$data$slope<-3
ch<-private(".cp_plot_checks")(p,plan);check(any(ch$id=="layer.2"&ch$status=="FAIL"))
f<-scientific_plot(q);p<-as_ggplot(f);plan<-private(".cp_plan")(f);p$data$value[1]<-0
ch<-private(".cp_plot_checks")(p,plan);check(any(ch$id=="layer.1"&ch$status=="FAIL"))
cat("CP5E relationship assertions passed:",n,"\n")
