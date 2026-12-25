library(scientivis)
n <- 0L
check <- function(z) {stopifnot(isTRUE(z)); n <<- n+1L}
status <- function(a,s) {if(!identical(a$status,s)) print(a);check(identical(a$status,s))}
error <- function(z) check(inherits(tryCatch(force(z),error=identity),"error"))
d <- data.frame(id=letters[1:7],v=c(0,0,1,2,4,4,7))
hist <- function(norm="count",data=d,breaks=c(0,1,3,4,5,7)) distribution_result(data,"v","histogram",key="id",breaks=breaks,normalization=norm)
r <- hist();s <- distribution_summary(r)$summary
check(identical(s$count,c(2,2,0,2,1)));check(identical(s$relative_frequency,s$count/7));check(abs(sum(s$density*(s$right-s$left))-1)<1e-15)
status(compare_results(r,hist(data=d[7:1,])),"PASS");status(compare_results(r,hist("density")),"FAIL")
status(compare_results(r,hist(breaks=c(0,2,7))),"FAIL")
error(hist(breaks=c(0,1,1,7)));error(hist(breaks=c(0,4)));error(hist(breaks=c(1,7)));error(hist("probability"));error(hist(breaks=NULL))
z<-d;z$v[1]<-NA_real_;error(hist(data=z));z$v[1]<-Inf;error(hist(data=z))
error(distribution_result(d,"v","ecdf",breaks=c(0,7)));error(distribution_result(d,"v","density",grid=0:2));error(distribution_result(d,"v","density",bandwidth=0,grid=0:2));error(distribution_result(d,"v","density",bandwidth=1,grid=c(0,0,1)))
kd <- data.frame(v=c(-1,0,0,1));k <- distribution_result(kd,"v","density",bandwidth=.5,grid=-2:2)
y <- distribution_summary(k)$summary$density
check(max(abs(y-rev(y)))<1e-15);check(abs(y[3]-(2*exp(-2)+2)/(4*.5*sqrt(2*pi)))<1e-14)
e <- distribution_result(d,"v","ecdf",key="id");es<-distribution_summary(e)$summary
check(identical(es$count,c(2,1,1,2,1)));check(identical(es$right,c(2,3,4,6,7)/7));check(identical(es$left,c(0,2,3,4,6)/7))
single<-distribution_result(data.frame(v=rep(3,4)),"v","ecdf");check(identical(distribution_summary(single)$summary$right,1));status(audit_plot(scientific_plot(single)),"PASS")
bd<-data.frame(id=as.character(1:12),v=c(0:6,20,20,2,2,2),g=rep(c("A","B"),c(9,3)))
b<-distribution_result(bd,"v","boxplot",key="id",group="g");bs<-distribution_summary(b)
check(identical(bs$summary$q1,c(2,2)));check(identical(bs$summary$median,c(4,2)));check(identical(bs$summary$q3,c(6,2)));check(identical(bs$summary$upper_whisker,c(6,2)));check(identical(bs$outliers$observation,c(20,20)))
error(distribution_result(bd,"v","ecdf",group="g"));status(compare_results(b,distribution_result(bd[12:1,],"v","boxplot",key="id",group="g")),"PASS")
no<-distribution_result(data.frame(v=2),"v","boxplot");check(nrow(distribution_summary(no)$outliers)==0L);status(audit_plot(scientific_plot(no)),"PASS")
for (r in list(hist(),hist("relative_frequency"),hist("density"),k,e,b)) {
 f<-scientific_plot(r);status(audit_plot(f),"PASS");status(audit_plot(f,"artifact"),"UNVERIFIED")
 for(a in c("light","warm","dark","monochrome")) status(audit_presentation(present_plot(f,appearance=a)),"PASS")
}
# Built output must not certify a changed histogram rectangle or ECDF jump.
private<-function(n)getFromNamespace(n,"scientivis")
f<-scientific_plot(hist());p<-as_ggplot(f);plan<-private(".cp_plan")(f);p$data$ymax[1]<-99
ch<-private(".cp_plot_checks")(p,plan);check(any(ch$id=="layer.1"&ch$status=="FAIL"))
f<-scientific_plot(e);p<-as_ggplot(f);plan<-private(".cp_plan")(f);p$data$y[2]<-.1
ch<-private(".cp_plot_checks")(p,plan);check(any(ch$id=="layer.1"&ch$status=="FAIL"))
cat("CP5D distribution assertions passed:",n,"\n")
