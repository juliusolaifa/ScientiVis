library(scientivis)
n <- 0L
check <- function(z) {stopifnot(isTRUE(z));n <<- n+1L}
status <- function(a,s) {if(!identical(a$status,s)) print(a);check(identical(a$status,s))}
error <- function(z) check(inherits(tryCatch(force(z),error=identity),"error"))
d <- data.frame(id=letters[1:5],cat=c("A","A","B","C","C"),g=c("G1","G2","G2","G1","G2"),v=c(-2,3,0,4,-1),lo=c(-3,2,-.5,3,-2),hi=c(-1,4,.5,5,0))
make <- function(k="bar",o="vertical",data=d,co=c("C","A","B"),go=c("G2","G1"),base=NULL) {
  bounded <- k %in% c("bar_interval","dot_interval")
  comparison_result(data,"cat","v",k,key="id",group="g",category_order=co,group_order=go,orientation=o,
    lower=if(bounded)"lo",upper=if(bounded)"hi",bounds_meaning=if(bounded)"Supplied physical bounds",baseline=base,unit="mm")
}
r <- make();s <- comparison_summary(r)
check(identical(s$records$value,d$v));check(nrow(s$records)==5L)
check(identical(s$descriptor$categories,c("C","A","B")));check(identical(s$descriptor$groups,c("G2","G1")))
check(identical(s$records$center,c(2.1875,1.8125,2.8125,1.1875,.8125)))
check(identical(s$records$slot_left,s$records$center-.125));check(identical(s$records$slot_right,s$records$center+.125))
status(compare_results(r,make(data=d[5:1,])) ,"PASS")
status(compare_results(r,make(co=c("A","B","C"))),"FAIL")
status(compare_results(r,make(go=c("G1","G2"))),"FAIL")
z <- d;z$v[1]<-2;status(compare_results(r,make(data=z)),"FAIL")
status(compare_results(r,make(o="horizontal")),"FAIL")
error(make(co=c("A","B")));error(make(go=c("G1","G2","G3")));error(make(co=c("A","B","B")));error(make(base=1));error(make("dot",base=0))
z<-d;z$v[1]<-NA_real_;error(make(data=z));z$v[1]<-Inf;error(make(data=z))
z<-d;z$lo[1]<-0;error(make("bar_interval",data=z))
z<-d;z$cat[3]<-"A";error(make(data=z))
error(comparison_result(d,"cat","v","bar_interval",key="id",group="g",lower="lo"))
error(comparison_result(d,"cat","v","dot",key="id",group="g",lower="lo",upper="hi"))
error(comparison_result(d,"cat","v",key="id"))
for(k in c("bar","dot","bar_interval","dot_interval")) for(o in c("vertical","horizontal")) {
  f<-scientific_plot(make(k,o));status(audit_plot(f),"PASS");status(audit_plot(f,"artifact"),"UNVERIFIED")
  for(ap in c("light","dark","warm","monochrome")) status(audit_presentation(present_plot(f,appearance=ap)),"PASS")
}
# Ungrouped modes and both orientations also exercise the fixed-colour route.
u<-d[c(1,3,4),]
for(k in c("bar","dot","bar_interval","dot_interval")) for(o in c("vertical","horizontal")) {
  bounded<-k %in% c("bar_interval","dot_interval")
  r0<-comparison_result(u,"cat","v",k,key="id",orientation=o,lower=if(bounded)"lo",upper=if(bounded)"hi")
  f0<-scientific_plot(r0);status(audit_plot(f0),"PASS")
  for(ap in c("light","dark")) status(audit_presentation(present_plot(f0,appearance=ap)),"PASS")
}
# Missing category/group combinations are not generated, zero values remain actual records.
check(nrow(comparison_summary(make())$records)==5L)
check(sum(comparison_summary(make())$records$value==0)==1L)
u<-d[c(1,3,4),];r<-comparison_result(u,"cat","v",key="id",category_order=c("C","A","B"))
status(audit_plot(scientific_plot(r)),"PASS")
status(compare_results(r,comparison_result(u[3:1,],"cat","v",key="id",category_order=c("C","A","B"))),"PASS")
# Actual built mapping tampering and order tampering.
private<-function(n)getFromNamespace(n,"scientivis")
f<-scientific_plot(make());p<-as_ggplot(f);plan<-private(".cp_plan")(f)
p$data$ymax[1]<-2;ch<-private(".cp_plot_checks")(p,plan);check(any(ch$id=="layer.1"&ch$status=="FAIL"))
p<-as_ggplot(f);p<-p+ggplot2::scale_x_continuous(breaks=1:3,labels=c("B","A","C"),limits=c(.5,3.5));ch<-private(".cp_plot_checks")(p,plan);check(any(ch$id=="guide.x"&ch$status=="FAIL"))
f<-scientific_plot(make("bar_interval","horizontal"));p<-as_ggplot(f);plan<-private(".cp_plan")(f);p$layers[[2]]$data$xend[1]<-9;ch<-private(".cp_plot_checks")(p,plan);check(any(ch$id=="layer.2"&ch$status=="FAIL"))
cat("CP5F comparison assertions passed:",n,"\n")
