library(scientivis)
n<-0L
check<-function(z){stopifnot(isTRUE(z)); n<<-n+1L}
status<-function(a,s){if(!identical(a$status,s)) print(a);check(identical(a$status,s))}
error<-function(z)check(inherits(tryCatch(force(z),error=identity),"error"))
d<-data.frame(id=letters[1:6],x=c(2,0,1,1,2,0),y=c(.875,.125,.5,.375,.75,.25),lo=c(.75,0,.375,.25,.625,.125),hi=c(1,.25,.625,.5,.875,.375),site=rep(c("A","B"),each=3))
make<-function(d0=d,geom="interval_band",h=c(Target=.5),v=c(Intervention=1),xl=c(-.5,2.5),yl=c(0,1)) scientific_figure(d0,"x","y",group="site",geometry=geom,lower="lo",upper="hi",key="id",bounds_meaning="Supplied bounds",x_limits=xl,y_limits=yl,h_reference=h,v_reference=v)
f<-make();status(audit_plot(f),"PASS");status(audit_plot(f,"artifact"),"UNVERIFIED")
b<-ggplot2::ggplot_build(as_ggplot(f))$data
check(length(b)==5L);check(identical(as.double(b[[1]]$x),rep(0:2,2)*1.0));check(identical(as.double(b[[1]]$group),rep(c(1,2),each=3)))
check(identical(as.double(b[[1]]$ymin),c(0,.375,.75,.125,.25,.625)))
check(identical(as.double(b[[1]]$ymax),c(.25,.625,1,.375,.5,.875)))
check(identical(as.double(b[[4]]$yintercept),.5));check(identical(as.double(b[[5]]$xintercept),1))
check(identical(as.double(as_ggplot(f)$scales$get_scales("y")$limits),c(0,1)))
status(compare_semantics(f,make(d[6:1,])),"PASS");status(compare_semantics(f,make(h=c(Target=.625))),"FAIL")
status(compare_semantics(f,make(h=c(Other=.5))),"FAIL");status(compare_semantics(f,make(yl=c(-1,1))),"FAIL")
# Optional extensions compare symmetrically, including a removed reference or range.
old<-make(h=NULL,v=NULL,xl=NULL,yl=NULL)
status(compare_semantics(f,old),"FAIL");status(compare_semantics(old,f),"FAIL")
status(compare_semantics(make(h=c(Z=.75,A=.5)),make(h=c(A=.5,Z=.75))),"PASS")
error(make(yl=c(0,.9)));error(make(yl=c(1,0)));error(make(yl=c(0,Inf)));error(make(h=c(Out=1.5)));error(make(h=.5));error(make(h=c(A=.5,B=.5)));error(make(h=c(A=.5,A=.75)))
error(make(h=c(Out=1.5),yl=NULL));error(make(v=c(Out=3),xl=NULL));error(make(xl=c(0,2),geom="line_interval"))
z<-d;z$lo[1]<-NA_real_;status(audit_plot(make(z)),"UNVERIFIED");error(as_ggplot(make(z)))
z<-d;z$x[1]<-0;error(make(z));error(scientific_figure(data.frame(x="A",y=1),"x","y",v_reference=c(A=1)))
g<-make(geom="line_interval");status(audit_plot(g),"PASS")
p<-present_plot(g,cap_width=.12);status(audit_presentation(p),"PASS")
a<-ggplot2::ggplot_build(render_plot(p))$data[[3]];check(identical(as.double(a$xmin),as.double(a$x)-.06))
# Preserve old coordinate data structure for unchanged calls.
g0<-scientific_figure(d,"x","y",key="id");check(length(g0$result$uncertainty)==8L)
# Single series also supports line_interval, references, and strict range checks.
u<-scientific_figure(d[1:3,],"x","y",geometry="line_interval",lower="lo",upper="hi",h_reference=c(Target=.5),y_limits=c(0,1));status(audit_plot(u),"PASS")
for(a in c("light","warm","dark","monochrome"))for(z in list(f,g,u)) status(audit_presentation(present_plot(z,appearance=a)),"PASS")
for(t in scientivis_themes())status(audit_presentation(present_plot(f,profile=plot_profile(layout=t))),"PASS")
# Explicit graphical tampering must be rejected by the independent built-layer audit.
private<-function(n)getFromNamespace(n,"scientivis")
plan<-private(".cp_plan")(f);p<-as_ggplot(f)
q<-p+ggplot2::scale_y_continuous(limits=c(-1,1));ch<-private(".cp_plot_checks")(q,plan);check(any(ch$id=="axis_limits.y" & ch$status=="FAIL"))
q<-p;q$layers[[4]]<-ggplot2::geom_hline(yintercept=.625,colour="#555555",linetype="dashed");ch<-private(".cp_plot_checks")(q,plan);check(any(ch$id=="layer.4" & ch$status=="FAIL"))
q<-p+ggplot2::scale_fill_manual(values=c("1"="#000000","2"="#000000"),guide="none");ch<-private(".cp_plot_checks")(q,plan);check(any(ch$id=="encoding.1" & ch$status=="FAIL"))
cat("CP5C generic curve assertions passed:",n,"\n")
