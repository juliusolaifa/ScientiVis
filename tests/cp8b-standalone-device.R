library(scientivis)

exercise <- function() {
    start <- getwd()
    scratch <- tempfile("cp8b-")
    dir.create(scratch)
    setwd(scratch)
    on.exit({setwd(start); unlink(scratch, recursive=TRUE)}, add=TRUE)
    stopifnot(is.null(dev.list()))
    d <- data.frame(id=letters[1:6], x=rep(0:2,2),
        y=c(.125,.5,.875,.25,.375,.75), group=rep(c("A","B"),each=3))
    f <- scientific_figure(d,"x","y",group="group",key="id",geometry="line_point",
        x_label="Time",y_label="Response",group_label="Method",
        title="Response",context="CP8B fixture")
    p <- plot_profile("journal_single",width=5,height=3.5)
    plain <- compose_plots(list(A=f,B=f), profile=p)
    shared <- compose_plots(list(A=f,B=f), profile=p, shared_legend="Same groups")
    state <- function() list(active=dev.cur(), devices=dev.list(),
        files=list.files(all.files=TRUE,no..=TRUE),
        temporary=list.files(tempdir(),all.files=TRUE,no..=TRUE))
    probe <- function(name, expr, expect) {
        before <- state()
        x <- tryCatch(force(expr), error=identity)
        after <- state()
        stopifnot(identical(before,after), !"Rplots.pdf" %in% after$files)
        status <- if (inherits(x,"error")) conditionMessage(x) else
            if (inherits(x,"cp_audit")) x$status else if (inherits(x,"gTree")) "gTree" else "unexpected"
        print(list(case=name,state=before,status=status))
        stopifnot(grepl(expect,status,fixed=TRUE))
        invisible(x)
    }
    for (z in list(plain,shared,shared)) {
        probe("fresh audit",audit_composition(z),"PASS")
        probe("fresh render",render_composition(z),"gTree")
    }
    probe("invalid audit",audit_composition(list()),"Expected cp_composition")
    probe("invalid render",render_composition(list()),"Expected cp_composition")
    missing <- scientific_figure(data.frame(x=1:2,y=c(NA_real_,1)),"x","y")
    incomplete <- compose_plots(list(A=f,B=missing), profile=p)
    probe("unverified audit",audit_composition(incomplete),"UNVERIFIED")
    probe("unverified render",render_composition(incomplete),"rendering refused")
    ns <- asNamespace("scientivis")
    trace(".cp_composition_prepare_impl", tracer=quote(stop("induced preparation failure")),
        print=FALSE, where=ns)
    tryCatch({
        failed <- probe("induced audit failure",audit_composition(shared),"UNVERIFIED")
        stopifnot(any(grepl("induced preparation failure",failed$checks$detail,fixed=TRUE)))
        probe("render refused after failed audit",render_composition(shared),"rendering refused")
    },finally=untrace(".cp_composition_prepare_impl",where=ns))
    trace(".cp_composition_grob", tracer=quote(stop("induced grob failure")),print=FALSE,where=ns)
    tryCatch(probe("induced render failure",render_composition(shared),"induced grob failure"),
        finally=untrace(".cp_composition_grob",where=ns))
    pdf(NULL)
    one <- dev.cur()
    on.exit(if (one %in% dev.list()) dev.off(one),add=TRUE,after=FALSE)
    probe("one caller device audit",audit_composition(shared),"PASS")
    probe("one caller device render",render_composition(shared),"gTree")
    pdf(NULL)
    two <- dev.cur()
    on.exit(if (two %in% dev.list()) dev.off(two),add=TRUE,after=FALSE)
    dev.set(one)
    probe("two caller devices audit",audit_composition(shared),"PASS")
    probe("two caller devices render",render_composition(shared),"gTree")
    probe("two caller devices rejection",render_composition(incomplete),"rendering refused")
    dev.off(two)
    dev.off(one)
    stopifnot(is.null(dev.list()))
}
exercise()
