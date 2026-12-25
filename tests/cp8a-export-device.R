library(scientivis)

exercise <- function() {
    stopifnot(is.null(dev.list()))
    original <- getwd()
    scratch <- tempfile("cp8a-export-")
    dir.create(scratch)
    setwd(scratch)
    on.exit({setwd(original); unlink(scratch, recursive=TRUE)}, add=TRUE)
    state <- function() list(active=dev.cur(), inventory=dev.list())
    files <- function() list.files(all.files=TRUE, no..=TRUE)
    temp <- function() list.files(tempdir(), all.files=TRUE, no..=TRUE)
    d <- data.frame(id=letters[1:6], x=rep(0:2,2),
        y=c(.125,.5,.875,.25,.375,.75), group=rep(c("A","B"),each=3))
    f <- scientific_figure(d,"x","y",group="group",key="id",geometry="line_point",
        x_label="Time",y_label="Response",group_label="Method",
        title="Response",context="CP8A fixture")
    p <- plot_profile("journal_single",width=5,height=3.5)
    make <- function(legend=NULL, height=NULL)
        compose_plots(list(A=f,B=f), profile=p, shared_legend=legend, legend_height=height)
    shared <- make("Identical method identities")
    simple <- make()
    attempt <- function(label, expr, creates=character(), error=NULL) {
        initial <- state(); before <- files(); temporary <- temp()
        result <- tryCatch(force(expr),error=identity)
        final <- state(); after <- files()
        print(list(case=label, initial=initial, final=final, intended=creates,
            added=setdiff(after,before), unexpected=setdiff(after,union(before,creates)),
            temporary=setdiff(temp(),temporary),
            result=if(inherits(result,"error")) conditionMessage(result) else "success"))
        stopifnot(identical(initial,final), identical(sort(after),sort(union(before,creates))),
            identical(temp(),temporary), !"Rplots.pdf" %in% after)
        if (is.null(error)) {
            stopifnot(!inherits(result,"error"), all(file.info(creates)$size > 0))
        } else {
            stopifnot(inherits(result,"error"), grepl(error, conditionMessage(result), ignore.case=TRUE))
        }
    }
    attempt("null device shared PDF", export_composition(shared,"shared.pdf"), "shared.pdf")
    attempt("null device plain PDF", export_composition(simple,"simple.pdf"), "simple.pdf")
    attempt("consecutive PDF", export_composition(shared,"repeat.pdf"), "repeat.pdf")
    original_pdf <- tools::md5sum("shared.pdf")
    attempt("overwrite refused", export_composition(shared,"shared.pdf"), error="overwrite")
    stopifnot(identical(tools::md5sum("shared.pdf"), original_pdf))
    attempt("PNG refused by PDF-only contract", export_composition(shared,"out.png"), error="PDF path")
    attempt("SVG refused by PDF-only contract", export_composition(shared,"out.svg"), error="PDF path")
    attempt("unsupported extension", export_composition(shared,"out.jpg"), error="PDF path")
    attempt("invalid composition", export_composition(list(),"invalid.pdf"), error="cp_composition")
    attempt("insufficient guide space", export_composition(make("Identical", .001),"tight.pdf"),
        error="exceeds reserved space")
    missing <- scientific_figure(data.frame(x=1:2,y=c(NA_real_,1)),"x","y")
    unavailable <- compose_plots(list(A=f,B=missing), profile=p)
    attempt("unverified panel after device opens", export_composition(unavailable,"unverified.pdf"),
        error="not fully verified")
    ns <- asNamespace("scientivis")
    trace(".cp_composition_grob", tracer=quote(stop("induced render error")), print=FALSE, where=ns)
    tryCatch(attempt("induced render failure", export_composition(shared,"failed.pdf"),
        error="induced render error"), finally=untrace(".cp_composition_grob", where=ns))
    pdf("caller-one.pdf")
    one <- dev.cur()
    on.exit(if(one %in% dev.list()) dev.off(one),add=TRUE,after=FALSE)
    attempt("one caller PDF", export_composition(shared,"one.pdf"),"one.pdf")
    pdf("caller-two.pdf")
    two <- dev.cur()
    on.exit(if(two %in% dev.list()) dev.off(two),add=TRUE,after=FALSE)
    dev.set(one)
    attempt("two caller devices with older one active", export_composition(shared,"two.pdf"),"two.pdf")
    attempt("failure with two caller devices", export_composition(make("Identical",.001),"fail-two.pdf"),
        error="exceeds reserved space")
    dev.off(two)
    dev.off(one)
    stopifnot(is.null(dev.list()))
    if (nzchar(Sys.getenv("CP8A_ARTIFACTS"))) {
        stopifnot(all(file.copy(c("shared.pdf","simple.pdf"), Sys.getenv("CP8A_ARTIFACTS"), overwrite=TRUE)))
    }
}
exercise()
