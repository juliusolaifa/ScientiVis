# Unweighted descriptive distributions. Raw keyed observations are authoritative;
# summary tables are deterministic and are not delegated to ggplot statistics.
.cp_distribution_result <- function(records,key,metadata,descriptor,provenance) {
    .cp_names(descriptor,c("kind","normalization","breaks","bandwidth","grid","grouped","group_label"),"distribution descriptor")
    kind <- .cp_choice(descriptor$kind,c("histogram","density","ecdf","boxplot"),"distribution kind")
    norm <- .cp_choice(descriptor$normalization,if(kind=="histogram")c("count","relative_frequency","density") else "not_applicable","normalization")
    grouped <- .cp_choice(descriptor$grouped,c("yes","no"),"grouped")
    label <- .cp_text(descriptor$group_label,"group_label",FALSE)
    if (any(key %in% c("observation","series_value")) || !identical(names(records),c(key,"observation","series_value"))) .cp_error("Invalid distribution record roles")
    d <- .cp_keys(records,key); d$observation <- .cp_num(records$observation,"observation")
    d$series_value <- .cp_generic_coordinate(records$series_value,"group")
    if(anyNA(d$observation)) .cp_error("Distribution summaries require complete observations; no automatic omission")
    if(!is.character(d$series_value)||anyNA(d$series_value)) .cp_error("Group identities must be complete categorical text")
    if(grouped=="no" && (!all(d$series_value=="Series")||label!="Series")) .cp_error("Invalid ungrouped distribution")
    if(grouped=="yes" && kind!="boxplot") .cp_error("CP5D grouping is supported for boxplots only")
    b <- .cp_num(descriptor$breaks,"breaks"); h <- .cp_num(descriptor$bandwidth,"bandwidth"); g <- .cp_num(descriptor$grid,"grid")
    if(kind=="histogram") {
        if(length(b)<2L||anyNA(b)||any(!is.finite(diff(b))|diff(b)<=0)) .cp_error("Supply strictly increasing finite breaks with finite widths")
        if(any(d$observation<b[1L]|d$observation>b[length(b)])) .cp_error("Breaks must contain all observations")
    } else if(length(b)) .cp_error("Breaks apply only to histograms")
    if(kind=="density") {
        if(length(h)!=1L||anyNA(h)||h<=0||!is.finite(1/h)) .cp_error("Supply a positive finite bandwidth with finite reciprocal")
        if(length(g)<2L||anyNA(g)||any(!is.finite(diff(g))|diff(g)<=0)) .cp_error("Supply a strictly increasing finite evaluation grid")
    } else if(length(h)||length(g)) .cp_error("Bandwidth and grid apply only to density")
    m <- .cp_target(metadata$target,metadata$unit,metadata$context,metadata$method)
    if(anyNA(unlist(m))||m$method!="Unweighted descriptive distribution") .cp_error("Invalid distribution metadata")
    u <- list(kind=kind,normalization=norm,breaks=b,bandwidth=h,grid=g,grouped=grouped,group_label=label)
    r <- .cp_new_result("distribution",d,key,m,u,NULL,provenance)
    # Validate derived finite coordinates at construction, not during export.
    .cp_distribution_summary(r)
    r
}
distribution_result <- function(data, value, kind, key = NULL, group = NULL,
                                breaks = NULL, normalization = NULL,
                                bandwidth = NULL, grid = NULL, title = value,
                                unit = "Not declared", context = "Descriptive observations",
                                group_label = group, provenance = NA_character_) {
    if(!is.data.frame(data)||!identical(class(data),"data.frame")||nrow(data)<1L||anyDuplicated(names(data))||anyNA(names(data))) .cp_error("Use a nonempty plain data.frame with unique columns")
    get <- function(n) {n <- .cp_text(n,"column",FALSE);if(!n %in% names(data)) .cp_error("Missing distribution column: ",n);data[[n]]}
    if(is.null(key)) {key <- ".cp_row_id";if(key %in% names(data)) .cp_error("Supply explicit key");data[[key]] <- as.character(seq_len(nrow(data)))}
    if(any(key %in% c("observation","series_value"))) .cp_error("Key collides with distribution roles")
    d <- .cp_keys(data,key);d$observation <- .cp_num(get(value),"value")
    d$series_value <- if(is.null(group)) rep("Series",nrow(d)) else .cp_generic_coordinate(get(group),"group")
    kind <- .cp_choice(kind,c("histogram","density","ecdf","boxplot"),"distribution kind")
    if(is.null(normalization)) normalization <- if(kind=="histogram") "count" else "not_applicable"
    if(is.null(group_label)) group_label <- "Series"
    u <- list(kind=kind,normalization=normalization,breaks=if(is.null(breaks)) numeric() else breaks,
        bandwidth=if(is.null(bandwidth)) numeric() else bandwidth,grid=if(is.null(grid)) numeric() else grid,
        grouped=if(is.null(group)) "no" else "yes",group_label=group_label)
    .cp_distribution_result(d,key,.cp_target(title,unit,context,"Unweighted descriptive distribution"),u,provenance)
}
.cp_distribution_summary <- function(r) {
    u <- r$uncertainty; d <- r$records; x <- sort(d$observation); n <- length(x)
    outliers <- data.frame(series_value=character(),observation=numeric())
    if(u$kind=="histogram") {
        b <- u$breaks; k <- length(b)-1L
        # [b_i,b_(i+1)) except final bin includes its right endpoint.
        idx <- findInterval(x,b,rightmost.closed=TRUE); count <- as.double(tabulate(idx,nbins=k))
        if(sum(count)!=n) .cp_error("Histogram lost observations")
        rel <- count/n; dens <- rel/diff(b)
        tab <- data.frame(left=b[seq_len(k)],right=b[-1L],count=count,relative_frequency=rel,density=dens)
    } else if(u$kind=="density") {
        y <- vapply(u$grid,function(t) mean(stats::dnorm((t-x)/u$bandwidth))/u$bandwidth,numeric(1))
        tab <- data.frame(x=u$grid,density=y)
    } else if(u$kind=="ecdf") {
        v <- unique(x); count <- as.double(tabulate(match(x,v),nbins=length(v))); cum <- cumsum(count)
        tab <- data.frame(x=v,count=count,left=(cum-count)/n,right=cum/n)
    } else {
        groups <- sort(unique(d$series_value),method="radix")
        rows <- lapply(groups,function(s) {
            v <- sort(d$observation[d$series_value==s]); q <- as.double(stats::quantile(v,c(.25,.5,.75),type=7,names=FALSE))
            iqr <- q[3L]-q[1L]; fences <- c(q[1L]-1.5*iqr,q[3L]+1.5*iqr)
            if(any(!is.finite(c(q,iqr,fences)))) .cp_error("Boxplot arithmetic exceeds finite numeric range")
            keep <- v>=fences[1L]&v<=fences[2L]
            list(row=data.frame(series_value=s,n=as.double(length(v)),lower_whisker=min(v[keep]),q1=q[1L],median=q[2L],q3=q[3L],upper_whisker=max(v[keep])),
                out=data.frame(series_value=rep(s,sum(!keep)),observation=v[!keep]))
        })
        tab <- do.call(rbind,lapply(rows,`[[`,"row"));outliers <- do.call(rbind,lapply(rows,`[[`,"out"));rownames(outliers)<-NULL
    }
    if(any(!is.finite(unlist(tab[vapply(tab,is.numeric,logical(1))])))) .cp_error("Distribution arithmetic exceeds finite numeric range")
    list(summary=tab,outliers=outliers,n=as.double(n),descriptor=u)
}
distribution_summary <- function(result) {
    r <- .cp_validate_result(result)
    if(r$domain!="distribution") .cp_error("Expected distribution result")
    .cp_distribution_summary(r)
}
.cp_distribution_plan <- function(f,d) {
    r <- f$result; u <- r$uncertainty; s <- .cp_distribution_summary(r); t <- s$summary
    title <- r$metadata$target; unit <- r$metadata$unit
    value_label <- if(unit=="Not declared") title else paste0(title," (",unit,")")
    caption <- paste("Context:",r$metadata$context,"| Unweighted observations:",s$n)
    plan <- list(ready=TRUE,group_labels=NULL,mark_colour="#176B91",labs=list(title=title,x=value_label,y="",caption=caption))
    if(u$kind=="histogram") {
        a <- data.frame(xmin=t$left,xmax=t$right,ymin=rep(0,nrow(t)),ymax=t[[u$normalization]])
        plan$data <- a;plan$expected <- list(cbind(a,alpha=.35));plan$geom_classes <- "GeomRect";plan$mark_aesthetics <- "fill"
        plan$labs$y <- switch(u$normalization,count="Count",relative_frequency="Relative frequency",density=if(unit=="Not declared") "Density" else paste0("Density (1/",unit,")"))
        plan$labs$caption <- paste(caption,"Bins left closed/right open; final bin right closed. Empty bins retained.",sep="\n")
    } else if(u$kind=="density") {
        a <- data.frame(x=t$x,y=t$density);plan$data <- a;plan$expected <- list(cbind(a,group=1));plan$geom_classes <- "GeomLine";plan$ordered_layers <- 1L
        plan$labs$y <- if(unit=="Not declared") "Density" else paste0("Density (1/",unit,")")
        plan$labs$caption <- paste(caption,paste("Gaussian KDE; bandwidth =",sprintf("%.17g",u$bandwidth)),"Finite supplied evaluation grid; no tail renormalization.",sep="\n")
    } else if(u$kind=="ecdf") {
        a <- data.frame(x=rep(t$x,each=2L),y=as.vector(rbind(t$left,t$right)))
        b <- data.frame(x=t$x,y=t$right);plan$data <- a;plan$points <- b;plan$expected <- list(cbind(a,group=1),cbind(b,group=1));plan$geom_classes <- c("GeomPath","GeomPoint")
        plan$ordered_layers <- 1L;plan$ordered_fields <- c("x","y","group");plan$probability_axis <- "y";plan$labs$y <- "Empirical cumulative probability"
        plan$labs$caption <- paste(caption,"Right-continuous ECDF; all tied observations counted. Plot spans observed extrema.",sep="\n")
    } else {
        x <- as.double(seq_len(nrow(t))); a <- data.frame(xmin=x-.25,xmax=x+.25,ymin=t$q1,ymax=t$q3)
        seg <- function(x,xend,y,yend) data.frame(x=x,xend=xend,y=y,yend=yend)
        w <- rbind(seg(x,x,t$lower_whisker,t$q1),seg(x,x,t$q3,t$upper_whisker),seg(x-.125,x+.125,t$lower_whisker,t$lower_whisker),seg(x-.125,x+.125,t$upper_whisker,t$upper_whisker))
        med <- seg(x-.25,x+.25,t$median,t$median);pts <- data.frame(x=as.double(match(s$outliers$series_value,t$series_value)),y=s$outliers$observation)
        plan$data <- a;plan$segments <- w;plan$medians <- med;plan$points <- pts;plan$expected <- c(list(w,cbind(a,alpha=.18),med),if(nrow(pts))list(pts));plan$geom_classes <- c("GeomSegment","GeomRect","GeomSegment",if(nrow(pts))"GeomPoint");plan$mark_aesthetics <- c("colour","fill","colour",if(nrow(pts))"colour")
        plan$categorical <- "x";plan$breaks <- x;plan$labels <- t$series_value;plan$labs$x <- u$group_label;plan$labs$y <- value_label
        plan$labs$caption <- paste(caption,"Type 7 quartiles; whiskers are extreme observations within inclusive 1.5 IQR fences.",paste(paste0(t$series_value,": n=",t$n),collapse="; "),"Outlying observations retained; coincident marks may overlap.",sep="\n")
    }
    plan
}
