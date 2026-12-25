# Generic keyed categorical comparisons: no ranking, aggregation or inference.
.cp_comparison_order <- function(ordering, observed, name) {
    if (is.null(ordering)) return(sort(unique(observed),method="radix"))
    x <- .cp_generic_coordinate(ordering,name)
    if (!is.character(x)||anyNA(x)||anyDuplicated(x)||!setequal(x,observed))
        .cp_error(name," must contain each observed identity exactly once")
    x
}
.cp_comparison_result <- function(records,key,metadata,descriptor,provenance) {
    .cp_names(descriptor,c("kind","orientation","categories","groups","grouped","category_label","group_label","bounds_meaning","baseline"),"comparison descriptor")
    k <- .cp_choice(descriptor$kind,c("bar","dot","bar_interval","dot_interval"),"comparison kind")
    o <- .cp_choice(descriptor$orientation,c("vertical","horizontal"),"orientation")
    grouped <- .cp_choice(descriptor$grouped,c("yes","no"),"grouped")
    bounded <- k %in% c("bar_interval","dot_interval")
    bar <- k %in% c("bar","bar_interval")
    roles <- c("category_value","series_value","value","lower","upper")
    if(any(key %in% c(roles,"center","slot_left","slot_right","cap_left","cap_right"))||!identical(names(records),c(key,roles))) .cp_error("Invalid comparison record roles")
    d <- .cp_keys(records,key)
    for(n in roles[1:2]) {
        d[[n]] <- .cp_generic_coordinate(records[[n]],n)
        if(!is.character(d[[n]])||anyNA(d[[n]])) .cp_error("Complete categorical identities required")
    }
    for(n in roles[3:5]) d[[n]] <- .cp_num(records[[n]],n)
    if(anyNA(d$value)) .cp_error("Complete comparison values required; no automatic omission")
    if(anyDuplicated(d[roles[1:2]])) .cp_error("One supplied record per category/group combination; no aggregation")
    if(bounded) {
        if(anyNA(d[c("lower","upper")])||any(d$lower>d$upper)) .cp_error("Complete ordered bounds required")
    } else if(any(!is.na(d$lower))||any(!is.na(d$upper))) .cp_error("Unexpected bounds")
    cats <- .cp_comparison_order(descriptor$categories,d$category_value,"category_order")
    groups <- .cp_comparison_order(descriptor$groups,d$series_value,"group_order")
    if(length(groups)>6L) .cp_error("At most six groups supported")
    gl <- .cp_text(descriptor$group_label,"group_label",FALSE)
    if(grouped=="no" && (!identical(groups,"Series")||gl!="Series")) .cp_error("Invalid ungrouped comparison")
    bm <- .cp_text(descriptor$bounds_meaning,"bounds_meaning",FALSE)
    if(!bounded && bm!="Not applicable") .cp_error("Bounds meaning requires bounds")
    base <- .cp_num(descriptor$baseline,"baseline")
    if(bar && (!identical(base,0))) .cp_error("Registered bars require a zero baseline")
    if(!bar && length(base)) .cp_error("Baseline applies to bars only")
    m <- .cp_target(metadata$target,metadata$unit,metadata$context,metadata$method)
    if(anyNA(unlist(m))||m$method!="Direct supplied comparisons") .cp_error("Invalid comparison metadata")
    u <- list(kind=k,orientation=o,categories=cats,groups=groups,grouped=grouped,
        category_label=.cp_text(descriptor$category_label,"category_label",FALSE),group_label=gl,bounds_meaning=bm,baseline=base)
    .cp_new_result("comparison",d,key,m,u,NULL,provenance)
}
comparison_result <- function(data, category, value, kind="bar", key=NULL, group=NULL,
    category_order=NULL, group_order=NULL, orientation="vertical", lower=NULL, upper=NULL,
    bounds_meaning=NULL, baseline=NULL, category_label=category, group_label=group,
    title=value, unit="Not declared", context="Supplied scientific comparisons", provenance=NA_character_) {
    if(!is.data.frame(data)||!identical(class(data),"data.frame")||nrow(data)<1L||anyDuplicated(names(data))||anyNA(names(data))) .cp_error("Use a nonempty plain data.frame with unique columns")
    get <- function(n) {n <- .cp_text(n,"column",FALSE);if(!n %in% names(data)) .cp_error("Missing comparison column: ",n);data[[n]]}
    if(is.null(key)) {key <- ".cp_row_id";if(key %in% names(data)) .cp_error("Supply explicit key");data[[key]] <- as.character(seq_len(nrow(data)))}
    if(any(key %in% c("category_value","series_value","value","lower","upper","center","slot_left","slot_right","cap_left","cap_right"))) .cp_error("Key collides with comparison roles")
    d <- .cp_keys(data,key);d$category_value <- .cp_generic_coordinate(get(category),"category")
    d$series_value <- if(is.null(group)) rep("Series",nrow(d)) else .cp_generic_coordinate(get(group),"group")
    d$value <- .cp_num(get(value),"value")
    kind <- .cp_choice(kind,c("bar","dot","bar_interval","dot_interval"),"comparison kind")
    bounded <- kind %in% c("bar_interval","dot_interval")
    if(bounded != (!is.null(lower)&&!is.null(upper)) || xor(is.null(lower),is.null(upper))) .cp_error("Interval kinds require both bounds; other kinds require neither")
    d$lower <- if(bounded) .cp_num(get(lower),"lower") else rep(NA_real_,nrow(d))
    d$upper <- if(bounded) .cp_num(get(upper),"upper") else rep(NA_real_,nrow(d))
    if(is.null(bounds_meaning)) bounds_meaning <- if(bounded) "Supplied bounds; interpretation not declared" else "Not applicable"
    if(is.null(group_label)) group_label <- "Series"
    if(is.null(baseline)) baseline <- if(kind %in% c("bar","bar_interval")) 0 else numeric()
    u <- list(kind=kind,orientation=orientation,categories=category_order,groups=group_order,
        grouped=if(is.null(group)) "no" else "yes",category_label=category_label,group_label=group_label,bounds_meaning=bounds_meaning,baseline=baseline)
    .cp_comparison_result(d,key,.cp_target(title,unit,context,"Direct supplied comparisons"),u,provenance)
}
.cp_comparison_summary <- function(r) {
    d <- .cp_canonical(r)$records;u <- r$uncertainty;g <- length(u$groups)
    center <- as.double(match(d$category_value,u$categories)) + (match(d$series_value,u$groups)-(g+1)/2)*(.75/g)
    d$center <- center;d$slot_left <- center-.25/g;d$slot_right <- center+.25/g
    d$cap_left <- center-.125/g;d$cap_right <- center+.125/g
    list(records=d,descriptor=u)
}
comparison_summary <- function(result) {
    r <- .cp_validate_result(result)
    if(r$domain!="comparison") .cp_error("Expected comparison result")
    .cp_comparison_summary(r)
}
.cp_comparison_plan <- function(f) {
    r <- f$result;u <- r$uncertainty;d <- .cp_comparison_summary(r)$records
    grouped <- u$grouped=="yes";horizontal <- u$orientation=="horizontal"
    bar <- u$kind %in% c("bar","bar_interval");bounded <- u$kind %in% c("bar_interval","dot_interval")
    group <- as.double(match(d$series_value,u$groups))
    with_group <- function(t, ids=group) {if(grouped) t$group <- ids;t}
    with_series <- function(t, ids=group) {t$series <- factor(ids,levels=seq_along(u$groups));t}
    point <- if(horizontal) data.frame(x=d$value,y=d$center) else data.frame(x=d$center,y=d$value)
    rect <- if(horizontal) data.frame(xmin=pmin(0,d$value),xmax=pmax(0,d$value),ymin=d$slot_left,ymax=d$slot_right) else data.frame(xmin=d$slot_left,xmax=d$slot_right,ymin=pmin(0,d$value),ymax=pmax(0,d$value))
    segments <- function(a,b,c,e) if(horizontal) data.frame(x=c,xend=e,y=a,yend=b) else data.frame(x=a,xend=b,y=c,yend=e)
    seg <- rbind(segments(d$center,d$center,d$lower,d$upper),segments(d$cap_left,d$cap_right,d$lower,d$lower),segments(d$cap_left,d$cap_right,d$upper,d$upper))
    expected <- list(with_group(if(bar) rect else point))
    if(bar) expected[[1]]$alpha <- rep(.35,nrow(d))
    if(bounded) expected <- c(expected,list(with_group(seg,rep(group,3L))))
    value_label <- if(r$metadata$unit=="Not declared") r$metadata$target else paste0(r$metadata$target," (",r$metadata$unit,")")
    labs <- list(title=r$metadata$target,x=if(horizontal)value_label else u$category_label,y=if(horizontal)u$category_label else value_label,
        caption=paste(c(paste("Context:",r$metadata$context),if(bar) "Zero baseline; signed supplied values." else "Supplied values; no ranking.",if(grouped) "Fixed group slots; absent combinations remain empty.",if(bounded) paste("Bounds:",u$bounds_meaning)),collapse="\n"))
    if(grouped) {labs$colour <- u$group_label;if(bar) labs$fill <- u$group_label else labs$shape <- u$group_label}
    ax <- if(horizontal) "y" else "x"
    list(ready=TRUE,data=with_series(if(bar)rect else point),segments=with_series(seg,rep(group,3L)),
        expected=expected,geom_classes=c(if(bar)"GeomRect" else "GeomPoint",if(bounded)"GeomSegment"),
        group_labels=if(grouped)u$groups else NULL,series_aesthetics=if(grouped)c(list(if(bar)c("colour","fill") else c("colour","shape")),if(bounded)list("colour")) else NULL,
        mark_colour=if(grouped)NULL else "#176B91",mark_aesthetics=c(if(bar)"fill" else "colour",if(bounded)"colour"),
        categorical=ax,breaks=as.double(seq_along(u$categories)),labels=u$categories,category_limits=c(.5,length(u$categories)+.5),labs=labs)
}
