# Complete keyed pairs on a user-declared common measurement scale.
.cp_relationship_geometry <- function(r) if(r$uncertainty$kind=="calibration") "generic_line_point" else "generic_point"
.cp_relationship_result <- function(records,key,metadata,descriptor,provenance) {
    .cp_names(descriptor,c("kind","first_label","second_label","grouped","group_label","multiplier"),"relationship descriptor")
    k <- .cp_choice(descriptor$kind,c("paired","deviation","mean_difference","calibration"),"relationship kind")
    a <- .cp_text(descriptor$first_label,"first label",FALSE); b <- .cp_text(descriptor$second_label,"second label",FALSE)
    grouped <- .cp_choice(descriptor$grouped,c("yes","no"),"grouped"); gl <- .cp_text(descriptor$group_label,"group label",FALSE)
    mult <- .cp_num(descriptor$multiplier,"multiplier")
    if(length(mult) && (k!="mean_difference" || length(mult)!=1L || anyNA(mult) || mult<=0)) .cp_error("Positive scalar multiplier applies only to mean_difference")
    roles <- c("first_value","second_value","series_value")
    if(any(key %in% c(roles,"plot_x","plot_y","x_value","y_value","lower","upper")) || !identical(names(records),c(key,roles))) .cp_error("Invalid paired record roles")
    d <- .cp_keys(records,key)
    for(n in roles[1:2]) d[[n]] <- .cp_num(records[[n]],n)
    if(anyNA(d[roles[1:2]])) .cp_error("Complete pairs required; no automatic omission")
    d$series_value <- .cp_generic_coordinate(records$series_value,"group")
    if(!is.character(d$series_value)||anyNA(d$series_value)||length(unique(d$series_value))>6L) .cp_error("Require complete categorical identities, at most six groups")
    if(grouped=="no" && (!all(d$series_value=="Series")||gl!="Series")) .cp_error("Invalid ungrouped declaration")
    if(k=="mean_difference" && grouped=="yes") .cp_error("Mean-difference summary is ungrouped in this scope")
    if(k=="calibration") {
        if(any(d$first_value<0|d$first_value>1|d$second_value<0|d$second_value>1)) .cp_error("Probability calibration requires supplied coordinates in [0,1]")
        if(anyDuplicated(d[c("series_value","first_value")])||any(table(d$series_value)<2L)) .cp_error("Calibration requires at least two distinct expected knots per group")
    }
    if(length(mult) && nrow(d)<2L) .cp_error("Descriptive SD limits require at least two pairs")
    m <- .cp_target(metadata$target,metadata$unit,metadata$context,metadata$method)
    if(anyNA(unlist(m))||m$method!="Complete paired coordinates") .cp_error("Invalid relationship metadata")
    if(m$unit=="Not declared") .cp_error("Declare common measurement unit or dimensionless scale")
    if(k=="calibration" && m$unit!="probability") .cp_error("Calibration unit must be probability")
    u <- list(kind=k,first_label=a,second_label=b,grouped=grouped,group_label=gl,multiplier=mult)
    r <- .cp_new_result("relationship",d,key,m,u,NULL,provenance)
    .cp_relationship_summary(r)
    r
}
relationship_result <- function(data, first, second, kind = "paired", key = NULL,
                                group = NULL, first_label = first, second_label = second,
                                unit, title = "Paired scientific measurements",
                                context = "Supplied paired observations", group_label = group,
                                multiplier = NULL, provenance = NA_character_) {
    if(!is.data.frame(data)||!identical(class(data),"data.frame")||nrow(data)<1L||anyDuplicated(names(data))||anyNA(names(data))) .cp_error("Use a nonempty plain data.frame with unique columns")
    get <- function(n) {n <- .cp_text(n,"column",FALSE);if(!n %in% names(data)) .cp_error("Missing paired column: ",n);data[[n]]}
    if(is.null(key)) {key <- ".cp_row_id";if(key %in% names(data)) .cp_error("Supply explicit key");data[[key]] <- as.character(seq_len(nrow(data)))}
    if(any(key %in% c("first_value","second_value","series_value","plot_x","plot_y","x_value","y_value","lower","upper"))) .cp_error("Key collides with relationship roles")
    d <- .cp_keys(data,key); d$first_value <- .cp_num(get(first),"first");d$second_value <- .cp_num(get(second),"second")
    d$series_value <- if(is.null(group)) rep("Series",nrow(d)) else .cp_generic_coordinate(get(group),"group")
    if(is.null(group_label)) group_label <- "Series"
    u <- list(kind=kind,first_label=first_label,second_label=second_label,grouped=if(is.null(group)) "no" else "yes",group_label=group_label,multiplier=if(is.null(multiplier)) numeric() else multiplier)
    .cp_relationship_result(d,key,.cp_target(title,unit,context,"Complete paired coordinates"),u,provenance)
}
.cp_relationship_summary <- function(r) {
    d <- .cp_canonical(r)$records; u <- r$uncertainty
    a <- d$first_value; b <- d$second_value
    d$plot_x <- a;d$plot_y <- b
    refs <- numeric(); metrics <- data.frame(n=as.double(nrow(d)))
    if(u$kind=="deviation" || u$kind=="mean_difference") {
        d$plot_y <- b-a
        if(any(!is.finite(d$plot_y))) .cp_error("Paired difference exceeds finite numerical range")
        if(u$kind=="deviation") refs <- c("Zero difference"=0)
        else {
            # Half-sum avoids overflowing the sum for finite, same-sign large inputs.
            d$plot_x <- a/2+b/2
            m <- mean(d$plot_y);metrics$mean_difference <- m
            refs <- c("Mean difference"=m)
            if(length(u$multiplier)) {
                sd <- stats::sd(d$plot_y); delta <- u$multiplier*sd
                if(!is.finite(delta)) .cp_error("Descriptive spread exceeds finite numerical range")
                metrics$sample_sd <- sd; metrics$lower <- m-delta;metrics$upper <- m+delta
                if(sd==0) refs <- c("Mean and both descriptive limits (zero SD)"=m)
                else {
                    refs <- c("Lower descriptive limit"=m-delta,refs,"Upper descriptive limit"=m+delta)
                    if(anyDuplicated(refs)) .cp_error("Descriptive limits collapse at stored precision")
                }
            }
        }
    }
    if(any(!is.finite(c(d$plot_x,d$plot_y,unlist(metrics),refs)))) .cp_error("Paired transformation exceeds finite numerical range")
    list(pairs=d,metrics=metrics,h_reference=refs,descriptor=u)
}
relationship_summary <- function(result) {
    r <- .cp_validate_result(result)
    if(r$domain!="relationship") .cp_error("Expected relationship result")
    .cp_relationship_summary(r)
}
.cp_relationship_plan <- function(f) {
    r <- f$result;u <- r$uncertainty;s <- .cp_relationship_summary(r);d <- s$pairs
    k <- u$kind; xl <- u$first_label; yl <- u$second_label; limx <- limy <- NULL; linear <- NULL
    text <- paste("Complete pairs:",nrow(d),"| Common scale declared by user.")
    span <- function(x) { a <- range(x); if(a[1L]<a[2L]) a else NULL }
    if(k %in% c("paired","calibration")) {
        linear <- list(label="Equality (second = first)",intercept=0,slope=1)
        limx <- limy <- if(k=="calibration") c(0,1) else span(c(d$plot_x,d$plot_y))
        if(k=="calibration") text <- paste(text,"Supplied probability summaries; no binning or calibration fit. Lines connect supplied knots.")
        else text <- paste(text,"Equality refers to coordinates, not panel angle or statistical agreement.")
    } else {
        yl <- paste(u$second_label,"minus",u$first_label)
        limy <- span(c(d$plot_y,s$h_reference))
        if(k=="mean_difference") {
            xl <- paste("Mean of",u$first_label,"and",u$second_label)
            if(length(u$multiplier)) text <- paste(text,"Descriptive mean +/-",sprintf("%.17g",u$multiplier),"sample SD; not confidence or coverage limits.")
        }
    }
    g <- scientific_figure(d,"plot_x","plot_y",group=if(u$grouped=="yes") "series_value" else NULL,
        geometry=if(k=="calibration") "line_point" else "point",key=r$key,x_label=xl,y_label=yl,
        x_unit=r$metadata$unit,y_unit=r$metadata$unit,title=r$metadata$target,group_label=u$group_label,
        caption=text,context=r$metadata$context,x_limits=limx,y_limits=limy,h_reference=s$h_reference,linear_reference=linear)
    .cp_generic_plan(g,.cp_canonical(g$result)$records)
}
