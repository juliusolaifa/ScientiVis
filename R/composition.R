# CP5G: explicit panel composition. No merging of statistical content or scale rewriting.
.cp_composition_decl <- function(x, name) {
    if (is.null(x)) return(NULL)
    x <- .cp_text(x, name, FALSE)
    if (grepl('[\r\n]', x)) .cp_error(name, ' must be a single-line declaration')
    x
}
.cp_composition_axis <- function(x, axis) {
    f <- x$figure; r <- f$result; u <- r$uncertainty
    if (r$domain != 'scientific_data' || !is.numeric(r$records[[paste0(axis, '_value')]]) ||
        length(u[[paste0(axis, '_limits')]]) != 2L)
        .cp_error('Shared ', axis, ' requires generic numerical coordinates with explicit limits')
    unit <- if (axis == 'x') u$x_unit else r$metadata$unit
    if (is.na(unit) || unit == 'Not declared') .cp_error('Shared axis requires declared units')
    list(label = u[[paste0(axis, '_label')]], unit = unit, limits = u[[paste0(axis, '_limits')]])
}
.cp_composition_legend <- function(x) {
    f <- x$figure; u <- f$result$uncertainty
    if (f$result$domain != 'scientific_data' || f$geometry != 'generic_line_point' || u$grouped != 'yes')
        .cp_error('Shared legend is registered only for grouped generic line-point panels')
    plan <- .cp_presentation_plan(x)
    list(label = u$group_label, groups = plan$group_labels, encodings = plan$encodings,
        keys = x$keys, palette = x$palette)
}
.cp_composition_same <- function(x, detail) {
    if (!all(vapply(x, function(z) identical(z, x[[1L]]), logical(1)))) .cp_error(detail)
    invisible(TRUE)
}
compose_plots <- function(panels, ncol = 2L, profile = 'journal_single', appearance = 'light',
                          shared_x = NULL, shared_y = NULL, shared_legend = NULL,
                          legend_height = NULL) {
    if (!is.list(panels) || is.object(panels) || length(panels) < 2L || length(panels) > 6L ||
        is.null(names(panels)) || anyNA(names(panels)) || anyDuplicated(names(panels)) ||
        any(!grepl('^[A-Za-z][A-Za-z0-9_]{0,11}$', names(panels))))
        .cp_error('Supply two to six named panels with distinct short ASCII identifiers')
    ncol <- .cp_profile_number(ncol, 'ncol', length(panels))
    if (ncol != floor(ncol)) .cp_error('ncol must be an integer')
    ncol <- as.integer(ncol)
    pr <- .cp_validate_profile(profile)
    appearance <- .cp_choice(appearance, c('light','warm','dark','monochrome'), 'appearance')
    pp <- lapply(panels, function(p) {
        if (inherits(p, 'cp_figure')) p <- present_plot(p, pr, appearance)
        p <- .cp_validate_presentation(p)
        if (!identical(p$profile, pr) || p$appearance != appearance)
            .cp_error('Panel profiles and appearances must agree with the composition; no implicit restyling')
        if (p$caption != 'full') .cp_error('Compact panels require a companion table; composition refuses them')
        p
    })
    sx <- .cp_composition_decl(shared_x, 'shared_x')
    sy <- .cp_composition_decl(shared_y, 'shared_y')
    sl <- .cp_composition_decl(shared_legend, 'shared_legend')
    if (!is.null(sx)) .cp_composition_same(lapply(pp, .cp_composition_axis, axis='x'), 'Incompatible shared x labels, units or limits')
    if (!is.null(sy)) .cp_composition_same(lapply(pp, .cp_composition_axis, axis='y'), 'Incompatible shared y labels, units or limits')
    if (!is.null(sl)) {
        .cp_composition_same(lapply(pp, .cp_composition_legend), 'Incompatible shared legend groups, labels or encodings')
        if (is.null(legend_height)) legend_height <- max(.8, 3*pr$base_size/72)
        legend_height <- .cp_profile_number(legend_height, 'legend_height', 10)
    } else {
        if (!is.null(legend_height) && !identical(legend_height, 0)) .cp_error('legend_height requires a shared legend')
        legend_height <- 0
    }
    # Preserve native panel dimensions. Separate header and guide rows never shrink the panels.
    tag_height <- max(.25, 1.8*pr$base_size/72)
    nr <- as.integer(ceiling(length(pp)/ncol)); idx <- seq_along(pp)-1L
    row <- as.integer(idx %/% ncol + 1L); column <- as.integer(idx %% ncol + 1L)
    width <- ncol*pr$width; height <- nr*(pr$height+tag_height)+legend_height
    if (width > 50 || height > 50) .cp_error('Composition dimensions exceed 50 inches')
    layout <- data.frame(panel=names(pp), row=row, column=column,
        left=(column-1)*pr$width, top=(row-1)*(pr$height+tag_height)+tag_height,
        width=rep(pr$width,length(pp)), height=rep(pr$height,length(pp)), stringsAsFactors=FALSE)
    structure(list(schema_version='1.0', panels=pp, ncol=ncol, nrow=nr, profile=pr,
        appearance=appearance, shared_x=sx, shared_y=sy, shared_legend=sl,
        legend_height=legend_height, tag_height=tag_height, width=width, height=height,
        layout=layout), class='cp_composition')
}
.cp_validate_composition <- function(x) {
    if (!identical(class(x),'cp_composition')) .cp_error('Expected cp_composition')
    .cp_names(x,c('schema_version','panels','ncol','nrow','profile','appearance','shared_x','shared_y',
        'shared_legend','legend_height','tag_height','width','height','layout'),'composition')
    z <- compose_plots(x$panels,x$ncol,x$profile,x$appearance,x$shared_x,x$shared_y,x$shared_legend,x$legend_height)
    if (!identical(x,z)) .cp_error('Composition is not in validated constructor form')
    z
}
.cp_composition_build <- function(p) {
    b <- ggplot2::ggplot_build(p)
    if (length(b$layout$panel_params)!=1L) .cp_error('Expected single-panel registered plot')
    par <- b$layout$panel_params[[1L]]
    list(layers=lapply(b$data,as.data.frame), labels=as.list(ggplot2::get_labs(p)),
        x=par$x.range, y=par$y.range,
        x_breaks=par$x$get_breaks(), y_breaks=par$y$get_breaks())
}
.cp_composition_guide_data <- function(p) {
    b <- ggplot2::ggplot_build(p)
    ans <- lapply(c('colour','shape','linetype'),function(a) ggplot2::get_guide_data(b,a))
    if (any(vapply(ans,is.null,logical(1)))) .cp_error('Shared guide keys unavailable')
    ans
}
.cp_composition_prepare_impl <- function(x) {
    plots <- lapply(x$panels, .cp_render_presentation)
    builds <- lapply(plots,.cp_composition_build)
    for (a in c('x','y')) if (!is.null(x[[paste0('shared_',a)]])) {
        vals <- lapply(builds,function(b) b[c(a,paste0(a,'_breaks'))])
        if (any(vapply(vals,function(z) length(z[[1L]])!=2L || any(!is.finite(z[[1L]])),logical(1))))
            .cp_error('Shared trained range unavailable')
        .cp_composition_same(vals,paste('Trained',a,'ranges or breaks differ'))
    }
    guide <- NULL
    if (!is.null(x$shared_legend)) {
        .cp_composition_same(lapply(plots,.cp_composition_guide_data),'Actual guide keys differ')
        first <- plots[[1L]] + ggplot2::theme(legend.position='bottom')
        if (!identical(.cp_composition_build(first),builds[[1L]]) ||
            !identical(.cp_composition_guide_data(first),.cp_composition_guide_data(plots[[1L]])))
            .cp_error('Guide positioning changes registered mappings')
        gt <- ggplot2::ggplotGrob(first)
        ix <- which(startsWith(gt$layout$name,'guide-box') &
            !vapply(gt$grobs,inherits,logical(1),'zeroGrob'))
        if (length(ix)!=1L) .cp_error('Expected one actual shared guide container')
        guide <- gt$grobs[[ix]]
        plots <- lapply(plots,function(p) p + ggplot2::theme(legend.position='none'))
        # Verify suppression changes no numerical layer, label or trained coordinate evidence.
        if (!identical(lapply(plots,.cp_composition_build),builds)) .cp_error('Guide suppression changes panel bindings')
        for (p in plots) {
            gt0 <- ggplot2::ggplotGrob(p)
            if (any(startsWith(gt0$layout$name,'guide-box') & !vapply(gt0$grobs,inherits,logical(1),'zeroGrob')))
                .cp_error('Expected local guide suppression')
        }
    }
    list(plots=plots,builds=builds,guide=guide)
}
.cp_composition_prepare <- function(x) {
    withCallingHandlers(.cp_composition_prepare_impl(x), warning=function(w)
        .cp_error('Unexpected composition build warning: ',conditionMessage(w)))
}
# Standalone preparation can ask grid for text metrics before any drawing.
.cp_with_composition_device <- function(code) {
    if (grDevices::dev.cur() != 1L) return(force(code))
    grDevices::pdf(NULL)
    device <- grDevices::dev.cur()
    on.exit(if (device %in% grDevices::dev.list()) grDevices::dev.off(device), add = TRUE)
    force(code)
}
audit_composition <- function(composition, scope='specification') {
    x <- .cp_validate_composition(composition)
    scope <- .cp_choice(scope,c('specification','artifact'),'scope')
    .cp_with_composition_device({
        rows <- lapply(names(x$panels),function(id) {
            a <- audit_presentation(x$panels[[id]])$checks
            a$id <- paste(id,a$id,sep='.')
            a
        })
        checks <- do.call(rbind,rows); rownames(checks) <- NULL
        checks <- rbind(checks,.cp_check('layout','PASS','Validated row-major panel IDs and fixed native cell dimensions'))
        prepared <- tryCatch(.cp_composition_prepare(x),error=identity)
        if (inherits(prepared,'error')) checks <- rbind(checks,.cp_check('composition.bindings','UNVERIFIED',conditionMessage(prepared)))
        else checks <- rbind(checks,.cp_check('composition.bindings','PASS','Panel builds retained; requested trained ranges and guide mappings agree'))
        if (scope=='artifact') checks <- rbind(checks,.cp_check('artifact','UNVERIFIED','No rendered artifact fidelity or visibility certificate'))
        a <- .cp_audit(checks,NULL,paste0('composition_',scope))
        a$limitations <- c('Specification only; panel labels, units and common group meaning are user declarations, not independently established scientific equivalence.',
            'Shared ranges do not imply physically equal plotting areas or aligned axes. Shared legend restricted to identical registered line-point guide recipes.',
            'No general clipping, overlap, legibility or rendered artifact guarantee.')
        a
    })
}
.cp_composition_grob <- function(x, prepared) {
    pr <- x$profile; tok <- .cp_theme_tokens(pr$layout,x$appearance)
    heights <- rep(c(x$tag_height,pr$height),x$nrow)
    if (!is.null(prepared$guide)) heights <- c(heights,x$legend_height)
    lay <- grid::grid.layout(length(heights),x$ncol,widths=grid::unit(rep(pr$width,x$ncol),'inches'),heights=grid::unit(heights,'inches'))
    children <- list(grid::rectGrob(gp=grid::gpar(fill=tok$canvas,col=NA),name='composition_background'))
    for (i in seq_along(x$panels)) {
        row <- x$layout$row[i]; col <- x$layout$column[i]; id <- x$layout$panel[i]
        children[[length(children)+1L]] <- grid::textGrob(paste0('(',id,')'),x=grid::unit(pr$margin_pt,'bigpts'),just='left',
            gp=grid::gpar(col=tok$ink,fontface='bold',fontsize=pr$base_size,fontfamily=pr$base_family),
            vp=grid::viewport(layout.pos.row=2L*row-1L,layout.pos.col=col,clip='on',name=paste0('tag_cell_',id)),name=paste0('tag_',id))
        children[[length(children)+1L]] <- grid::grobTree(ggplot2::ggplotGrob(prepared$plots[[i]]),
            vp=grid::viewport(layout.pos.row=2L*row,layout.pos.col=col,clip='on',name=paste0('panel_cell_',id)),name=paste0('panel_',id))
    }
    if (!is.null(prepared$guide)) children[[length(children)+1L]] <- grid::grobTree(prepared$guide,
        vp=grid::viewport(layout.pos.row=length(heights),layout.pos.col=c(1L,x$ncol),clip='on',name='shared_guide_cell'),name='shared_guide')
    grid::gTree(children=do.call(grid::gList,children),vp=grid::viewport(layout=lay),name='scientivis_composition')
}
render_composition <- function(composition) {
    x <- .cp_validate_composition(composition)
    .cp_with_composition_device({
        if (audit_composition(x)$status!='PASS') .cp_error('Composition specification not fully verified; rendering refused')
        .cp_composition_grob(x,.cp_composition_prepare(x))
    })
}
print.cp_composition <- function(x, ...) {
    grid::grid.newpage(); grid::grid.draw(render_composition(x)); invisible(x)
}
export_composition <- function(composition, filename, overwrite=FALSE) {
    x <- .cp_validate_composition(composition)
    if (!is.character(filename) || length(filename)!=1L || is.na(filename) || !nzchar(filename) ||
        grepl('%',filename,fixed=TRUE) || tolower(tools::file_ext(filename))!='pdf') .cp_error('Composition export requires a single PDF path')
    if (!identical(overwrite,TRUE) && !identical(overwrite,FALSE)) .cp_error('overwrite must be TRUE or FALSE')
    filename <- path.expand(filename)
    if (!dir.exists(dirname(filename)) || dir.exists(filename) || (file.exists(filename) && !overwrite)) .cp_error('Invalid or existing output path; explicit overwrite required')
    tmp <- tempfile('.scientivis-composition-',tmpdir=dirname(filename),fileext='.pdf')
    old <- grDevices::dev.cur(); device <- NULL
    on.exit({if (!is.null(device) && device %in% grDevices::dev.list()) grDevices::dev.off(device)
        if (old>1L && old %in% grDevices::dev.list()) grDevices::dev.set(old)
        unlink(tmp)},add=TRUE)
    grDevices::pdf(tmp,width=x$width,height=x$height); device <- grDevices::dev.cur()
    # Initialize the sole page before any grid metric calculation can initialize it.
    grid::grid.newpage()
    if (audit_composition(x)$status!='PASS') .cp_error('Composition specification not fully verified')
    prepared <- .cp_composition_prepare(x)
    if (!is.null(prepared$guide)) {
        w <- grid::convertWidth(grid::grobWidth(prepared$guide),'inches',valueOnly=TRUE)
        h <- grid::convertHeight(grid::grobHeight(prepared$guide),'inches',valueOnly=TRUE)
        if (!is.finite(w) || !is.finite(h) || w<=0 || h<=0 || w>x$width || h>x$legend_height) .cp_error('Shared guide exceeds reserved space; increase panel width or legend_height')
    }
    grid::grid.draw(.cp_composition_grob(x,prepared))
    grDevices::dev.off(device); device <- NULL
    if (!isTRUE(file.info(tmp)$size>0) || !isTRUE(file.copy(tmp,filename,overwrite=overwrite))) .cp_error('Composition export failed')
    invisible(list(file=normalizePath(filename,mustWork=TRUE),width=x$width,height=x$height,
        layout=x$layout,artifact_status='UNVERIFIED'))
}
