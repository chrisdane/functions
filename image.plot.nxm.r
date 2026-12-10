image.plot.nxm <- function(x, y, z, n=NULL, m=NULL, dry=F,
                           add_grid=F, proj=NULL, zoomfac=NULL,
                           individual_zlim=F,
                           horizontal=F, top_bottom=F, add_title=T,
                           xlab="xaxis", ylab="yaxis", zlab="Variable [unit]",
                           cex.axis=1.25, cex.lab=1, # cex.lab: of xlab and ylab
                           bgcol="white", NAcol="gray",
                           useRaster=NULL,
                           poly_border_col=NA,
                           contour_only=F, add_contour=T, contour_include_zero=T,
                           contour_posneg_soliddashed=T, contour_posneg_redblue=F,
                           contour_cols=NULL, contour_unique=F,
                           contour_smooth=F, contour_smooth_n_segment_thr=5, contour_smooth_spar=0.5,
                           contour_labcex=0.75, contour_drawlabels=T, contour_vfont=NULL, #c("sans serif", "bold"),
                           quiver_thr=NULL, quiver_const=F, quiver_nxfac=1, quiver_nyfac=1,
                           quiver_scale=0.05, quiver_angle=20, quiver_length=0.05,
                           quiver_col="black", quiver_lty=1, quiver_lwd=0.5,
                           quiver_legend=NULL,
                           line_col=NULL, line_lty=NULL, line_lwd=NULL, line_labels=NULL, line_legend_pos="my_maxempty", # `z` omitted (line-panel mode) only -- see its header note
                           plot_type="active", plotname="testplot",
                           #cm_bottom=2, cm_left=2.5, cm_top=1, cm_right=4,
                           cm_bottom=1.5, cm_left=2, cm_top=0.25, cm_right=3.75,
                           colorbar_width_cm=0.45, colorbar_dist_cm=0.2,
                           width_png=2000, height_png=1666, res=300,
                           contour_width=10*300, contour_height=6*300, # px @ `res`; per-column/per-row unit
                               # for a z-mode "png"/"pdf" device this function opens itself (n x m scaled,
                               # same formula as `cex_scale`'s own device-vs-grid reasoning above expects) --
                               # irrelevant for "active" (the caller already opened its own device)
                           mgp=c(1.35, 0.5, 0), tcl=-0.3, # applied via `par()` once the device is open/confirmed, whichever of the 3 `plot_type`s got there
                           axis.args=NULL,
                           znames_method="text", znames_pos="topleft", znames_cex=1.25,
                           legend.args=NULL, legend.line=3.5, legend.cex=1.25, # matches `cex.axis`'s own default -- 0.85 rendered the colorbar's zlab noticeably smaller than xlab/ylab
                           colorbar.cex=1.25,
                           family="sans", lwd=0.5, lwd.ticks=0.5,
                           verbose=F, ...) {

    # todo: posix dim

    if (verbose) message("\n*********** start image.plot.nxm() with `verbose`=T and `dry`=",
                         substr(dry, 1, 1), " **************")

    if (F) options(warn=2) # for debug

    # demo values
    if (missing(x) && missing(y) && missing(z)) {
        message("x,y,z not provided --> run demo ...")
        if (is.null(n)) n <- 3
        if (is.null(m)) m <- 2
        x <- y <- z <- vector("list", length=n*m)
        for (i in 1:(n*m)) {
            x[[i]] <- 1:20
            y[[i]] <- 1:20
            z[[i]] <- array(rnorm(length(x[[i]])*length(y[[i]])),
                            c(length(x[[i]]), length(y[[i]])))
            z[[i]][8:13,8:13] <- NA
        }
    }

    # `z` omitted (and not the demo case above): 1 *line* panel per entry of x/y instead of 1 image/contour
    # panel -- each x[[i]]/y[[i]] is either a plain vector (1 line in that panel) or itself a list of
    # vectors (several overlaid lines, e.g. model + several obs datasets). Styled via `line_col`/
    # `line_lty`/`line_lwd`/`line_labels`, each (if given) a list of length nz, 1 entry per panel, itself a
    # vector with 1 value per line in that panel (recycled if shorter). `names(x)` (or `znames_labels` via
    # `...`, same as z-mode) gives each panel's own title. Entirely handled by its own, separate branch
    # right after the n/m/layout setup below (see `line_mode`) -- none of this file's z/image/contour/
    # colorbar logic (everything past that branch) is reached in this mode.
    line_mode <- missing(z) && !missing(x) && !missing(y)

    # necessary input; in contrast to the demo case above
    if (!missing(x)) {
        if (missing(y)) stop("y is missing")
        if (!line_mode && missing(z)) stop("z is missing")
        if (length(x) == 0) stop("x is of length 0")
    }
    if (!missing(y)) {
        if (missing(x)) stop("x is missing")
        if (!line_mode && missing(z)) stop("z is missing")
        if (length(y) == 0) stop("y is of length 0")
    }
    if (!line_mode && !missing(z)) {
        if (missing(x)) stop("x is missing")
        if (missing(y)) stop("y is missing")
        if (length(z) == 0) stop("z is of length 0")
    }
    if (line_mode) {
        if (!is.list(x)) stop("line_mode (`z` omitted): x must be a list, 1 entry per panel")
        if (!is.list(y)) stop("line_mode (`z` omitted): y must be a list, 1 entry per panel")
        if (length(x) != length(y)) stop("line_mode (`z` omitted): x and y must have same length (1 per panel)")
        as_lines <- function(v) if (is.null(v) || is.list(v)) v else list(v) # normalize: NULL (empty panel)
            # stays NULL, a plain vector becomes its 1-line list, an already-list (several lines) is kept as is
        x <- lapply(x, as_lines); y <- lapply(y, as_lines)
        for (i in seq_along(x)) {
            if (is.null(x[[i]]) || is.null(y[[i]])) next
            if (length(x[[i]]) != length(y[[i]])) stop("line_mode (`z` omitted): panel ", i, " has a different number of x and y lines")
        }
    } else {
        if (!is.list(z)) z <- list(z)
        if (!is.list(x)) {
            xl <- vector("list", length=length(z))
            for (i in seq_along(z)) xl[[i]] <- x
            x <- xl; rm(xl)
        }
        if (!is.list(y)) {
            yl <- vector("list", length=length(z))
            for (i in seq_along(z)) yl[[i]] <- y
            y <- yl; rm(yl)
        }
        if (length(x) != length(z)) stop("x and z must have same length")
        if (length(y) != length(z)) stop("y and z must have same length")
    }

    # capture additional arguments (aka ellipsis, dots, ...)
    dot_list <- list(...) # todo: use base::chkDots(...)?
    ndots <- length(dot_list)
    dot_names <- names(dot_list)
    if (ndots > 0) {
        message("provided dots `...`:")
        for (i in 1:length(dot_list)) {
            message("*******************\ndots[[", i, "]]: ", dot_names[i])
            cat(capture.output(str(dot_list[[i]])), sep="\n")
        }
    }

    # get nrow and ncol: `grDevices::n2mfrow(nplots)`
    nz <- if (line_mode) length(x) else length(z)
    if (is.null(n) || is.null(m)) { # default
        if (is.null(n) && is.null(m)) {
            nm <- grDevices::n2mfrow(nz)
            # nz: nrow ncol
            # 1: 1 1
            # 2: 2 1
            # 3: 3 1
            # 4: 2 2
            # 5: 3 2
            # 6: 3 2
            # 7: 3 3
            # 8: 3 3
            if (nz == 8) nm <- c(4, 2)
            # 9: 3 3
            # 10: 4 3
            if (nz == 10) nm <- c(5, 2)
            n <- nm[1]; m <- nm[2]
            if (F && nz == 2) { # special case: should nrow,ncol = 2,1 (default) or 1,2?
                n <- 1; m <- 2
            }
        } else {
            if (is.null(n)) {
                n <- ceiling(nz/m)
                if (verbose) {
                    message("provided m = ", m, " cols x automatic n = ", n,
                            " rows = ", n*m)
                }
            } else if (is.null(m)) {
                m <- ceiling(nz/n)
                if (verbose) {
                    message("provided n = ", n, " rows x automatic m = ", m,
                            " cols = ", n*m)
                }
            }
        } # if n or m or both are missing
    } # if n or m are missing
    nplots <- n*m
    if (verbose) message("--> n x m = ", n, " rows x ", m, " cols = ", nplots, " plots (nz = ", nz, ")")
    if (nplots < nz) {
        stop("n*m = ", nplots, " < nz = ", nz, ". re-run with proper n (nrow) or/and m (ncol)")
    }

    # keep text readable independent of the n x m panel grid -- see the longer note where `par(cex=
    # cex_scale)` is applied (after `layout()`, below) for why this is scaled at all. `cex_scale` itself is
    # computed here, *before* building `layout_widths`/`layout_heights`, so `cm_left`/`cm_right`/`cm_top`/
    # `cm_bottom` (the fixed-cm margin band shared by every panel's tick labels *and* the 1 shared xlab/
    # ylab title) can be scaled right along with it -- otherwise that band stays sized for the *unscaled*
    # defaults while the tick labels/title drawn into it grow past cex_scale, and (R's `layout()` strictly
    # clipping each region to what it was allocated) the axis titles -- drawn further out than the tick
    # labels -- are the first to no longer fit at all, silently not appearing. Only when actively drawing
    # onto an existing, already-open device (`plot_type`="active", the normal case when called from
    # plot.r): a demo/standalone call that opens its own fixed-size device later already gets one sized
    # for its own n x m, needing no extra scaling.
    # investigated systematically (1,...,6 x 1,...,6) in ~/scripts/r/image.plot.nxm_test.r using `dry`=T:
    # device size alone (the `dev_scale` below, the only term before this change) tracks panel density
    # correctly *only* for a caller that resizes its device along with n x m (plot.r's explicit-n/m branch,
    # e.g. a depths-rows map grid) -- there, bigger n/m already means a bigger device, so `dev_scale` grows.
    # But plot.r's *other* branch (no explicit `m`, e.g. any plot without a depths/area row structure) opens
    # a *fixed*-size device and leaves image.plot.nxm()'s own internal `n2mfrow(nz)` to decide n x m freely
    # within it -- there `dev_scale` never moves (the device didn't grow), yet each panel still shrinks as
    # nz grows, so font/colorbar must grow with the n x m grid itself too, not just with the device. Also
    # clamped at both ends (`cex_scale_min`/`max` below) so neither a pathologically flat (1 x 6) nor a huge
    # (6 x 6 within a giant device) grid pushes font/colorbar size outside a still-reasonable-looking range.
    cex_scale_min <- 1; cex_scale_max <- 3
    cex_scale <- cex_scale_min
    # "active": the caller already opened its device, so this is simply its real size. "png"/"pdf": no
    # device exists yet at this point (opened further below, once this whole cex/cm/colorbar-width block is
    # done) -- but it's about to be opened at exactly this size (the same formula reused as-is there), so use
    # that instead of querying a literal device
    din <- if (identical(plot_type, "active")) {
        if (!is.null(grDevices::dev.list())) grDevices::dev.size("in")
    } else if (plot_type == "png" || plot_type == "pdf") {
        # line_mode's own real device (opened further below, same formula) has no `2*` width factor -- that
        # one is z-mode's own lon-lat-map aspect assumption, not relevant to a line/profile panel
        width_fac <- if (line_mode) 1 else 2
        c(width_fac*contour_height*m + 0.15*contour_width, contour_height*n + 0.15*contour_height)/res
    }
    if (!is.null(din)) {
        ref_in <- c(width_png, height_png)/res # this function's own single-image default size, what the cex/cm defaults were tuned for
        dev_scale <- sqrt(min(din[1]/ref_in[1], din[2]/ref_in[2])) # sqrt-dampened; device-size-driven growth
        grid_scale <- sqrt(max(n, m)) # sqrt-dampened; panel-density-driven growth, anchored at 1 x 1 = 1
        cex_scale <- min(cex_scale_max, max(cex_scale_min, dev_scale, grid_scale))
        # `grid_scale` above assumes the device grew to match panel density, true for plot.r's explicit-n/m
        # branch -- but a caller that opens a device sized for ~1 panel and leaves nz up to image.plot.nxm()'s
        # own internal `n2mfrow()` (e.g. plot.r's own >2-dataset anomaly plot) can end up with panels so much
        # smaller than the device-size-only case that `grid_scale` alone inflates mar/title text past what that
        # tiny panel can still hold, crashing `plot.new()` ("figure margins too large"). Cap `cex_scale` so the
        # worst-case per-panel margin (title row + 3 plain sides, in lines, converted to inches at the assumed
        # 12pt base font) never eats more than half of that panel's own (approximate, pre-cm-margin) height/width
        max_mar_lines <- 1.66 + 0.5 # title row (if drawn) + 1 plain side, the largest margin any panel gets
        line_in <- 12/72 # assumed base pointsize, same assumption `image.plot.nxm_test.r` uses
        panel_in <- min(din[1]/m, din[2]/n)
        fit_cap <- panel_in/2/(max_mar_lines*line_in)
        cex_scale <- min(cex_scale, max(cex_scale_min, fit_cap))
        cm_left <- cm_left*cex_scale; cm_right <- cm_right*cex_scale; cm_top <- cm_top*cex_scale; cm_bottom <- cm_bottom*cex_scale
        # colorbar width/gap are also fixed-cm, same reasoning as cm_left/right/top/bottom above -- without
        # this, the bar stayed pinned at its unscaled cm width while `cm_right` (the column it lives in)
        # grew around it, so on a big device the bar rendered as a thin sliver lost in now-oversized margins
        colorbar_width_cm <- colorbar_width_cm*cex_scale; colorbar_dist_cm <- colorbar_dist_cm*cex_scale
        # absolute floor/ceiling on the colorbar itself too -- `cex_scale`'s own clamp above already keeps
        # this close, but pins it explicitly so a future change to the `cex_scale` formula can't silently
        # make the bar unreadably thin or comically fat again
        colorbar_width_cm <- min(1.2, max(0.45, colorbar_width_cm))
    }

    ## construct layout mat based on n x m; nrow x ncol
    if (top_bottom) { # plot figures from top to bottom and left to right
	    layout_mat <- matrix(1:(n*m), nrow=n, ncol=m, byrow=F)
    } else { # plot figures from left to right and top to bottom
        layout_mat <- matrix(1:(n*m), nrow=n, ncol=m, byrow=T)
    }
    if (!contour_only) { # need colorbar
        if (!horizontal) { # vertical colorbar on the right

            # left region for axes in cm; columns for plots in relative units; right region for colorbar in cm
            layout_mat2 <- cbind(rep(0, times=n), # left axis row
                                 layout_mat,
                                 rep(n*m + 1, times=n)) # right legend column
            layout_widths <- c(lcm(cm_left), rep(1/m, times=m), lcm(cm_right))

            # upper region for title in cm; rows for plots in relative units; lower region for axes in cm
            layout_mat2 <- rbind(rep(0, times=m + 2), # title row
                                 layout_mat2,
                                 rep(0, times=m + 2)) # bottom axis row
            layout_heights <- c(lcm(cm_top), rep(1/n, times=n), lcm(cm_bottom))

        } else { # horizontal colorbar at the bottom
            stop("not yet")
        }

    } else if (contour_only) { # no colorbar needed

        # same as for !contour_only case but with thinner cm_right
        layout_mat2 <- cbind(rep(0, times=n), # left axis row
                             layout_mat,
                             rep(n*m + 1, times=n)) # right legend column
        layout_widths <- c(lcm(cm_left), rep(1/m, times=m), lcm(1)) # 1 cm instead of cm_right
        # upper region for title in cm; rows for plots in relative units; lower region for axes in cm
        layout_mat2 <- rbind(rep(0, times=m + 2), # title row
                             layout_mat2,
                             rep(0, times=m + 2)) # bottom axis row
        layout_heights <- c(lcm(cm_top), rep(1/n, times=n), lcm(cm_bottom))

    } # if contour_only or not
    if (verbose) {
        cat("layout_widths=")
        dput(layout_widths)
        cat("layout_heights=")
        dput(layout_heights)
        cat("layout_mat2=")
        print(layout_mat2)
    }

    # decide which axes are drawn to which subplot
    # n=nrow, m=ncol
    left_axis_inds <- bottom_axis_inds <- title_inds <- rep(F, times=nplots)
    for (i in seq_len(nplots)) {

        # order plots from top to bottom and then from left to right (default: False)
        if (top_bottom) {

            # titles in top row
            if (i == n*(m-1)+1) title_inds[i] <- T

            # left axes
            if (i <= n) {
                if (verbose) message("left axis top_bottom i=", i, " <= n (=", n, ")")
                left_axis_inds[i] <- T
            }

            # bottom axes
            if (i %% n == 0 # bottom row
                ) { # todo: or last column of (nrow-1)th row if n*m > nplots
                if (verbose) message("bottom axis top_bottom i=", i, " %% n (=", n, ") = ", i %% n, " == 0")
                bottom_axis_inds[i] <- T
            }

        # else order plots from left to right and then from top to bottom (default: True)
        } else if (!top_bottom) {

            # titles in top row
            if (i == m) title_inds[i] <- T

            # left axes
            if (verbose) message("i %% m = ", i, " %% ", m, " = ", i %% m)
            if (nplots == 1 || m == 1 ||
                (nplots > 1 && i %% m == 1)) {
                if (verbose) message("left axis !top_bottom i=", i, " %% m (=", m, ") = ", i %% m, " == 1")
                left_axis_inds[i] <- T
            }

            # bottom axes
            if (i >= (nplots - m + 1) || # last row
                #(nplots > nz && (i >= nplots - m))) { # or last column of (nrow-1)th row if nplots > nz
                (nplots > nz && (i >= nplots - (nplots - nz + m - 1)))) { # or (nrow-1)th row if nplots > nz
                if (verbose) message("bottom axis !top_bottom i=", i, " >= (n*m - m + 1) = (",
                                     n, "*", m, " - ", m, " + 1) = ", (nplots - m + 1))
                bottom_axis_inds[i] <- T
            }
        } # if top_bottom
    } # for i nplots

    # just return number of rows and columns
    return_list <- list()
    return_list$nrow <- n
    return_list$ncol <- m
    return_list$nplots <- nplots
    return_list$nz <- nz
    return_list$layout_mat <- layout_mat
    return_list$layout_mat2 <- layout_mat2
    return_list$layout_widths <- layout_widths
    return_list$layout_heights <- layout_heights
    return_list$top_bottom <- top_bottom
    return_list$left_axis_inds <- left_axis_inds
    return_list$bottom_axis_inds <- bottom_axis_inds
    return_list$title_inds <- title_inds
    # diagnostics for `dry`=T callers investigating the font/colorbar scaling (e.g. `image.plot.nxm_test.r`)
    # -- already computed above, just not returned before now
    return_list$cex_scale <- cex_scale
    return_list$cm_left <- cm_left; return_list$cm_right <- cm_right
    return_list$cm_top <- cm_top; return_list$cm_bottom <- cm_bottom
    return_list$colorbar_width_cm <- colorbar_width_cm
    return_list$colorbar_dist_cm <- colorbar_dist_cm
    if (dry) {
        return(return_list)
    } else {
        if (verbose) message("`dry`=F --> run function with `dry`=T do stop here and return nrow and ncol")
    }

    # line_mode (`z` omitted): entirely separate, self-contained drawing branch -- reuses only the generic
    # n x m layout geometry built above (`layout_mat2`/`layout_widths`/`layout_heights`/`cex_scale`/
    # `left_axis_inds`/`bottom_axis_inds`), then returns; none of the z/image/contour/colorbar code below
    # (the rest of this file) is reached in this mode
    if (line_mode) {
        # same 3 `plot_type`s and the same n x m device-sizing idea as z-mode's own open-device block further
        # below ("png"/"pdf": this function opens *and* sizes its own device, scaled to the actual n x m grid
        # -- the single source of truth for that sizing; "active": draw onto whatever device the caller
        # already has open, same size used for `cex_scale` above). No `2*` width factor here (that one's
        # z-mode's own lon-lat-map aspect assumption, not relevant to a line/profile panel)
        if (plot_type == "active") {
            if (is.null(grDevices::dev.list())) grDevices::dev.new(family=family)
        } else if (plot_type == "png" || plot_type == "pdf") {
            width <- contour_height*m + 0.15*contour_width
            height <- contour_height*n + 0.15*contour_height
            if (plot_type == "png") {
                grDevices::png(plotname, width=width, height=height, res=res, family=family)
            } else if (plot_type == "pdf") {
                grDevices::cairo_pdf(plotname, width=width/res, height=height/res, family=family)
            }
        } else {
            stop("`plot_type` must be \"active\", \"png\" or \"pdf\", got \"", plot_type, "\"")
        }
        par(mgp=mgp, tcl=tcl) # whichever of the 3 branches above got the device open/confirmed
        layout(layout_mat2, widths=layout_widths, heights=layout_heights)
        if (cex_scale != 1) par(cex=cex_scale)

        # NOTE: this used to also multiply every cex below by its own `legend_cex_scale <- 1/sqrt(max(1,
        # max(n, m)))` -- since `text()`/`axis(cex.axis=)`/`legend(cex=)` already implicitly multiply by the
        # active `par("cex")` (`cex_scale`, just set above), and `cex_scale` is itself commonly dominated by
        # `max(n, m)` via its own `grid_scale` term (see `cex_scale`'s computation above), that 2nd factor
        # very nearly canceled `cex_scale` back out for any grid where `grid_scale` dominates -- a dense n x m
        # grid's axis/tick/legend text stayed pinned near the small, single-panel baseline size regardless of
        # how much bigger the actual device/grid got, unlike z-mode just below (whose own `text()`/`axis()`/
        # `mtext()` calls rely on `cex_scale` alone, with no such 2nd factor, and so scale correctly). Removed;
        # `fit_legend_cex()` further below already independently shrinks a too-wide legend box to fit its
        # panel, which is the only genuine per-panel overflow case here.
        znames_labels <- if (any(dot_names == "znames_labels")) dot_list[["znames_labels"]] else names(x) # per-panel title

        # same as z-mode's own `par(mar=...)` just above its own per-panel loop: a title drawn *above* the
        # panel (not inside it, see below) needs extra top margin reserved for it, same place z-mode makes
        # that room for its own `znames_method`="text" (the default there too)
        par(mar=if (!is.null(znames_labels) && any(nzchar(znames_labels))) c(0.5, 0.5, 1.1, 0.5) else rep(0.5, times=4))

        # panel i's own line_col/line_lty/line_lwd/line_labels, recycled/defaulted to `nlines` (that panel's
        # own number of overlaid lines) -- `v[[i]]` on a NULL `v` (no override given) returns NULL, so this
        # also covers the "no override at all" case
        recycle_to <- function(v, nlines, default) if (is.null(v)) rep(default, nlines) else rep(v, length.out=nlines)

        # 1 shared xlim/ylim (hence 1 shared set of default tick marks, from the same `pretty()` call)
        # across every panel -- an unscaled, per-panel range would otherwise put a different-looking axis
        # on each panel, defeating the point of comparing them side by side; `xlim`/`ylim` in `...` still
        # override this, same convention as the rest of image.plot.nxm (e.g. z-mode's shared `zlim`)
        xr <- if (any(dot_names == "xlim")) dot_list[["xlim"]] else range(unlist(x), finite=T)
        yr <- if (any(dot_names == "ylim")) dot_list[["ylim"]] else range(unlist(y), finite=T) # e.g. a depth
            # profile (value on x, depth on y) wants `ylim=rev(range(...))` (shallow at top) -- the caller's
            # job to reverse, same as this file's own z-mode already does for `is_depth_y`

        for (i in seq_len(nplots)) {
            if (i > nz || is.null(x[[i]])) { # nothing to draw -- keep the layout slot empty
                graphics::plot.new()
                next
            }
            xi <- x[[i]]; yi <- y[[i]]
            nlines <- length(xi)
            coli <- recycle_to(line_col[[i]], nlines, "black")
            ltyi <- recycle_to(line_lty[[i]], nlines, 1)
            # scaled by `cex_scale` (same grid/device-density factor the text/legend sizes already use,
            # see its own note above) -- the base `lwd` values (e.g. this namelist's model=2/obs=1) were
            # tuned for a single, small panel; left unscaled, they render as near-invisible hairlines once
            # the device grows to fit a dense n x m grid
            lwdi <- recycle_to(line_lwd[[i]], nlines, 1)*cex_scale
            labi <- if (!is.null(line_labels)) recycle_to(line_labels[[i]], nlines, "") else NULL

            graphics::plot(0, type="n", xlim=xr, ylim=yr, axes=F, xlab=NA, ylab=NA)
            graphics::box(lwd=lwd*cex_scale)
            # tick labels and axis titles scale together: `axis()`'s `cex.axis=` is a *multiplier* on the
            # active `par("cex")` (`cex_scale`, already set above), landing at the same effective size
            # (cex.axis*cex_scale) as `mtext()`'s `cex=` below, which (per the z-mode note elsewhere in this
            # file) sets the rendered size directly and does *not* also multiply `par("cex")` -- hence its
            # own explicit `*cex_scale` -- without this, the tick numbers stayed at full, unscaled size while
            # the title shrank with the grid, visibly mismatched
            if (bottom_axis_inds[i]) {
                graphics::axis(1, cex.axis=cex.axis, lwd=0, lwd.ticks=lwd.ticks)
                graphics::mtext(xlab, side=1, line=1.5, cex=cex.axis*cex_scale)
            } else {
                graphics::axis(1, labels=F, lwd=0, lwd.ticks=lwd.ticks)
            }
            if (left_axis_inds[i]) {
                graphics::axis(2, cex.axis=cex.axis, lwd=0, lwd.ticks=lwd.ticks, las=2)
                # a km-scale depth axis ("0".."6") needs much less room than a m-scale one ("0".."6000") --
                # bring the title in closer accordingly instead of always reserving space for the wider case
                ylab_line <- if (grepl("\\[km\\]$", ylab)) 1.5 else 3
                graphics::mtext(ylab, side=2, line=ylab_line, cex=cex.axis*cex_scale)
            } else {
                graphics::axis(2, labels=F, lwd=0, lwd.ticks=lwd.ticks)
            }
            graphics::abline(h=0, col="gray", lwd=0.5)
            for (li in seq_len(nlines)) graphics::lines(xi[[li]], yi[[li]], col=coli[li], lty=ltyi[li], lwd=lwdi[li])
            has_znames <- !is.null(znames_labels) && i <= length(znames_labels) && nzchar(znames_labels[i])
            has_labi <- !is.null(labi) && any(nzchar(labi))
            # the dataset-list legend's position defaults to the panel's own largest empty area (based on
            # its actual line data), not a fixed corner -- same `my_maxempty()` already used as the default
            # for plot.r's other line-plot legends, so a short profile doesn't force the legend to sit over
            # a line just because that corner was hardcoded. `my_maxempty()` only returns 1 corner of the
            # widest empty rectangle it found, with no guarantee that rectangle is *tall* enough for a
            # multi-line legend box anchored there -- check that before trusting it (confirmed: it isn't,
            # always, e.g. a rectangle found near the very bottom of a depth profile), and fall back rather
            # than let the box run past the panel into the tick labels
            labi_cex0 <- cex.axis*0.8
            labi_pos <- if (identical(line_legend_pos, "my_maxempty") && has_labi) {
                tryCatch({
                    pos <- my_maxempty(xi, yi)
                    r <- graphics::legend(pos, legend=labi, col=coli, lty=ltyi, lwd=lwdi, bty="n", cex=labi_cex0, plot=F)$rect
                    usr <- graphics::par("usr")
                    # `pos$y` is the box's top edge (my_maxempty() already returns the right corner for
                    # either axis direction, see its own comment); the box's *other* edge extends toward
                    # larger y on a reversed axis (e.g. depth, shallow at the top: `usr[3] > usr[4]`) and
                    # toward smaller y otherwise -- same direction its corner-picking already assumes
                    other_edge <- if (usr[3] > usr[4]) pos$y + abs(r$h) else pos$y - abs(r$h)
                    if (min(pos$y, other_edge) < min(usr[3:4]) - 1e-6 || max(pos$y, other_edge) > max(usr[3:4]) + 1e-6) {
                        stop("chosen spot (y=", round(pos$y, 3), ", h=", round(abs(r$h), 3), ") runs past the panel's own range")
                    }
                    pos
                }, error=function(e) {
                    message("`my_maxempty()` position unusable (", conditionMessage(e), ") --> legend at \"topright\"")
                    "topright"
                })
            } else line_legend_pos
            fit_legend_cex <- function(cex0, width_budget, ...) {
                cex_fit <- cex0
                for (k in seq_len(5)) { # legend width is close to linear in cex -- solve for the needed
                    # ratio directly instead of a fixed per-step decay (e.g. *0.85), which needs many more
                    # steps to reach a much-too-wide starting point and, combined with any fixed cex floor,
                    # can stop shrinking long before the box actually fits
                    r <- tryCatch(do.call(graphics::legend, list(..., plot=F, cex=cex_fit))$rect, error=function(e) NULL)
                    if (is.null(r) || r$w <= width_budget || cex_fit <= 0.6) break
                    cex_fit <- max(0.6, cex_fit*width_budget/r$w*0.97) # 0.97: safety margin for the small remaining nonlinearity
                }
                cex_fit
            }
            panel_w <- diff(graphics::par("usr")[1:2])
            if (has_znames) {
                # above the panel, like z-mode's own default `znames_method`="text" (not a `legend()` box
                # sitting inside the plot, which is what this used to do and the dataset-list legend below
                # still does) -- same positioning formula, and the extra top margin for it is reserved once,
                # above, outside this per-panel loop
                lepos <- c(graphics::par("usr")[1], graphics::par("usr")[4] + graphics::strheight("."))
                graphics::text(lepos[1], lepos[2], xpd=T, labels=znames_labels[i], pos=4, cex=znames_cex)
            }
            if (has_labi) {
                cex_fit <- fit_legend_cex(labi_cex0, panel_w, x=labi_pos, legend=labi, col=coli, lty=ltyi, lwd=lwdi, bty="n")
                graphics::legend(labi_pos, legend=labi, col=coli, lty=ltyi, lwd=lwdi, bty="n", cex=cex_fit)
            }
        } # for i
        # same convention as z-mode's own device close further below: a caller that opened this device
        # itself (`plot_type`="active") keeps it open and closes it in its own time; `plot_type`="png"/"pdf"
        # (this function opened it, just above) closes (and, via `my_dev.off()` if available, crops/embeds) it
        if (plot_type != "active") {
            if (exists("my_dev.off", mode="function")) my_dev.off(plotname) else grDevices::dev.off()
        }
        return(invisible(NULL))
    } # if (line_mode)

    # further checks
    if (is.null(colorbar.cex)) colorbar.cex <- 1.25
    if (is.null(znames_method)) znames_method <- "text"
    if (is.null(znames_pos)) znames_pos <- "topleft"
    if (is.null(znames_cex)) znames_cex <- 1.25
    if (!is.null(znames_method)) {
        if (!any(znames_method == c("text", "legend"))) {
            stop("`znames_method` must be either \"text\" or \"legend\"")
        }
    }
    if (!is.null(zoomfac)) {
        if (!is.numeric(zoomfac)) stop("`zoomfac` must be numeric")
    }
    if (!is.null(proj)) {
        if (!is.character(proj)) stop("`proj` must be character")
        if (proj != "") if (!any(search() == "package:oce")) library(oce)
    } else {
        proj <- "" # default: rectangular plot without projection
    }
    if (is.null(legend.line)) legend.line <- 3.5

    # check additional objects if provided
    if (any(dot_names == "image_list")) {
        image_list <- dot_list$image_list
        if (!is.null(image_list)) {
            for (vi in seq_along(image_list)) {
                if (!is.na(image_list[vi])) {
                    for (i in seq_along(image_list[[vi]])) {
                        if (is.null(image_list[[vi]][[i]]$x)) stop("provided `image_list` but `image_list[[", vi, "]][[", i, "]]$x` is missing")
                        if (is.null(image_list[[vi]][[i]]$y)) stop("provided `image_list` but `image_list[[", vi, "]][[", i, "]]$y` is missing")
                        if (is.null(image_list[[vi]][[i]]$z)) stop("provided `image_list` but `image_list[[", vi, "]][[", i, "]]$z` is missing")
                    }
                }
            }
        }
    } else {
        image_list <- NULL
    }

    polygon_list <- NULL # default
    if (any(dot_names == "polygon_list")) {
        polygon_list <- dot_list$polygon_list
        if (!is.null(polygon_list)) {
            for (vi in seq_along(polygon_list)) {
                if (!is.na(polygon_list[vi])) {
                    for (i in seq_along(polygon_list[[vi]])) {
                        if (!is.na(polygon_list[[vi]][i])) {
                            if (is.null(polygon_list[[vi]][[i]]$x)) stop("provided `polygon_list` but `polygon_list[[", vi, "]][[", i, "]]$x` is missing")
                            if (is.null(polygon_list[[vi]][[i]]$y)) stop("provided `polygon_list` but `polygon_list[[", vi, "]][[", i, "]]$y` is missing")
                            if (is.null(polygon_list[[vi]][[i]]$z)) {
                                # case 1: show only outline of polygon --> no z needed
                                if (!is.null(polygon_list[[vi]][[i]]$col)) {
                                    polygon_list[[vi]][[i]]$border <- polygon_list[[vi]][[i]]$col
                                    polygon_list[[vi]][[i]]$col <- NULL
                                }
                                if (is.null(polygon_list[[vi]][[i]]$border)) polygon_list[[vi]][[i]]$border <- "black"
                                if (is.null(polygon_list[[vi]][[i]]$lty)) polygon_list[[vi]][[i]]$lty <- 1
                                if (is.null(polygon_list[[vi]][[i]]$lwd)) polygon_list[[vi]][[i]]$lwd <- 1
                            } else if (!is.null(polygon_list[[vi]][[i]]$z)) {
                                # case 2: color polygon --> z needed
                                if (is.null(polygon_list$levels)) stop("provided `polygon_list[[", vi, "]][[", i, "]]$z` but ",
                                                                       "`polygon_list[[", vi, "]][[", i, "]]$levels` is missing")
                            }
                        }
                    }
                }
            }
        }
    }

    contour_list <- NULL # default
    if (any(dot_names == "contour_list")) {
        contour_list <- dot_list$contour_list
        if (!is.null(contour_list)) {
            for (vi in seq_along(contour_list)) {
                if (!is.na(contour_list[vi])) {
                    for (i in seq_along(contour_list[[vi]])) {
                        if (is.null(contour_list[[vi]][[i]]$x)) stop("provided `contour_list` but `contour_list[[", vi, "]][[", i, "]]$x` is missing")
                        if (is.null(contour_list[[vi]][[i]]$y)) stop("provided `contour_list` but `contour_list[[", vi, "]][[", i, "]]$y` is missing")
                        if (is.null(contour_list[[vi]][[i]]$z)) stop("provided `contour_list` but `contour_list[[", vi, "]][[", i, "]]$z` is missing")
                        if (is.null(contour_list[[vi]][[i]]$levels)) stop("provided `contour_list` but `contour_list[[", vi, "]][[", i, "]]levels` is missing")
                        if (is.null(contour_list[[vi]][[i]]$col)) contour_list[[vi]][[i]]$col <- "black"
                        if (is.null(contour_list[[vi]][[i]]$lty)) contour_list[[vi]][[i]]$lty <- 1
                        if (is.null(contour_list[[vi]][[i]]$lwd)) contour_list[[vi]][[i]]$lwd <- 1
                        if (is.null(contour_list[[vi]][[i]]$contour_posneg_soliddashed)) contour_list[[vi]][[i]]$contour_posneg_soliddashed <- contour_posneg_soliddashed
                        if (is.null(contour_list[[vi]][[i]]$contour_posneg_redblue)) contour_list[[vi]][[i]]$contour_posneg_redblue <- contour_posneg_redblue
                        if (is.null(contour_list[[vi]][[i]]$contour_unique)) contour_list[[vi]][[i]]$contour_unique <- contour_unique
                        if (is.null(contour_list[[vi]][[i]]$contour_drawlabels)) contour_list[[vi]][[i]]$contour_drawlabels <- contour_drawlabels
                        if (is.null(contour_list[[vi]][[i]]$contour_smooth)) contour_list[[vi]][[i]]$contour_smooth <- contour_smooth
                        if (is.null(contour_list[[vi]][[i]]$contour_smooth_n_segment_thr)) contour_list[[vi]][[i]]$contour_smooth_n_segment_thr <- contour_smooth_n_segment_thr
                        if (is.null(contour_list[[vi]][[i]]$contour_smooth_spar)) contour_list[[vi]][[i]]$contour_smooth_spar <- contour_smooth_spar
                        if (is.null(contour_list[[vi]][[i]]$contour_smooth)) {
                            if (is.na(contour_list[[vi]][[i]]$contour_smooth_n_segment_thr) &&
                                is.na(contour_list[[vi]][[i]]$contour_smooth_spar)) {
                                stop("`is.null(contour_list[[", vi, "]][[", i, "]]$contour_smooth` = T but both ",
                                     "`contour_list[[", vi, "]][[", i, "]]$contour_smooth_n_segment_thr` and ",
                                     "`contour_list[[", vi, "]][[", i, "]]$contour_smooth_spar` are NA.")
                            }
                        }
                    }
                }
            }
        }
    }

    quiver_list <- NULL # default
    if (any(dot_names == "quiver_list")) {
        quiver_list <- dot_list$quiver_list
        if (!is.null(quiver_list)) {
            for (vi in seq_along(quiver_list)) {
                if (!is.na(quiver_list[vi])) {
                    for (i in seq_along(quiver_list[[vi]])) {
                        if (!is.na(quiver_list[[vi]][i])) {
                            if (is.null(quiver_list[[vi]][[i]]$u)) stop("provided `quiver_list` but `quiver_list[[", vi, "]][[", i, "]]$u` is missing")
                            if (is.null(quiver_list[[vi]][[i]]$v)) stop("provided `quiver_list` but `quiver_list[[", vi, "]][[", i, "]]$v` is missing")
                            if (is.null(quiver_list[[vi]][[i]]$quiver_const)) quiver_list[[vi]][[i]]$quiver_const <- quiver_const
                            if (is.null(quiver_list[[vi]][[i]]$quiver_thr)) quiver_list[[vi]][[i]]$quiver_thr <- quiver_thr
                            if (is.null(quiver_list[[vi]][[i]]$quiver_nxfac)) quiver_list[[vi]][[i]]$quiver_nxfac <- quiver_nxfac
                            if (is.null(quiver_list[[vi]][[i]]$quiver_nyfac)) quiver_list[[vi]][[i]]$quiver_nyfac <- quiver_nyfac
                            if (is.null(quiver_list[[vi]][[i]]$quiver_scale)) quiver_list[[vi]][[i]]$quiver_scale <- quiver_scale
                            if (is.null(quiver_list[[vi]][[i]]$quiver_angle)) quiver_list[[vi]][[i]]$quiver_angle <- quiver_angle
                            if (is.null(quiver_list[[vi]][[i]]$quiver_length)) quiver_list[[vi]][[i]]$quiver_length <- quiver_length
                            if (is.null(quiver_list[[vi]][[i]]$quiver_col)) quiver_list[[vi]][[i]]$quiver_col <- quiver_col
                            if (is.null(quiver_list[[vi]][[i]]$quiver_lty)) quiver_list[[vi]][[i]]$quiver_lty <- quiver_lty
                            if (is.null(quiver_list[[vi]][[i]]$quiver_lwd)) quiver_list[[vi]][[i]]$quiver_lwd <- quiver_lwd
                            if (is.null(quiver_list[[vi]][[i]]$quiver_legend)) quiver_list[[vi]][[i]]$quiver_legend <- quiver_legend
                            if (!is.null(quiver_list[[vi]][[i]]$quiver_legend)) {
                                if (!is.list(quiver_list[[vi]][[i]]$quiver_legend)) {
                                    stop("quiver_list[[", vi, "]][[", i, "]]$quiver_legend must be either NULL or list")
                                }
                                if (is.null(quiver_list[[vi]][[i]]$quiver_legend$x)) quiver_list[[vi]][[i]]$quiver_legend$x <- "x_at[1]"
                                if (is.null(quiver_list[[vi]][[i]]$quiver_legend$x)) quiver_list[[vi]][[i]]$quiver_legend$x <- "y_at[1]"
                                if (is.null(quiver_list[[vi]][[i]]$quiver_legend$xvalue)) {
                                    stop("provide numeric `quiver_list[[", vi, "]][[", i, "]]$quiver_legend$xvalue`")
                                }
                                if (is.null(quiver_list[[vi]][[i]]$quiver_legend$yvalue)) {
                                    quiver_list[[vi]][[i]]$quiver_legend$yvalue <- 0 # horizontal legend quiver
                                }
                                if (quiver_list[[vi]][[i]]$quiver_legend$xvalue == 0 &&
                                    quiver_list[[vi]][[i]]$quiver_legend$xvalue == 0) {
                                    stop("one of `quiver_list[[", vi, "]][[", i, "]]$quiver_legend$xvalue` and `yvalue` must be 0")
                                }
                                if (is.null(quiver_list[[vi]][[i]]$quiver_legend$label)) {
                                    quiver_list[[vi]][[i]]$quiver_legend$label <- "unit"
                                }
                            }
                        }
                    }
                }
            }
        }
    }

    if (any(dot_names == "addland_list")) {
        addland_list <- dot_list$addland_list
        if (!is.null(addland_list)) {
            if (length(addland_list) != length(z)) {
                stop("provided addland_list is of length ", length(addland_list), " but nz = ", nz)
            }
            for (i in seq_along(addland_list)) {
                if (!is.na(addland_list[i])) {
                    if (!is.null(addland_list[[i]]$data)) {
                        if (is.character(addland_list[[i]]$data)) {
                            if (!any(addland_list[[i]]$data == c("world", "world2", "worldHires", "world2Hires"))) {
                                stop("provided `addland_list[[", i, "]]$data` must be ",
                                     "\"world\"/\"worldHires\" (for lons -180,...,180) or \"world2\"/\"world2Hires\" (for lons 0,...,360)")
                            }
                            if (!any(search() == "package:maps")) library(maps)
                            if (any(addland_list[[i]]$data == c("worldHires", "world2Hires"))) {
                                if (!any(search() == "package:mapdata")) library(mapdata)
                            }
                            addland_list[[i]]$type <- "map"
                        } else {
                            if (length(addland_list[[i]]$data) == 4 &&
                                all(names(addland_list[[i]]$data) == c("x0", "y0", "x1", "y1"))) {
                                # add checks
                                addland_list[[i]]$type <- "segments"
                            } else {
                                stop("`addland_list[[", i, "]]$data` -structure not implemented yet")
                            }
                        }
                    } else {
                        stop("provided `addland_list[[", i, "]]$data` is null")
                    }
                }
            }
        }
    } else {
        addland_list <- NULL
    }

    if (any(dot_names == "point_list")) {
        point_list <- dot_list$point_list
        if (!is.null(point_list)) {
            if (length(point_list) != length(z)) {
                stop("provided point_list is of length ", length(point_list), " but nz = ", nz)
            }
        }
    } else {
        point_list <- vector("list", length=nz)
    }

    if (any(dot_names == "line_list")) {
        line_list <- dot_list$line_list
        if (!is.null(line_list)) {
            if (length(line_list) != length(z)) {
                stop("provided line_list is of length ", length(line_list), " but nz = ", nz)
            }
        }
    } else {
        line_list <- vector("list", length=nz)
    }

    if (any(dot_names == "segment_list")) {
        segment_list <- dot_list$segment_list
        if (!is.null(segment_list)) {
            if (length(segment_list) != length(z)) {
                stop("provided segment_list is of length ", length(segment_list), " but nz = ", nz)
            }
            for (i in seq_along(segment_list)) {
                if (!is.na(segment_list[i])) {
                    if (is.null(segment_list[[i]]$x0)) stop("provided `segment_list[[", i, "]]$x0` is missing")
                    if (is.null(segment_list[[i]]$y0)) stop("provided `segment_list[[", i, "]]$y0` is missing")
                    if (is.null(segment_list[[i]]$x1)) stop("provided `segment_list[[", i, "]]$x1` is missing")
                    if (is.null(segment_list[[i]]$y1)) stop("provided `segment_list[[", i, "]]$y1` is missing")
                }
            }
        }
    } else {
        segment_list <- NULL
    }

    if (any(dot_names == "text_list")) {
        text_list <- dot_list$text_list
        if (!is.null(text_list)) {
            if (length(text_list) != length(z)) {
                stop("provided text_list is of length ", length(text_list), " but nz = ", nz)
            }
            for (i in seq_along(text_list)) {
                if (!is.na(text_list[i])) {
                    if (is.null(text_list[[i]]$x)) stop("provided `text_list[[", i, "]]$x` is missing")
                    if (is.null(text_list[[i]]$y)) stop("provided `text_list[[", i, "]]$y` is missing")
                    if (is.null(text_list[[i]]$labels)) stop("provided `text_list[[", i, "]]$labels` is missing")
                    if (is.null(text_list[[i]]$col)) text_list[[i]]$col <- "black"
                }
            }
        }
    } else {
        text_list <- vector("list", length=nz)
    }

    cmd_list <- NULL # default
    if (any(dot_names == "cmd_list")) {
        cmd_list <- dot_list$cmd_list
        if (!is.null(cmd_list)) {
            for (vi in seq_along(cmd_list)) {
                if (!is.na(cmd_list[vi])) {
                    for (i in seq_along(cmd_list[[vi]])) {
                        if (!is.na(cmd_list[[vi]][[i]])) {
                            if (typeof(cmd_list[[vi]][[i]]) != "character") {
                                stop("provided `cmd_list[[", vi, "]][[", i, "]]` = ", dput(cmd_list[[vi]][[i]]),
                                     "\nmust be of type character")
                            }
                        }
                    }
                }
            }
        }
    }

    if (any(dot_names == "subplot_list")) {
        subplot_list <- dot_list$subplot_list
        if (!is.null(subplot_list)) {
            stop("todo")
        }
    } else {
        subplot_list <- NULL
    }

    # get all function arguments
    #all_args <- c(as.list(environment()), list(...)) # all arguments _defined by the function_
    provided_args <- as.list(match.call(expand.dots=T)) # all _provided_ args by user with dot args having no name
    #provided_args <- as.list(match.call(expand.dots=F)) # all _provided_ args by user with dot args having name "..."[[1]]

    # checks
    if (any(names(provided_args) == "contour_only")) { # if contour_only was provided by user
        if (!is.logical(contour_only)) stop("provided `contour_only` must be T or F")
        if (contour_only) { # user wants contour_only
            if (any(names(provided_args) == "add_contour")) {
                if (!is.logical(add_contour)) stop("privided `add_contour` must be T or F")
                if (add_contour) { # user wants add_contour
                    message("user provided both `contour_only` and `add_contour` as true.",
                            " set `add_contour` to false and continue ...")
                    add_contour <- F
                }
            } else { # user did not provide add_contour
                if (add_contour) { # default of function
                    message("user provided `contour_only` as true but `add_contour` is also true (default).",
                            " assume that the non-default user choice is more impportant and set ",
                            "`add_contour` to false and continue ...")
                    add_contour <- F
                }
            }
        } else { # user does not want contour_only
            # nothing to do
        }
    } else { # user did not provide contour_only
        # here, contour_only=F (default)
    }

    # levels and colors
    if (individual_zlim) {
        if (!contour_only) {
            message("if `individual_zlim`=T, `contour_only` must be T. set `contour_only` from F to T ...")
            contour_only <- T
        }
    } else if (!individual_zlim) { # one zlim and breaks for all data
        if (any(dot_names == "ip")) {
            ip <- dot_list$ip
        } else {
            if (!any(dot_names == "zlim")) zlim <- range(z, na.rm=T)
            message("`ip` argument not provided. try to run `image.plot.pre(zlim)` ...")
            source("~/scripts/r/functions/image.plot.pre.r")
            ip <- image.plot.pre(zlim)
        }
        zlim <- ip$zlim
        cols <- ip$cols
        breaks <- ip$levels
        nlevels <- ip$nlevels
        axis.at <- ip$axis.at
        axis.at.ind <- ip$axis.at.ind
        axis.labels <- ip$axis.labels

        return_list$zlim <- zlim
        return_list$breaks <- breaks
        return_list$cols <- cols
        return_list$nlevels <- nlevels
        return_list$axis.at <- axis.at
        return_list$axis.labels <- axis.labels
    }
    if (add_contour || contour_only) {
        if (is.null(contour_cols)) contour_cols <- "black" # default
    }

    # set `useRaster`
    # if a data matrix shall be plotted using graphics::image, the `useRaster` argument
    # decides how the pixels are drawn and what kind of graphic file is returned:
    # 1) useRaster=T --> raster graphic
    # 2) useRaster=F --> vector graphic
    # - if a raster graphic is wanted, it should be saved as png (or other raster formats) and
    #   useRaster should be true. the latter only works of the x and y coords of the data matrix
    #   are regular, decided via function `check_irregular()` below
    # - if a vector graphic is wanted, it should be saved as pdf (or other vector formats) and
    #   useRaster should be false. however, objects drawn to a vector graphic with graphics::image
    #   can be very large, since every pixel is rendered as a single vector-object in the pdf viewer.
    #   this can yield a very large and unusable pdf file
    #   --> it can be useful to set useRaster explicitly to false, although a vector graphic is wanted.
    #   the resulting file is a vector graphic (e.g. axes, font, etc.) but all objects drawn with
    #   graphics::image are not.

    # from ?image:
    # useRaster: logical; if ‘TRUE’ a bitmap raster is used to plot the image
    #           instead of polygons. The grid must be regular in that case,
    #           otherwise an error is raised.  For the behaviour when this is
    #           not specified, see ‘Details’.
    # Images for large ‘z’ on a regular grid are rendered more
    # efficiently with ‘useRaster = TRUE’ and can prevent rare
    # anti-aliasing artifacts, but may not be supported by all graphics
    # devices.
    # The graphics files in PDF and PostScript can be much smaller under
    # this option.
    # If ‘useRaster’ is not specified, raster images are used when the
    # ‘getOption("preferRaster")’ is true, the grid is regular and
    # either ‘dev.capabilities("rasterImage")$rasterImage’ is ‘"yes"’ or
    # it is ‘"non-missing"’ and there are no missing values.

    check_irregular <- function(x, y) { # defined inside graphics::image.default
        # todo: does not work for POSIX x,y objects
        # as.vector: drop dim attribute (e.g. ncdf4 1d arrays), otherwise all.equal is never TRUE
        dx <- as.vector(diff(x))
        dy <- as.vector(diff(y))
        # all.equal(target, current, ...) returns
        #   TRUE            if d <= tolereance with
        #                       tolerance <- sqrt(.Machine$double.eps)
        #                       d <- (sum(abs(target - current))/length(target))
        #   a character     otherwise, giving the mean relative difference,
        #                   e.g. "Mean relative difference: 0.2"; or other
        #                   information like "Numeric: lengths (18, 1) differ"
        #                   if the lengths of target and current differ
        # isTRUE(x) returns
        #   TRUE if is.logical(x) && length(x) == 1L && !is.na(x) && x
        (length(dx) && !isTRUE(all.equal(dx, rep(dx[1], length(dx))))) ||
        (length(dy) && !isTRUE(all.equal(dy, rep(dy[1], length(dy)))))
    } # check_irregular
    my_check_irregular <- function(vals) { # 1-axis version of graphics::image.default:::check_irregular
        dvals <- as.vector(diff(vals)) # drop dim attribute, see check_irregular
        (length(dvals) && !isTRUE(all.equal(dvals, rep(dvals[1], length(dvals)))))
    } # my_check_irregular

    is_pdf <- plot_type == "pdf" || # if pdf is wanted
              (plot_type == "active" && (!is.null(dev.list()) && all(names(dev.cur()) == "pdf"))) # or current open device is pdf
    if (is.null(useRaster)) {
        useRaster <- T # default: faster plotting and better quality of graphics::image()-calls if raster graphic
        if (is_pdf) useRaster <- F # graphics::image()-call yields vector graphic
    } else {
        if (!is.logical(useRaster)) stop("provided `useRaster` muse be logical")
        if (is_pdf && useRaster) {
            warning("a vector graphic is wanted (pdf) but `useRaster`=T --> graphics::image()-calls will not yield vector graphic.\n",
                    "do not provide the `useRaster` argument or set it to false if the graphics::image()-call shall return a vector object.")
        }
    }

    # if useRaster=T, the x and y coords of the data matrix must be regular
    # --> if provided x and y are not regular, make new regular x and y for the plot
    if (!useRaster) {
        if (verbose) message("`useRaster` = F. continue wout potential interpolation ...")
    } else if (useRaster) {
        if (!contour_only) {
            if (verbose) {
                message("`useRaster`=T --> check if x,y are regular for graphics::image(..., useRaster=T) usage ...")
                message("x:")
                cat(capture.output(str(x)), sep="\n")
                message("y:")
                cat(capture.output(str(y)), sep="\n")
            }
            if (any(dot_names == "interp_x_fac")) {
                interp_x_fac <- dot_list$interp_x_fac
                if (!is.null(interp_x_fac)) {
                    if (length(interp_x_fac) != length(z)) {
                        stop("provided interp_x_fac is of length ", length(interp_x_fac), " but nz = ", nz)
                    }
                    for (i in seq_along(interp_x_fac)) {
                        if (!is.na(interp_x_fac[i])) {
                            if (!is.numeric(interp_x_fac[i])) stop("provided `interp_x_fac[", i, "]` must be numeric")
                        }
                    }
                }
            } else { # if interp_x_fac given
                interp_x_fac <- rep(1, times=nz) # do not increase length of x_interp
            }
            if (any(dot_names == "interp_y_fac")) {
                interp_y_fac <- dot_list$interp_y_fac
                if (!is.null(interp_y_fac)) {
                    if (length(interp_y_fac) != length(z)) {
                        stop("provided interp_y_fac is of length ", length(interp_y_fac), " but nz = ", nz)
                    }
                    for (i in seq_along(interp_y_fac)) {
                        if (!is.na(interp_y_fac[i])) {
                            if (!is.numeric(interp_y_fac[i])) stop("provided `interp_y_fac[", i, "]` must be numeric")
                        }
                    }
                }
            } else {# if interp_y_fac given
                interp_y_fac <- rep(1, times=nz) # do not increase length of y_interp
            }
            for (i in seq_along(z)) {
                interpx <- interpy <- F # default: interpolation not needed
                x2 <- x[[i]]; y2 <- y[[i]] # will be overwritten if necessary
                if (my_check_irregular(x[[i]])) {
                    if (verbose) message("  -> setting ", i, ": x[[i]] is irregular -> interp x to interp_x_fac[", i, "] = ",
                                         interp_x_fac[i], " * length(x[[", i, "]]) = ", length(x[[i]]), " = ", interp_x_fac[i]*length(x[[i]]), " vals ...")
                    x2 <- seq(min(x[[i]], na.rm=T), max(x[[i]], na.rm=T), length.out=interp_x_fac[i]*length(x[[i]]))
                    if (my_check_irregular(x2)) stop("this should not happen")
                    interpx <- T
                }
                if (my_check_irregular(y[[i]])) {
                    if (verbose) message("  -> setting ", i, ": y[[i]] is irregular -> interp y to interp_y_fac[", i, "] = ",
                                         interp_y_fac[i], " * length(y[[", i, "]]) = ", length(y[[i]]), " = ", interp_y_fac[i]*length(y[[i]]), " vals ...")
                    y2 <- seq(min(y[[i]], na.rm=T), max(y[[i]], na.rm=T), length.out=interp_y_fac[i]*length(y[[i]]))
                    if (my_check_irregular(y2)) stop("this should not happen")
                    interpy <- T
                }
                if (interpx || interpy) {
                    if (verbose) message("run `fields::interp.surface.grid` ...")
                    if (!any(search() == "package:fields")) library(fields)
                    z2 <- fields::interp.surface.grid(obj=list(x=x[[i]], y=y[[i]], z=z[[i]]),
                                                      grid.list=list(x=x2, y=y2))$z
                    z[[i]] <- z2
                }
                if (interpx) x[[i]] <- x2
                if (interpy) y[[i]] <- y2
            } # for i
        } # if !contour_only

        if (!is.null(image_list)) {
            if (verbose) message("`useRaster`=T --> check provided `image_list` if x,y are regular for graphics::image(..., useRaster=T) usage ...")
            for (vi in seq_along(image_list)) {
                if (!is.na(image_list[vi])) {
                    if (!is.na(image_list[[vi]][i])) {
                        for (i in seq_along(image_list[[vi]])) {
                            if (check_irregular(image_list[[vi]][[i]]$x, image_list[[vi]][[i]]$y)) {
                                image_list[[vi]][[i]]$x <- seq(min(image_list[[vi]][[i]]$x, na.rm=T),
                                                               max(image_list[[vi]][[i]]$x, na.rm=T),
                                                               length.out=length(image_list[[vi]][[i]]$x))
                                image_list[[vi]][[i]]$y <- seq(min(image_list[[vi]][[i]]$y, na.rm=T),
                                                               max(image_list[[vi]][[i]]$y, na.rm=T),
                                                               length.out=length(image_list[[vi]][[i]]$y))
                            }
                        }
                    }
                }
            }
        } # if !is.null(image_list)

        # todo: other matrix objects to check?
    } # if useRaster

    if (verbose) {
        message("x:")
        cat(capture.output(str(x)), sep="\n")
        message("y:")
        cat(capture.output(str(y)), sep="\n")
    }

    # unique x and y axes of same length for base::plot()
    # (not projected)
    xrange <- range(x, na.rm=T)
    if (any(grepl("posix", class(x[[1]]), ignore.case=T))) xrange <- as.POSIXct(xrange, origin="1970-1-1", tz="UTC")
    if (verbose) { cat("xrange = "); dput(xrange) }
    yrange <- range(y, na.rm=T)
    if (any(grepl("posix", class(y[[1]]), ignore.case=T))) yrange <- as.POSIXct(yrange, origin="1970-1-1", tz="UTC")
    if (verbose) { cat("yrange = "); dput(yrange) }
    l <- max(c(sapply(x, length), sapply(y, length)))
    x_plot <- seq(xrange[1], xrange[2], length.out=l)
    y_plot <- seq(yrange[1], yrange[2], length.out=l)

    # project coords if wanted
    if (F) { # test
        proj <- "+proj=ortho +lat_0=30 +lon_0=-45" # orthographic
        proj <- "+proj=stere +lat_0=90 +lat_ts=90"
        message("test proj = \"", proj, "\" ...")
    }
    if (proj != "") {
        # check if provided proj is valid
        # oce::mapPlot() -> oce::lonlat2map() -> oce::oceProject() -> sf::sf_project()
        xy <- expand.grid(lon=x_plot, lat=y_plot, KEEP.OUT.ATTRS=F)
        capture.output({ # error-check from oce::oceProject()
            xy_proj <- try(unname(oce::oceProject(xy=xy, proj=proj, debug=0)), silent=T)
        })
        if (inherits(xy_proj, "try-error")) {
            warning("provided `proj` = \"", proj,
                    "\" not valid for sf::sf_project(). continue with `proj <- \"\"` ...")
            proj <- ""
        } else { # projection success
            colnames(xy_proj) <- c("lon", "lat")
            xy_proj <- as.data.frame(xy_proj)
            # update xrange yrange to projected coords
            xrange_proj <- range(xy_proj$lon, na.rm=T)
            yrange_proj <- range(xy_proj$lat, na.rm=T)
            if (verbose) {
                cat("xrange_proj = "); dput(xrange_proj)
                cat("yrange_proj = "); dput(yrange_proj)
            }
        }
    } # if !is.null(proj)
    # from here: `proj` is character "" (default rectangular plot) or != "" (some projection)

    # apply zoom factor
    if (!is.null(zoomfac)) {
        if (verbose) message("apply `zoomfac` = ", zoomfac, " ...")
        # from https://github.com/cbarbu/R-package-zoom
        # find new xrange/yrange wrt zoomfac as in zoom:::multipancPoint()
        xrange <- (1 - 1/zoomfac)*mean(xrange) + 1/zoomfac*xrange
        yrange <- (1 - 1/zoomfac)*mean(yrange) + 1/zoomfac*yrange
        if (verbose) {
            message("--> new xrange = ", paste(xrange, collapse=", "), "\n",
                    "--> new yrange = ", paste(yrange, collapse=", "))
        }
        if (proj != "") {
            xrange_proj <- (1 - 1/zoomfac)*mean(xrange_proj) + 1/zoomfac*xrange_proj
            yrange_proj <- (1 - 1/zoomfac)*mean(yrange_proj) + 1/zoomfac*yrange_proj
            if (verbose) {
                message("--> new xrange_proj = ", paste(xrange_proj, collapse=", "), "\n",
                        "--> new yrange_proj = ", paste(yrange_proj, collapse=", "))
            }
        }
    } # if zoomfac

    # from here, xrange and yrange (and xrange_proj and yrange_proj if proj =! "") are finished

    # update unique x and y axes for base::plot wrt zoomfac
    # (not projected)
    x_plot <- seq(xrange[1], xrange[2], length.out=l)
    y_plot <- seq(yrange[1], yrange[2], length.out=l)
    if (verbose) {
        cat("x_plot = ")
        cat(capture.output(str(x_plot)), sep="\n")
        cat("y_plot = ")
        cat(capture.output(str(y_plot)), sep="\n")
    }

    # apply user provided xlim ylim
    xlim <- xrange # default
    if (any(dot_names == "xlim")) {
        xlim <- dot_list[["xlim"]]
        if (verbose) { cat("provided xlim = "); dput(xlim) }
    }
    ylim <- yrange # default
    if (any(dot_names == "ylim")) {
        ylim <- dot_list[["ylim"]]
        if (verbose) { cat("provided ylim = "); dput(ylim) }
    }
    if (F && proj != "") { # not needed for oce::mapPlot(); see below
        xy_lim <- expand.grid(lon=xlim, lat=ylim, KEEP.OUT.ATTRS=F)
        xy_lim_proj <- oce::oceProject(xy=xy_lim, proj=proj, debug=0)
        colnames(xy_lim_proj) <- c("lon", "lat")
        xy_lim_proj <- as.data.frame(xy_lim_proj)
        xlim_proj <- range(xy_lim_proj$lon, na.rm=T)
        ylim_proj <- range(xy_lim_proj$lat, na.rm=T)
        if (verbose) {
            cat("xlim_proj = "); dput(xlim_proj)
            cat("ylim_proj = "); dput(ylim_proj)
        }
    }

    # find tick values of unique x and y axes
	# (not projected)
    if (!any(dot_names == "x_at")) {
        x_at <- pretty(x_plot, n=10)
        if (verbose) { cat("automatic x_at step 1 = "); dput(x_at) }
	    x_at <- x_at[x_at >= min(x_plot) & x_at <= max(x_plot)]
        if (verbose) { cat("automatic x_at step 2 = "); dput(x_at) }
    } else if (any(dot_names == "x_at")) {
        x_at <- dot_list[["x_at"]]
    }
    if (!any(dot_names == "y_at") ||
        (any(dot_names == "y_at") && is.null(dot_list[["y_at"]]))) {
        y_at <- pretty(y_plot, n=10)
        if (verbose) { cat("automatic y_at step 1 = "); dput(y_at) }
        y_at <- y_at[y_at >= min(y_plot) & y_at <= max(y_plot)]
        if (verbose) { cat("automatic y_at step 2 = "); dput(y_at) }
    } else if (any(dot_names == "y_at")) {
        y_at <- dot_list[["y_at"]]
    }

    if (!any(dot_names == "x_labels")) {
        x_labels <- base::format(x_at, trim=T)
        if (verbose) { cat("automatic x_labels = "); dput(x_labels) }
    } else if (any(dot_names == "x_labels")) {
        x_labels <- dot_list[["x_labels"]]
    }

    if (!any(dot_names == "y_labels")) {
        y_labels <- base::format(y_at, trim=T)
        if (verbose) { cat("automatic y_labels = "); dput(y_labels) }
    } else if (any(dot_names == "y_labels")) {
        y_labels <- dot_list[["y_labels"]]
    }

    if (any(dot_names == "znames_labels")) {
        znames_labels <- dot_list[["znames_labels"]]
    } else { # if not provided: default: a) 1, b) 2, ...
        znames_labels <- names(z)
        if (is.null(znames_labels)) {
            znames_labels <- rep("", times=n*m)
            for (i in seq_len(n*m)) {
                znames_labels <- paste0(letters[i], ") ", 1:(n*m))
            }
        }
    }


    ## Open new or use already open plot device
    if (verbose) message("plot_type = ", plot_type)
    if (plot_type == "active") {
        if (is.null(dev.list())) dev.new(family=family) # open new interactive device if none is open; else use the already-open one
    } else if (plot_type == "png" || plot_type == "pdf") {
        # n x m scaled the same way `cex_scale` above already assumes a caller-opened "active" device would
        # be: each panel a lon-lat-map-shaped (~2:1) `contour_height` unit tall/`2*contour_height` wide, plus
        # a fixed chrome overhead (left y-axis label, bottom x-axis label, the 1 shared colorbar) that does
        # NOT grow with the grid -- without it, a small grid (e.g. 3 cols x 6 rows) comes out far narrower
        # than its panels need, since the per-panel budget alone isn't enough to also fit that chrome
        width <- 2*contour_height*m + 0.15*contour_width
        height <- contour_height*n + 0.15*contour_height
        if (plot_type == "png") {
            grDevices::png(plotname, width=width, height=height, res=res, family=family)
        } else if (plot_type == "pdf") {
            grDevices::cairo_pdf(plotname, width=width/res, height=height/res, family=family)
        }
    } else {
        stop("`plot_type` must be \"active\", \"png\" or \"pdf\", got \"", plot_type, "\"")
    }
    par(mgp=mgp, tcl=tcl) # whichever of the 3 branches above got the device open/confirmed
    cur_dev_type <- names(dev.cur())
    if (verbose) message("type of active device: ", cur_dev_type)

    if (verbose) message("run layout() ...")
    layout(layout_mat2, widths=layout_widths, heights=layout_heights)
    #layout.show(n=max(layout_mat2))

    # `layout()` itself just reset `par("cex")` (confirmed: it auto-shrinks it based on the number of
    # panels, e.g. cex=3 becomes cex=0.83 for a 2x2 layout) -- `cex_scale` was already computed above (see
    # the note there), before `layout_widths`/`layout_heights` were built; reapply it now that `layout()`
    # has overwritten `par("cex")` with its own guess.
    if (cex_scale != 1) par(cex=cex_scale)

    par(mar=rep(0.5, times=4)) # distance between sub-figures [rows]
	if (znames_method == "text" && is.character(znames_pos) && grepl("top", znames_pos)) { # increase vertical distance between sub figures
        par(mar=c(0.5, 0.5, 1.66, 0.5))
    }
    if (verbose) {
        cat("fig=")
        dput(par("fig"))
        cat("fin=")
        dput(par("fin"))
        cat("oma=")
        dput(par("oma"))
        cat("omi=")
        dput(par("omi"))
        cat("mar=")
        dput(par("mar"))
        cat("mai=")
        dput(par("mai"))
        cat("usr=")
        dput(par("usr"))
        cat("plt=")
        dput(par("plt"))
        cat("pty=")
        dput(par("pty"))
    }

    # for every plot
	for (i in seq_len(nplots)) {

        if (verbose) message("\n**************************************\n",
                             "subplot ", i, "/", nplots, " (nz = ", nz, ") ...")

        # Open i-th subplot device, also if there is nothing to draw
        if (proj == "") { # default
            # usage of helper-`x_plot` more flexible than just using combination of `xlim` and `x=0`
            base::plot(x_plot, y_plot, type="n",
                       xlim=xlim, ylim=ylim,
                       axes=F, xlab=NA, ylab=NA,
                       xaxs="i", yaxs="i")

        } else if (proj != "") {

            if (F) { # test
                proj <- "+proj=ortho +lat_0=30 +lon_0=-45 +R=3000000" # radius in m
                proj <- "+proj=ortho +lat_0=30 +lon_0=-45 +a=6371000 +b=6371000 +units=m +no_defs"
                proj <- "+proj=ortho +lat_0=30 +lon_0=-45 +a=3371000 +units=m +no_defs"
                if (F) xy_proj <- expand.grid(lon=d$lon[[i]], lat=d$lat[[i]], KEEP.OUT.ATTRS=F)
                if (F) {
                    xy_proj <- oce::lonlat2map(xy_proj$lon, xy_proj$lat, projection=proj, debug=1)
                    oceProj <- oce::oceProject(xy=xy_proj, proj=proj, debug=1)
                } else { # check within oce::oceProject() in map.R:
                    longlatProj <- sf::st_crs("+proj=longlat")$proj4string
                    capture.output({
                        XY <- try(unname(sf::sf_project(longlatProj, proj,
                            xy_proj, keep = TRUE)), silent = TRUE)
                    })
                }
            } # test

            # how the provided projection is checked:
            oce::mapPlot(longitude=xy_proj$lon, latitude=xy_proj$lat,
                         projection=proj,
                         grid=F, type="n",
                         longitudelim=xlim, #c(-95, -5),
                         latitudelim=ylim, #c(20, 90),
                         #xlim=xlim_proj, #xrange_proj, # when xlim and/or ylim are provided,
                         #ylim=ylim_proj, #yrange_proj, # longitudelim and latitudelim will be ignored
                         axes=F, drawBox=F,
                         debug=1) # 0 1

        } # if proj == "" or not

        # it's possible that there are less data to plot than nrow*ncols (e.g. length(x) = 5, ncol=2, nrow=3)
        # --> do not plot anything if (length(x) == nplots - 1 && i == nplots)
        #if (length(x) == nplots - 1 && i == nplots) {
        if (i > nz || (i <= nz && is.null(z[[i]]))) {
            # nothing to do
            if (verbose) {
                #message("length(x) = ", length(x), " == nplots - 1 = ", nplots - 1,
                #        " && i == nplots = ", nplots, " --> nothing to draw")
                if (i <= nz && is.null(z[[i]])) {
                    message("z[[", i, "]] is null --> nothind to draw")
                } else {
                    message("i = ", i, " > nz = ", nz, " --> nothing to draw")
                }
            }

        } else { # if length(x) != nplots - 1 && i != nplots --> add data to subplot

            nx <- length(x[[i]]); ny <- length(y[[i]])

            if (!contour_only) {

                # add NA values
                if (T && any(is.na(z[[i]]))) {
                    if (proj == "") {
                        if (F) { # old
                            if (verbose) message("`z[[", i, "]]` has missing values (NA) --> add missing values ",
                                                 "to subplot with color `NAcol`=", NAcol, " using graphics::image() with `useRaster`=",
                                                 useRaster, " ...")
                            graphics::image(x[[i]], y[[i]], array(1, c(nx, ny)),
                                            add=T, col=NAcol,
                                            axes=F, xlab="n", ylab="n",
                                            useRaster=useRaster)
                        } else { # new
                            usr <- par("usr")
                            rect(usr[1], usr[3], usr[2], usr[4], col=NAcol, border=NA)
                        }
                    } # else if proj != "" --> NA are handled by `oce::mapImage(missingColor=NAcol, ...)`
                } # if any NA

                # add actual data
                if (individual_zlim) {
                    stop("combination `contour_only`=F and `individual_zlim`=T not implemented yet")
                }
                if (proj == "") {
                    if (verbose) message("`contour_only`=F --> add data to subplot using graphics::image() with `useRaster`=",
                                         useRaster, " ...")
                    graphics::image(x[[i]], y[[i]], z[[i]],
                                    add=T, col=cols, breaks=breaks,
                                    axes=F, xlab="n", ylab="n",
                                    useRaster=useRaster)
                } else if (proj != "") {
                    if (verbose) message("`contour_only`=F --> add data to subplot using oce::mapImage() ...")
                    oce::mapImage(x[[i]], y[[i]], z[[i]],
                                  breaks=breaks, col=cols,
                                  #filledContour=T, gridder="interp", # "binMean2D" "interp"
                                  missingColor=NAcol,
                                  debug=1) # 0 1
                }
            } # if !contour_only

            # add contour to subplot
            if (contour_only || add_contour) {

                if (verbose) {
                    if (contour_only) message("`contour_only`", appendLF=F)
                    if (add_contour) message("`add_contour`", appendLF=F)
                    message("=T --> add data to subplot using graphics::contour() ...")
                }

                if (contour_only) {

                    if (T && any(is.na(z[[i]]))) { # add NA; todo: wtf?
                        if (verbose) message("`z[[", i, "]]` has missing values (NA) --> add missing values ",
                                             "to subplot with color `NAcol`=", NAcol, " using graphics::image() with `useRaster`=",
                                             useRaster, " ...")
                        graphics::image(x[[i]], y[[i]], is.na(z[[i]]),
                                        add=T, col=NAcol,
                                        breaks=c(1, 2), # the 2 is just some placeholder value > 1
                                        axes=F, xlab="n", ylab="n",
                                        useRaster=useRaster)
                    } # if any NA

                    if (individual_zlim) {
                        axis.at <- pretty(range(z[[i]], na.rm=T), n=10) # overwrites global axis.at
                        message("`contour_only`=T and `individual_zlim`=T --> use individual contour levels. axis.at =")
                        dput(axis.at)
                    }

                } # if contour_only

                # get contour levels
                if (contour_only) {
                    contour_levels <- breaks
                } else {
                    contour_levels <- axis.at
                }

                # distinguish between positive and negative contours
                if (contour_posneg_soliddashed || contour_posneg_redblue) {
                    if (verbose) {
                        if (contour_posneg_soliddashed) {
                            message("`contour_posneg_soliddashed`=T --> use solid lines for pos and dashed lines for neg values ...")
                        } else if (contour_posneg_redblue) {
                            message("`contour_posneg_redblue`=T --> use red lines for pos and blue lines for neg values ...")
                        }
                    }
                    if (any(axis.at < 0)) { # add negative values
                        tmp <- contour_levels[contour_levels < 0]
                        if (contour_posneg_soliddashed) {
                            graphics::contour(x[[i]], y[[i]], z[[i]],
                                              add=T,
                                              levels=tmp, col=contour_cols,
                                              labcex=contour_labcex, drawlabels=contour_drawlabels, vfont=contour_vfont,
                                              lty=2, axes=F, xlab="n", lwd=lwd)
                        } else if (contour_posneg_redblue) {
                            graphics::contour(x[[i]], y[[i]], z[[i]],
                                              add=T, levels=tmp,
                                              labcex=contour_labcex, drawlabels=contour_drawlabels, vfont=contour_vfont,
                                              lty=1, col="blue", axes=F, xlab="n", lwd=lwd)
                        }
                    } # if any neg values
                    if (any(axis.at >= 0)) { # add positive values
                        tmp <- contour_levels[contour_levels >= 0]
                        if (!contour_include_zero) {
                            if (any(tmp == 0)) {
                                if (verbose) message("`contour_include_zero`=F --> do not add zero contour line to subplot")
                                tmp <- tmp[-which(tmp == 0)]
                            }
                        }
                        if (contour_posneg_soliddashed) {
                            graphics::contour(x[[i]], y[[i]], z[[i]],
                                              add=T,
                                              levels=tmp, col=contour_cols,
                                              labcex=contour_labcex, drawlabels=contour_drawlabels, vfont=contour_vfont,
                                              lty=1, axes=F, xlab="n", lwd=lwd)
                        } else if (contour_posneg_redblue) {
                            graphics::contour(x[[i]], y[[i]], z[[i]],
                                              add=T, levels=tmp,
                                              labcex=contour_labcex, drawlabels=contour_drawlabels, vfont=contour_vfont,
                                              lty=1, col="red", axes=F, xlab="n", lwd=lwd)
                        }
                    } # if any pos values

                # default: do not distinguish between positive and negative contours
                } else if (!contour_posneg_soliddashed && !contour_posneg_redblue) {
                    message("both `contour_distinguish_posneg` and `contour_distinguish_redblue` are false",
                            " --> use mono-colored and solid lines for both pos and neg values ...")
                    tmp <- contour_levels
                    if (!contour_include_zero) {
                        if (any(tmp == 0)) {
                            if (verbose) message("`contour_include_zero`=F --> do not add zero contour line to subplot")
                            tmp <- tmp[-which(tmp == 0)]
                        }
                    }
                    graphics::contour(x[[i]], y[[i]], z[[i]],
                                      add=T,
                                      levels=tmp, col=contour_cols,
                                      labcex=contour_labcex, drawlabels=contour_drawlabels, vfont=contour_vfont,
                                      axes=F, xlab="n", lwd=lwd)
                } # if distinguish between positive and negative contours or not

            } # if contour_only or add_contour

            # add additional data as image if available
            if (!is.null(image_list)) {
                if (verbose) message("add provided `image_list` to subplot using graphics::image() ...")
                if (!is.na(image_list[vi])) {
                    if (!is.na(image_list[[vi]][i])) {
                        if (proj == "") {
                            if (length(image_list[[vi]][[i]]$levels) == 1) { # special case: only 1 level
                                graphics::image(image_list[[vi]][[i]]$x, image_list[[vi]][[i]]$y, image_list[[vi]][[i]]$z,
                                                col=image_list[[vi]][[i]]$cols,
                                                add=T, useRaster=useRaster)
                            } else {
                                graphics::image(image_list[[vi]][[i]]$x, image_list[[vi]][[i]]$y, image_list[[vi]][[i]]$z,
                                                col=image_list[[vi]][[i]]$cols, breaks=image_list[[vi]][[i]]$levels,
                                                add=T, useRaster=useRaster)
                            }
                        } else if (proj != "") {
                            if (length(image_list[[vi]][[i]]$levels) == 1) { # special case: only 1 level
                                oce::mapImage(image_list[[vi]][[i]]$x, image_list[[vi]][[i]]$y, image_list[[vi]][[i]]$z,
                                              col=image_list[[vi]][[i]]$cols,
                                              #filledContour=T, gridder="interp", # "binMean2D" "interp"
                                              missingColor=NA, # NA: skip drawing
                                              debug=1) # 0 1
                            } else {
                                oce::mapImage(image_list[[vi]][[i]]$x, image_list[[vi]][[i]]$y, image_list[[vi]][[i]]$z,
                                              breaks=image_list[[vi]][[i]]$levels, col=image_list[[vi]][[i]]$cols,
                                              missingColor=NA,
                                              debug=1) # 0 1
                            }
                        }
                    }
                }
            } # if (!is.null(image_list))

            # add additional data as polygons if available
            if (!is.null(polygon_list)) {
                if (verbose) message("add provided `poly_list` to subplot using graphics::polygon() ...")
                for (vi in seq_along(polygon_list)) {
                    if (!is.na(polygon_list[vi])) {
                        if (!is.na(polygon_list[[vi]][i])) {
                            polyx <- polygon_list[[vi]][[i]]$x
                            polyy <- polygon_list[[vi]][[i]]$y
                            if (proj != "") {
                                #polyx <-
                                #polyy <-
                                stop("todo")
                            }
                            if (is.null(polygon_list[[vi]][[i]]$z)) {
                                # case 1: show only outline of polygon --> no z needed
                                graphics::polygon(polyx, polyy,
                                                  col=polygon_list[[vi]][[i]]$col, border=polygon_list[[vi]][[i]]$border,
                                                  lty=polygon_list[[vi]][[i]]$lty, lwd=polygon_list[[vi]][[i]]$lwd)
                            } else {
                                # case 2: color polygon --> z needed
                                poly_col_vec <- base::findInterval(polygon_list$z[[i]], polygon_list$levels, all.inside=F)
                                if (cur_dev_type == "pdf" && !is.na(poly_border_col)) {
                                    graphics::polygon(polyx, polyy,
                                                      col=cols[poly_col_vec], border=cols[poly_col_vec])
                                } else {
                                    graphics::polygon(polyx, polyy,
                                                      col=cols[poly_col_vec], border=poly_border_col)
                                }
                            }
                        }
                    }
                }
            } # if (!is.null(polygon_list))

            # add additional data as contours if available
            if (!is.null(contour_list)) {
                # set max number of segments per contour (default 250000)
                #options("max.contour.segments"=300000)
                for (vi in seq_along(contour_list)) {
                    if (!is.na(contour_list[vi])) {
                        if (!is.na(contour_list[[vi]][i])) {
                            if (verbose) {
                                message("add provided `contour_list[[", vi, "]][[", i, "]]` to subplot using graphics::contour() ...\n",
                                        "contour_list[[vi]][[i]]$levels = ", paste(contour_list[[vi]][[i]]$levels, collapse=", ")
                                        #, "\noptions(\"max.contour.segments\") = ", options("max.contour.segments")
                                        )
                            }

                            if (contour_list[[vi]][[i]]$contour_posneg_soliddashed ||
                                contour_list[[vi]][[i]]$contour_posneg_redblue) { # distinguish between positive and negative contours
                                if (contour_list[[vi]][[i]]$contour_posneg_soliddashed) {
                                    if (verbose) message("`contour_list[[vi]][[i]]$contour_posneg_soliddashed`=T --> use solid ",
                                                         "lines for pos and dashed lines for neg values ...")
                                } else if (contour_list[[vi]][[i]]$contour_posneg_redblue) {
                                    if (verbose) message("`contour_list[[vi]][[i]]$contour_posneg_redblue`=T --> use red lines ",
                                                         "for pos and blue lines for neg values ...")
                                }
                                contour_loop <- 1:2
                            } else { # do not distinguish between positive and negative contours
                                if (verbose) message("`contour_list[[vi]][[i]]$contour_posneg_soliddashed` and ",
                                                     "`contour_list[[vi]][[i]]$contour_posneg_redblue` = F --> ",
                                                     "do not distinguish between positve/negative contours.")
                                contour_loop <- 1
                            }
                            for (contour_loopi in contour_loop) { # loop for plus and minus or all contour levels
                                contour_levels <- contour_list[[vi]][[i]]$levels
                                if (length(contour_loop) == 2 && contour_loopi == 1) { # negative levels
                                    if (!any(contour_levels < 0)) next
                                    contour_levels <- contour_levels[which(contour_levels < 0)]
                                    if (contour_list[[vi]][[i]]$contour_posneg_soliddashed) {
                                        col <- "black"; lty <- 2; contour_lwd <- 1
                                    } else if (contour_list[[vi]][[i]]$contour_posneg_redblue) {
                                        col <- "blue"; lty <- 1; contour_lwd <- 1
                                    }
                                } else if (length(contour_loop) == 2 && contour_loopi == 2) { # positive levels
                                    if (!any(contour_levels >= 0)) next
                                    contour_levels <- contour_levels[which(contour_levels >= 0)]
                                    if (contour_list[[vi]][[i]]$contour_posneg_soliddashed) {
                                        col <- "black"; lty <- 1; contour_lwd <- 1
                                    } else if (contour_list[[vi]][[i]]$contour_posneg_redblue) {
                                        col <- "red"; lty <- 1; contour_lwd <- 1
                                    }
                                } else if (length(contour_loop) == 1) { # do not distinguish between posive/negative contour levels
                                    col <- contour_list[[vi]][[i]]$col
                                    lty <- contour_list[[vi]][[i]]$lty
                                    contour_lwd <- contour_list[[vi]][[i]]$lwd
                                } else {
                                    stop("this case is not defined")
                                }

                                if (!contour_include_zero && any(contour_levels == 0)) {
                                    if (verbose) message("`contour_include_zero`=F --> exclude zero contour line")
                                    contour_levels <- contour_levels[which(contour_levels == 0)]
                                }

                                # draw original or smooth contours
                                if (!contour_list[[vi]][[i]]$contour_smooth) {
                                    if (proj == "") {
                                        graphics::contour(x=contour_list[[vi]][[i]]$x, y=contour_list[[vi]][[i]]$y,
                                                          z=contour_list[[vi]][[i]]$z,
                                                          add=T, levels=contour_levels,
                                                          labcex=contour_labcex,
                                                          drawlabels=contour_list[[vi]][[i]]$contour_drawlabels,
                                                          vfont=contour_vfont,
                                                          col=col, lty=lty, lwd=contour_lwd,
                                                          axes=F, xlab="n")
                                    } else if (proj != "") {
                                        oce::mapContour(longitude=contour_list[[vi]][[i]]$x, latitude=contour_list[[vi]][[i]]$y,
                                                        z=contour_list[[vi]][[i]]$z,
                                                        levels=contour_levels,
                                                        labcex=contour_labcex,
                                                        drawlabels=contour_list[[vi]][[i]]$contour_drawlabels,
                                                        col=col, lty=lty, lwd=contour_lwd,
                                                        debug=1)
                                    }
                                } else if (contour_list[[vi]][[i]]$contour_smooth) {
                                    if (verbose) {
                                        message("`contour_list[[vi]][[i]]$contour_smooth`=T")
                                        if (!is.na(contour_list[[vi]][[i]]$contour_smooth_n_segment_thr)) {
                                            message("--> only plot contour segments of length > ",
                                                    "`contour_list[[vi]][[i]]$contour_smooth_n_segment_thr` = ",
                                                    contour_list[[vi]][[i]]$contour_smooth_n_segment_thr)
                                        }
                                        if (!is.na(contour_list[[vi]][[i]]$contour_smooth_spar)) {
                                            message("--> smooth contour segments via stats::smooth.spline(..., spar) with ",
                                                    "argument `spar` (in (0,1]; the higher the number the stronger the smoothing) from ",
                                                    "`contour_list[[vi]][[i]]$contour_smooth_spar` = ",
                                                    paste(contour_list[[vi]][[i]]$contour_smooth_spar, collapse=", "))
                                        }
                                    }
                                    # check if smooth_spar was provided for each contour level or just one value for all contour levels
                                    if (!is.na(contour_list[[vi]][[i]]$contour_smooth_spar)) {
                                        if (length(contour_list[[vi]][[i]]$contour_smooth_spar) != length(contour_levels)) {
                                            message("smooth parameter `contour_list[[vi]][[i]]$contour_smooth_spar` = ",
                                                    paste(contour_list[[vi]][[i]]$contour_smooth_spar, collapse=", "),
                                                    " is of different length (n=", length(contour_list[[vi]][[i]]$contour_smooth_spar),
                                                    ") than the contour levels ",
                                                    "to add to subplot (n=", length(contour_levels), ")")
                                            contour_list[[vi]][[i]]$contour_smooth_spar_save <- contour_list[[vi]][[i]]$contour_smooth_spar
                                            if (length(contour_list[[vi]][[i]]$contour_smooth_spar) == 1) {
                                                message("--> length(contour_list[[vi]][[i]]$contour_smooth_spar) = 1 --> repeat smoothing parameter ",
                                                        length(contour_levels), " times ...")
                                                contour_list[[vi]][[i]]$contour_smooth_spar <- rep(contour_list[[vi]][[i]]$contour_smooth_spar,
                                                                                                   t=length(contour_levels))
                                            } else {
                                                stop("dont know how to proceed")
                                            }
                                        } # if given contour_smooth_spar and contour_levels are of different length
                                    }
                                    for (j in seq_along(contour_levels)) {
                                        cl <- grDevices::contourLines(x=contour_list[[vi]][[i]]$x, y=contour_list[[vi]][[i]]$y,
                                                                      z=contour_list[[vi]][[i]]$z,
                                                                      levels=contour_levels[j])
                                        if (length(cl) >= 1) {
                                            for (k in seq_along(cl)) {
                                                if (!is.na(contour_list[[vi]][[i]]$contour_smooth_n_segment_thr)) {
                                                    if (length(cl[[k]]$x) < contour_list[[vi]][[i]]$contour_smooth_n_segment_thr) {
                                                        if (F) message("segment k=", k, "/", length(cl), " of contour j=", j, "/",
                                                                       length(contour_levels), " (=", contour_levels[j],
                                                                       ") is of length ", length(cl[[k]]$x))
                                                        next # segment of contour level j
                                                    }
                                                }
                                                if (!is.na(contour_list[[vi]][[i]]$contour_smooth_spar)) {
                                                    cl_x <- stats::smooth.spline(x=seq_along(cl[[k]]$x), y=cl[[k]]$x,
                                                                                 spar=contour_list[[vi]][[i]]$contour_smooth_spar[j])
                                                    cl_y <- stats::smooth.spline(x=seq_along(cl[[k]]$y), y=cl[[k]]$y,
                                                                                 spar=contour_list[[vi]][[i]]$contour_smooth_spar[j])
                                                    lines(cl_x$y, cl_y$y, col=col, lty=lty, lwd=contour_lwd)
                                                } else {
                                                    lines(cl[[k]]$x, cl[[k]]$y, col=col, lty=lty, lwd=contour_lwd)
                                                }
                                            }
                                        }
                                    } # for j contour lines
                                    if (!is.na(contour_list[[vi]][[i]]$contour_smooth_spar)) { # restore user value
                                        contour_list[[vi]][[i]]$contour_smooth_spar <- contour_list[[vi]][[i]]$contour_smooth_spar_save
                                    }
                                } # if contour_list[[vi]][[i]]$contour_smooth or not
                            } # for contour_loopi
                        } else { # if !is.na(contour_list[[vi]][i])
                            if (verbose) message("`contour_list[[", vi, "]][", i, "]` is NA. skip")
                        }
                    } else { # if !is.na(contour_list$z[vi])
                        if (verbose) message("`contour_list[", vi, "]` is NA. skip")
                    }
                } # for vi in seq_along(contour_list)
            } # if (!is.null(contour_list))

            # add additional data as quivers if available
            if (!is.null(quiver_list)) {
                for (vi in seq_along(quiver_list)) {
                    if (!is.na(quiver_list[vi])) {
                        if (!is.na(quiver_list[[vi]][i])) {
                            if (verbose) {
                                message("add provided `quiver_list[[", vi, "]][[", i, "]]` to subplot using graphics::arrows() ...")
                            }
                            umat <- quiver_list[[vi]][[i]]$u
                            vmat <- quiver_list[[vi]][[i]]$v
                            xmat <- array(quiver_list[[vi]][[i]]$x, dim=dim(umat))
                            ymat <- t(array(quiver_list[[vi]][[i]]$y, dim=rev(dim(umat))))
                            quiver_inds <- array(F, dim=dim(umat))
                            if (verbose) {
                                message("quiver_nxfac = ", quiver_list[[vi]][[i]]$quiver_nxfac, ", ",
                                        "quiver_nyfac = ", quiver_list[[vi]][[i]]$quiver_nyfac, " --> draw ",
                                        quiver_list[[vi]][[i]]$quiver_nxfac*100, " and ",
                                        quiver_list[[vi]][[i]]$quiver_nyfac*100,
                                        " % of all possible quivers in x- and y-direction")
                            }
                            # first try: get rough dx, dy -> dx and dy not necessarily constant
                            quiver_inds_x <- seq(1, dim(umat)[1], length.out=quiver_list[[vi]][[i]]$quiver_nxfac*dim(umat)[1])
                            quiver_inds_y <- seq(1, dim(umat)[2], length.out=quiver_list[[vi]][[i]]$quiver_nyfac*dim(umat)[2])
                            # second try: use constant dx, dy
                            quiver_inds_x <- seq(1, dim(umat)[1], by=trunc(mean(diff(quiver_inds_x))))
                            quiver_inds_y <- seq(1, dim(umat)[2], by=trunc(mean(diff(quiver_inds_y))))
                            if (verbose) {
                                message("quiver_inds_x (n=", length(quiver_inds_x), "): ",
                                        paste(head(quiver_inds_x), collapse=","),
                                        ",...,", paste(tail(quiver_inds_x), collapse=","), "\n",
                                        "quiver_inds_y (n=", length(quiver_inds_y), "): ",
                                        paste(head(quiver_inds_y), collapse=","),
                                        ",...,", paste(tail(quiver_inds_y), collapse=","))
                            }
                            quiver_inds[quiver_inds_x,quiver_inds_y] <- T
                            if (!is.null(quiver_list[[vi]][[i]]$quiver_thr)) {
                                hvelmat <- sqrt(umat^2 + vmat^2)
                                quiver_thr_inds <- hvelmat >= quiver_list[[vi]][[i]]$quiver_thr
                                if (verbose) {
                                    message("quiver_thr = ", quiver_list[[vi]][[i]]$quiver_thr,
                                            " --> draw quivers >= ", quiver_list[[vi]][[i]]$quiver_thr,
                                            " (", length(which(quiver_thr_inds)), "/", prod(dim(umat)),
                                            " locations)")
                                }
                                if (length(which(quiver_thr_inds)) == 0) {
                                    if (verbose) message("--> continue without threshold ...")
                                    quiver_thr_inds <- array(T, dim=dim(umat))
                                }
                                quiver_plot_inds <- quiver_inds & quiver_thr_inds
                            } else {
                                if (verbose) message("quiver_thr is not set --> do not apply any threshold for quivers")
                                quiver_plot_inds <- quiver_inds
                            }
                            if (quiver_list[[vi]][[i]]$quiver_const) {
                                if (verbose) message("quiver_const = T --> draw quivers of constant length")
                                # this does not work; arrows are not of equal length:
                                if (is.null(quiver_list[[vi]][[i]]$quiver_thr)) hvelmat <- sqrt(umat^2 + vmat^2)
                                umat <- umat/hvelmat
                                vmat <- vmat/hvelmat
                            } else {
                                if (verbose) message("quiver_const = F --> length of quivers represents velocity magnitude")
                            }
                            # apply NA locations
                            if (any(is.na(umat))) quiver_plot_inds[is.na(umat)] <- F
                            # scale
                            if (verbose) message("quiver_scale = ", quiver_list[[vi]][[i]]$quiver_scale, " with respect to velocity")
                            umat <- quiver_list[[vi]][[i]]$quiver_scale*umat
                            vmat <- quiver_list[[vi]][[i]]$quiver_scale*vmat
                            # `pracma::quiver(x, y, u, v, scale=0.05, angle=10, length=0.1)` calls
                            # `graphics::arrows(x0=x, y0=y, x1=x + scale * u, y1=y + scale * v, angle, length , ...)`
                            # length = length of the edges of the arrow head (in inches); default: 0.25
                            # angle: angle from the shaft of the arrow to the edge of the arrow head; default: 30
                            graphics::arrows(x0=xmat[quiver_plot_inds],
                                             y0=ymat[quiver_plot_inds],
                                             x1=xmat[quiver_plot_inds] + umat[quiver_plot_inds],
                                             y1=ymat[quiver_plot_inds] + vmat[quiver_plot_inds],
                                             length=quiver_list[[vi]][[i]]$quiver_length,
                                             angle=quiver_list[[vi]][[i]]$quiver_angle,
                                             col=quiver_list[[vi]][[i]]$quiver_col,
                                             lty=quiver_list[[vi]][[i]]$quiver_lty,
                                             lwd=quiver_list[[vi]][[i]]$quiver_lwd)
                            # add quiver legend
                            if (!is.null(quiver_list[[vi]][[i]]$quiver_legend)) {
                                if (verbose) message("quiver_legend is not null --> add quiver legend ...")
                                quiver_legend <- quiver_list[[vi]][[i]]$quiver_legend
                                lex <- quiver_legend$x; ley <- quiver_legend$y
                                if (is.character(quiver_legend$x)) lex <- eval(parse(text=quiver_legend$x))
                                if (is.character(quiver_legend$y)) ley <- eval(parse(text=quiver_legend$y))
                                # adjust lex, ley so that the arrow is in the middle of wanted coords
                                if (quiver_list[[vi]][[i]]$quiver_scale*quiver_legend$xvalue != 0) { # horizontal arrow
                                    lex_arrow <- lex - 0.5*quiver_list[[vi]][[i]]$quiver_scale*quiver_legend$xvalue
                                    ley_arrow <- ley
                                } else if (quiver_list[[vi]][[i]]$quiver_scale*quiver_legend$yvalue != 0) { # vertical arrow
                                    stop("asd")
                                }
                                graphics::arrows(x0=lex_arrow, y0=ley_arrow,
                                                 x1=lex_arrow + quiver_list[[vi]][[i]]$quiver_scale*quiver_legend$xvalue,
                                                 y1=ley_arrow + quiver_list[[vi]][[i]]$quiver_scale*quiver_legend$yvalue,
                                                 length=quiver_list[[vi]][[i]]$quiver_length,
                                                 angle=quiver_list[[vi]][[i]]$quiver_angle,
                                                 #col=quiver_list[[vi]][[i]]$quiver_col,
                                                 # remove transparent value if any:
                                                 col=apply(col2rgb(quiver_list[[vi]][[i]]$quiver_col)/255, 2, function(x) rgb(matrix(x, ncol=3))),
                                                 lty=quiver_list[[vi]][[i]]$quiver_lty,
                                                 lwd=quiver_list[[vi]][[i]]$quiver_lwd)
                                graphics::text(lex, ley, labels=quiver_legend$label,
                                               pos=3, # above
                                               #col=quiver_list[[vi]][[i]]$quiver_col
                                               # remove transparent value if any:
                                               col=apply(col2rgb(quiver_list[[vi]][[i]]$quiver_col)/255, 2, function(x) rgb(matrix(x, ncol=3)))
                                               )
                            } # if quiver_legend
                        }
                    }
                }
            } # if (!is.null(quiver_list))

            # add land
            if (!is.null(addland_list) && !is.na(addland_list[i])) {
                if (verbose) {
                    if (addland_list[[i]]$type == "map") {
                        message("add provided `addland_list[[", i, "]]` to subplot using ",
                                "maps::map() with `addland_list$data` = ", addland_list[[i]]$data, " ...")
                    } else if (addland_list[[i]]$type == "segments") {
                        message("add provided `addland_list[[", i, "]]` to subplot using graphics::segments() ...")
                    }
                }
                if (is.null(addland_list[[i]]$xlim)) {
                    if (addland_list[[i]]$type == "map") {
                        if (addland_list[[i]]$data == "world") {
                            addland_list[[i]]$xlim <- c(-180.0000, 190.2708) # why?: c(-183.77640, 194.04724)
                        } else if (addland_list[[i]]$data == "world2") {
                            addland_list[[i]]$xlim <- c(0, 360) # why?: c(3.666292, 363.666292)
                        } else if (addland_list[[i]]$data == "worldHires") {
                            addland_list[[i]]$xlim <- c(-180.0189, 190.3094)
                        } else if (addland_list[[i]]$data == "world2Hires") {
                            addland_list[[i]]$xlim <- c(-2.198639, 362.541626)
                        }
                    } else if (addland_list[[i]]$type == "segments") {
                        addland_list[[i]]$xlim <- range(addland_list[[i]]$data$x0,
                                                        addland_list[[i]]$data$x1, na.rm=T)
                    }
                } else if (!is.null(addland_list[[i]]$xlim)) {
                    if (length(addland_list[[i]]$xlim) == 1) {
                        if (addland_list[[i]]$xlim == "xlim") {
                            addland_list[[i]]$xlim <- xlim
                        } else {
                            stop("`addland_list[[", i, "]]$xlim` must be missing or ",
                                 "\"xlim\" or numeric of length 2")
                        }
                    } else if (length(addland_list[[i]]$xlim) == 2) {
                        if (!is.numeric(addland_list[[i]]$xlim)) {
                            stop("`addland_list[[", i, "]]$xlim` must be missing or ",
                                 "\"xlim\" or numeric of length 2")
                        }
                    } else {
                        stop("`addland_list[[i]]$xlim` must be missing or ",
                             "\"xlim\" or numeric of length 2")
                    }
                } # is.null(addland$xlim) or not
                if (is.null(addland_list[[i]]$ylim)) {
                    if (addland_list[[i]]$type == "map") {
                        if (addland_list[[i]]$data == "world") {
                            addland_list[[i]]$ylim <- c(-85.19218, 83.59961) # why: c(-86.91386, 85.32129)
                        } else if (addland_list[[i]]$data == "world2") {
                            addland_list[[i]]$ylim <- c(-89.99001, 83.59961) # why: c(-91.760620, 85.370223)
                        } else if (addland_list[[i]]$data == "worldHires") {
                            addland_list[[i]]$ylim <- c(-85.47029, 83.62359)
                        } else if (addland_list[[i]]$data == "world2Hires") {
                            addland_list[[i]]$ylim <- c(-85.47029, 83.62359)
                        }
                    } else if (addland_list[[i]]$type == "segments") {
                        addland_list[[i]]$ylim <- range(addland_list[[i]]$data$y0,
                                                        addland_list[[i]]$data$y1, na.rm=T)
                    }
                } else if (!is.null(addland_list[[i]]$ylim)) {
                    if (length(addland_list[[i]]$ylim) == 1) {
                        if (addland_list[[i]]$ylim == "ylim") {
                            addland_list[[i]]$ylim <- ylim
                        } else {
                            stop("`addland_list[[", i, "]]$ylim` must be missing or ",
                                 "\"ylim\" or numeric of length 2")
                        }
                    } else if (length(addland_list[[i]]$ylim) == 2) {
                        if (!is.numeric(addland_list[[i]]$ylim)) {
                            stop("`addland_list[[", i, "]]$ylim` must be missing or ",
                                 "\"ylim\" or numeric of length 2")
                        }
                    } else {
                        stop("`addland_list[[", i, "]]$ylim` must be missing or ",
                             "\"ylim\" or numeric of length 2")
                    }
                } # is.null(addland_list$ylim) or not
                if (verbose) {
                    message("`addland_list[[i]]$xlim` = ", addland_list[[i]]$xlim[1], ", ",
                            addland_list[[i]]$xlim[2])
                    message("`addland_list[[i]]$ylim` = ", addland_list[[i]]$ylim[1], ", ",
                            addland_list[[i]]$ylim[2])
                }

                # add land stuff to every plot
                op <- par(no.readonly=T) # switch back to main plot with 'par(op)'
                if (proj == "") { # with a projection, keep the coordinates of oce::mapPlot()
                    par(new=T)
                    base::plot(addland_list[[i]]$xlim, addland_list[[i]]$ylim, type="n",
                               axes=F, xlab=NA, ylab=NA,
                               xaxs="i", yaxs="i")
                }
                if (addland_list[[i]]$type == "map") {
                    if (proj == "") {
                        maps::map(addland_list[[i]]$data, interior=F, add=T, lwd=lwd)
                    } else if (proj != "") {
                        if (F) {
                            utils::data(coastlineWorld)
                            tmpx <- coastlineWorld@data$longitude
                            tmpy <- coastlineWorld@data$latitude
                        }
                        source("~/scripts/r/functions/myfunctions.r") # for get_coastline_coords_from_maps
                        tmp <- get_coastline_coords_from_maps(addland_list[[i]]$data)
                        tmpx <- tmp$x
                        tmpy <- tmp$y
                        oce::mapLines(tmpx, tmpy)
                    } # if proj or not
                } else if (addland_list[[i]]$type == "segments") {
                    if (proj == "") {
                        graphics::segments(x0=addland_list[[i]]$data$x0,
                                           y0=addland_list[[i]]$data$y0,
                                           x1=addland_list[[i]]$data$x1,
                                           y1=addland_list[[i]]$data$y1, lwd=lwd)
                    } else {
                        stop("todo")
                    }
                }

                # special:
                if (T && !is.null(cmd_list)) {
                    if (verbose) message("special: add provided `cmd_list` to subplot in addland ",
                                         "section using base::eval(base::parse()) ...")
                    for (vi in seq_along(cmd_list)) {
                        if (!is.na(cmd_list[vi])) {
                            for (j in seq_along(cmd_list[[vi]])) {
                                if (!is.na(cmd_list[[vi]])) {
                                    if (verbose) message("   run `", cmd_list[[vi]][[j]], "` ...")
                                    eval(parse(text=cmd_list[[vi]][[j]]))
                                }
                            }
                        }
                    }
                } # if !is.null(cmd_list)

                #par(op) # switch back to main plot; somehow this breaks layout()'s subplot counting
                if (proj == "") par(usr=op$usr) # only restore coords; todo: is this enough?
            } # if !is.null(addland_list) && !is.na(addland_list[i])
            #message("par(\"usr\") = ")
            #dput(par("usr"))

            # add additional stuff as points if available
            if (!is.null(point_list[[i]])) {
                if (verbose) message("add provided `point_list[[", i, "]]` to subplot using graphics::points() ...")
                if (is.null(point_list[[i]]$x) || is.null(point_list[[i]]$y)) {
                    message("point_list[[", i, "]]$x` or point_list[[", i, "]]$y` are NULL. cannot add points")
                } else {
                    if (is.null(point_list[[i]]$col)) point_list[[i]]$col <- "black"
                    if (is.null(point_list[[i]]$bg)) point_list[[i]]$bg <- "black"
                    if (is.null(point_list[[i]]$pch)) point_list[[i]]$pch <- 4
                    if (is.null(point_list[[i]]$lwd)) point_list[[i]]$lwd <- lwd
                    if (is.null(point_list[[i]]$cex)) point_list[[i]]$cex <- 1
                    graphics::points(x=point_list[[i]]$x, y=point_list[[i]]$y,
                                     col=point_list[[i]]$col, bg=point_list[[i]]$bg,
                                     pch=point_list[[i]]$pch, lwd=point_list[[i]]$lwd,
                                     cex=point_list[[i]]$cex)
                }
            } # if !is.null(point_list[[i]])

            # add additional stuff as lines if available
            if (!is.null(line_list[[i]])) {
                if (verbose) message("add provided `line_list[[", i, "]]` to subplot using graphics::lines() ...")
                if (is.null(line_list[[i]]$x) || is.null(line_list[[i]]$y)) {
                    message("line_list[[", i, "]]$x` or line_list[[", i, "]]$y` are NULL. cannot add lines")
                } else if (length(line_list[[i]]$x) <= 1 || length(line_list[[i]]$y) <= 1) {
                    message("line_list[[", i, "]]$x` or line_list[[", i, "]]$y` are of length <= 1. cannot add lines")
                } else {
                    if (is.null(line_list[[i]]$col)) line_list[[i]]$col <- "black"
                    if (is.null(line_list[[i]]$lty)) line_list[[i]]$lty <- 1
                    if (is.null(line_list[[i]]$lwd)) line_list[[i]]$lwd <- lwd
                    if (proj == "") {
                        graphics::lines(x=line_list[[i]]$x, y=line_list[[i]]$y,
                                        col=line_list[[i]]$col, lty=line_list[[i]]$lty, lwd=line_list[[i]]$lwd)
                    } else if (proj != "") {
                        if (F) { # problem: mapLines does not take projection into account
                            oce::mapLines(longitude=line_list[[i]]$x, latitude=line_list[[i]]$y,
                                          col=line_list[[i]]$col, lty=line_list[[i]]$lty, lwd=line_list[[i]]$lwd)
                        } else { # workaround: approx every line with n points
                            ntmp <- 100
                            for (linei in seq_len(length(line_list[[i]]$x) - 1)) {
                                xtmp <- seq(line_list[[i]]$x[linei], line_list[[i]]$x[linei + 1], length.out=ntmp)
                                ytmp <- seq(line_list[[i]]$y[linei], line_list[[i]]$y[linei + 1], length.out=ntmp)
                                oce::mapLines(longitude=xtmp, latitude=ytmp,
                                              col=line_list[[i]]$col, lty=line_list[[i]]$lty, lwd=line_list[[i]]$lwd)
                            } # for linei
                        }
                    } # if proj or not
                }
            } # if !is.null(line_list[[i]])

            # add additional stuff as segments if available
            if (!is.null(segment_list[[i]])) {
                if (verbose) message("add provided `segment_list[[", i, "]]` to subplot using graphics::segments() ...")
                graphics::segments(x0=segment_list[[i]]$x0, y0=segment_list[[i]]$y0,
                                   x1=segment_list[[i]]$x1, y1=segment_list[[i]]$y1, lwd=lwd)
            } # if !is.null(segment_list[[i]])

            if (!is.null(text_list[[i]])) {
                if (verbose) message("add provided `text_list[[", i, "]]` to subplot using graphics::text() ...")
                graphics::text(x=text_list[[i]]$x, y=text_list[[i]]$y,
                               labels=text_list[[i]]$labels, col=text_list[[i]]$col)
            } # if !is.null(text_list[[i]])

            # add cmd stuff to every plot
            if (T && !is.null(cmd_list)) {
                if (verbose) message("add provided `cmd_list` to subplot using base::eval(base::parse()) ...")
                for (vi in seq_along(cmd_list)) {
                    if (!is.na(cmd_list[vi])) {
                        if (!is.na(cmd_list[[vi]][i])) {
                            for (cmdi in seq_along(cmd_list[[vi]][[i]])) {
                                if (verbose) message("   run `", cmd_list[[vi]][[i]][cmdi], "` ...")
                                eval(parse(text=cmd_list[[vi]][[i]][cmdi]))
                            }
                        }
                    }
                }
            } # if !is.null(cmd_list)

            # add grid to every plot
            if (add_grid) {
                if (proj == "") {
                    if (verbose) message("`add_grid`=T --> add grid to plot using graphics::abline() ...")
                    abline(v=x_at, col="black", lwd=lwd, lty=3)
                    abline(h=y_at, col="black", lwd=lwd, lty=3)
                } else if (proj != "") {
                    if (verbose) message("`add_grid`=T --> add grid to plot using oce::mapGrid() ...")
                    oce::mapGrid(longitude=x_at, latitude=y_at,
                                 polarCircle=10, # exclude highest `polarCircle`° lats from grid
                                 col="black", lwd=lwd, lty=3, debug=0) # 0 1
                }
            } # if add_grid

            # add title
            if (add_title && any(dot_names == "title") && title_inds[i]) {
                if (verbose) message("add provided `title` to subplot using base::title() ...")
                text(x=line2user(line=mean(par('mar')[c(2, 4)]), side=2),
                     y=line2user(line=2, side=3),
                     labels=dot_list[["title"]], xpd=NA,
                     cex=1.5, font=1) # font=2 for bold
            }

            # add axes and axes labels
            if (verbose) message("add axes to subplot using graphics::axis() or oce::mapAxis() ...")
            if (proj != "") {
                # label style of oce:::formatLonLat: 1: -75, 60 (default); 2: -75W, 60N; 3: -75°, 60°; 4: 75°, 60°; 5: 75°W, 60°N
                axisStyle <- 1
                if (any(dot_names == "axisStyle")) axisStyle <- dot_list$axisStyle
                # todo: oce::mapAxis does not support lwd, las: https://github.com/dankelley/oce/issues/1707
                my_mapAxis <- function(side, ...) { # from oce::mapAxis:
                    if (missing(side)) stop("provide `side`")
                    usr <- par("usr")
                    tn <- 100
                    if (side == 1) {
                        tx <- seq(usr[1], usr[2], length.out=tn)
                        ty <- rep(usr[3], times=tn)
                    } else if (side == 2) {
                        tx <- rep(usr[1], times=tn)
                        ty <- seq(usr[3], usr[4], length.out=tn)
                    } else {
                        stop("`side` = ", side, " not implemented")
                    }
                    tt <- oce::map2lonlat(tx, ty)
                    if (any(side == c(1, 3))) {
                        check <- tt$longitude
                        tfcn <- try(approxfun(check, tx), silent=T)
                        labels <- oce:::.axis()$longitude
                        formatLonLat_which <- "longitude"
                        las <- 1
                    } else if (any(side == c(2, 4))) {
                        check <- tt$latitude
                        tfcn <- try(approxfun(check, ty), silent=T)
                        labels <- oce:::.axis()$latitude
                        formatLonLat_which <- "latitude"
                        las <- 2
                    }
                    dot_list <- list(...)
                    if (is.null(dot_list$lwd)) dot_list$lwd <- 0.5
                    if (is.null(dot_list$lwd.ticks)) dot_list$lwd.ticks <- 0.5
                    if (is.null(dot_list$labels)) dot_list$labels <- T
                    if (is.null(dot_list$las)) dot_list$las <- las
                    if (is.null(dot_list$cex.axis)) dot_list$cex.axis <- 1.5
                    if (sum(is.finite(check)) > 2) {
                        if (!inherits(tfcn, "try-error")) {
                            at <- tfcn(labels)
                            if (any(is.finite(at))) {
                                if (dot_list$labels) {
                                    dot_list$labels <- oce:::formatLonLat(labels, formatLonLat_which, axisStyle=axisStyle)
                                }
                                graphics::axis(side=side, at=at, labels=dot_list$labels,
                                               lwd=dot_list$lwd, lwd.ticks=dot_list$lwd.ticks,
                                               las=dot_list$las, cex.axis=dot_list$cex.axis)
                            }
                        }
                    }
                } # my_mapAxis
            } # if proj
            if (left_axis_inds[i]) {
                if (proj == "") {
                    graphics::axis(2, at=y_at, labels=y_labels, las=2, cex.axis=cex.axis,
                                   lwd=0, lwd.ticks=lwd.ticks)
                } else if (proj != "") {
                    #oce::mapAxis(2, lwd=0, lwd.ticks=lwd.ticks, cex.axis=cex.axis)
                    #my_mapAxis(side=2, lwd=0, lwd.ticks=lwd.ticks, las=2, cex.axis=cex.axis)
                    my_mapAxis(side=2, lwd=0, lwd.ticks=0, las=2, cex.axis=cex.axis)
                }
                mtext(ylab, side=2, line=3, cex=cex.axis*cex_scale) # mtext()'s own `cex=` sets the actual rendered size directly (confirmed: it does NOT multiply `par("cex")` the way e.g. `strwidth()`/`axis(cex.axis=)` do) -- scale it explicitly here instead, same `line=` as before (mtext's line spacing already follows its own `cex=`, no separate adjustment needed). Multiplied by `cex.axis` (not just `cex_scale` alone) to match the tick labels' own effective size (`cex.axis` param x `par("cex")`=`cex_scale`) -- otherwise the axis title words render smaller than the tick numbers next to them.
                #mtext(ylab, side=2, line=4, cex=1)
                #mtext(ylab, side=2, line=5, cex=1)
            } else { # just ticks
                if (proj == "") {
                    graphics::axis(2, at=y_at, labels=F, lwd=0, lwd.ticks=lwd.ticks)
                } else if (proj != "") {
                    #oce::mapAxis(2, lwd=0, lwd.ticks=lwd.ticks)
                    #my_mapAxis(side=2, lwd=0, lwd.ticks=lwd.ticks, labels=F, las=2, cex.axis=cex.axis)
                }
            }
            if (bottom_axis_inds[i]) {
                if (proj == "") {
                    if (any(grepl("posix", class(x_at), ignore.case=T))) {
                        if (verbose) message("use graphics::axis.POSIXct")
                        graphics::axis.POSIXct(1, at=x_at, labels=x_labels, cex.axis=cex.axis,
                                               lwd=0, lwd.ticks=lwd.ticks)
                    } else {
                        if (verbose) message("use graphics::axis")
                        graphics::axis(1, at=x_at, labels=x_labels, cex.axis=cex.axis,
                                       lwd=0, lwd.ticks=lwd.ticks)
                    }
                } else if (proj != "") {
                    #oce::mapAxis(1, lwd=0, lwd.ticks=lwd.ticks, cex.axis=cex.axis)
                    my_mapAxis(side=1, lwd=0, lwd.ticks=lwd.ticks, cex.axis=cex.axis)
                }
                #mtext(xlab, side=1, line=3, cex=1)
                mtext(xlab, side=1, line=2.5, cex=cex.axis*cex_scale) # see the `ylab` mtext() above
            } else { # just ticks
                if (proj == "") {
                    graphics::axis(1, at=x_at, labels=F, lwd=0, lwd.ticks=lwd.ticks)
                } else if (proj != "") {
                    #oce::mapAxis(1, lwd=0, lwd.ticks=lwd.ticks)
                    my_mapAxis(side=1, lwd=0, lwd.ticks=lwd.ticks, labels=F, cex.axis=cex.axis)
                }
            }

            # add name to every plot
            if (!is.null(znames_method)) {

                if (verbose) {
                    message("`znames_method` = \"", znames_method, "\" is not null; ", appendLF=F)
                    cat("`znames_pos` = "); dput(znames_pos)
                }
                if (znames_method == "text") {

                    if (verbose) message("--> add znames to subplot using graphics::text() ...")
                    if (znames_pos == "topleft") {
                        lepos <- c(par("usr")[1], par("usr")[4] + strheight("."))
                    } else {
                        stop("not defined")
                    }
                    graphics::text(lepos[1], lepos[2],
                                   xpd=T, labels=znames_labels[i], pos=4, cex=znames_cex)

                } else if (znames_method == "legend") {

                    # the idea here is to use legend without any space left of
                    # the legend entry (normally reserved for lty, pch, col, etc)
                    # and using a background color
                    if (verbose) message("--> add znames to subplot using base::legend() ...")
                    lepos <- znames_pos
                    letext <- znames_labels[i]
                    leinset <- 0.025 # distance legend box from horizontal and vertical plot margins
                    lebg <- F
                    leadj <- c(0, 0.5) # left: 1; right: 0; bottom: 1; top: 0
                    if (length(lepos) == 1) { # e.g. "topleft"
                        if (grepl("top", lepos)) leadj[2] <- 0
                    }

                    # first get coordinates of legend
                    if (lebg) {
                        if (length(lepos) == 1) { # e.g. "topleft"
                            myleg <- legend(lepos, legend=letext,
                                            col="black", lty=NA, lwd=lwd, pch=NA,
                                            bty="n", cex=znames_cex,
                                            adj=leadj, plot=F, inset=leinset)
                        } else if (length(lepos) == 2) { # numeric x and y
                            myleg <- legend(lepos[1], lepos[2], legend=letext,
                                            col="black", lty=NA, lwd=lwd, pch=NA,
                                            bty="n", cex=znames_cex,
                                            adj=leadj, plot=F, inset=leinset)
                        }
                        # second draw background of legend label
                        rect(xleft=myleg$rect$left, ybottom=myleg$rect$top - myleg$rect$h,
                             xright=myleg$rect$left + myleg$rect$w, ytop=myleg$rect$top,
                             col=bgcol, lwd=lwd)
                    } # if lebg

                    # third add text (like in first step but with `plot`=T)
                    if (length(lepos) == 1) { # e.g. "topleft"
                        myleg <- legend(lepos, legend=letext,
                                        col="black", lty=NA, lwd=lwd, pch=NA,
                                        bty="n", cex=znames_cex,
                                        adj=leadj, plot=T, inset=leinset)
                    } else if (length(lepos) == 2) { # i.e. x=1, y=1
                        myleg <- legend(lepos[1], lepos[2], legend=letext,
                                        col="black", lty=NA, lwd=lwd, pch=NA,
                                        bty="n", cex=znames_cex,
                                        adj=leadj, plot=T, inset=leinset)
                    }

                } # which znames_method

            } # if !is.null(znames_method)

            # draw box around plot
            graphics::box(lwd=lwd) # works also for proj

            if (F) stop("stop for checking stuff in original coordinates in main plot") # check stuff in main plot

            ## overlay a subplot
            if (!is.null(subplot_list)) {

                if (!any(search() == "package:TeachingDemos")) library(TeachingDemos)
                if (verbose) message("add subplot_list to subplot in using TeachingDemos::subplot() ...")

                for (spi in seq_along(subplot_list)) {

                    if (top_bottom) {
                        # add subplot axis only in last column
                        draw_axis_labels_inds <- 2 # need to fix that
                    }

                    #op <- par(no.readonly=T) # switch back to main plot with 'par(op)'
                    sb <- TeachingDemos::subplot(fun=subplot_list[[spi]]$fun(sb=subplot_list[[spi]],
                                                                        draw_axis_labels_inds=draw_axis_labels_inds, i=i, lwd=lwd),
                                          x=grconvertX(subplot_list[[spi]]$fig_x, from="npc"),
                                          y=grconvertY(subplot_list[[spi]]$fig_y, from="npc"),
                                          type="plt")
                    #par(op) # switch back to main plot

                } # for spi in subplot_list

            } # if !is.null(subplot))

            ## add something special to subplot
            if (F) { # my special phd stuff
                message("add special phd stuff")

                # area averaging box
                if (F && znames_labels[i] == "H5") {
                    # load subplot() function
                    if (!any(search() == "package:TeachingDemos")) library(TeachingDemos)

                    if (verbose) message("model drift add location subsection ...")
                    # for using par(sb) later on
                    #op <- par(no.readonly=T) # switch back to main plot with 'par(op)'

                    # draw subplot
                    sb <- subplot(fun=map_sub(bathy=bathync, database="world",
                                              xlim=sub_xlim, ylim=sub_ylim,
                                              sub_area_box=sub_area_box,
                                              csec_depth_levels=sub_depth_levels),
                                  x=grconvertX(sub_xp, from="npc"),
                                  y=grconvertY(sub_yp, from="npc"),
                                  type="plt") #pars=list( mar=c(0,0,0,0)+0.1)
                    #par(op) # switch back to main plot
                } # if csec_depth_subset

                # rossby
                if (T) {

                    # WKB horizontal velocity lm fit
                    if (F && (regexpr("H5 480m", znames_labels[i]) != -1)) {
                        if (znames_labels[i] == "R1 H5 480m") {
                            abline(a=1950.3939810, by=-0.0913097, lwd=2)
                            speed_cm_s <- 3.33387291856387
                        } else if (znames_labels[i] == "R2 H5 480m") {
                            abline(a=1950.31389155, by=-0.09277237, lwd=2)
                            speed_cm_s <- 3.28031067717784
                        } else if (znames_labels[i] == "R3 H5 480m") {
                            abline(a=1950.29371255, by=-0.09317323, lwd=2)
                            speed_cm_s <- 3.26771507361546
                        } else if (znames_labels[i] == "R4 H5 480m") {
                            abline(a=1950.39046811, by=-0.09156948, lwd=2)
                            speed_cm_s <- 3.31599787547902
                        } else if (znames_labels[i] == "R5 H5 480m") {
                            abline(a=1950.8370024, by=-0.0843012, lwd=2)
                            speed_cm_s <- 3.5091557691597
                        }
                        if (T && exists("speed_cm_s")) {
                            text <- substitute(paste(bold(u)[LR], " = ", speed, " cm ", unit^-1),
                                               list(speed=round(speed_cm_s, 2), unit="s"))
                            text(x=mean(x[[i]]), y=y_at[length(y_at)],
                                 labels=as.expression(text), adj=0.5, cex=1, font=2)
                        }
                    } # WKB horizontal velocity lm fit

                    # 19.5 °C isotherm lm fit
                    if (F && (znames_labels[i] == "H1" || znames_labels[i] == "H5")) {

                        # 1st line
                        ab <- c(1952.11144132, -0.06849022)
                        abline(a=ab[1], by=ab[2], lwd=2)
                        speed_cm_s <- 4.390902
                        if (T) {
                            text <- substitute(paste(u[LR], " = ", speed, " cm ", unit^-1),
                                               list(speed=round(speed_cm_s, 2), unit="s"))
                            text(x=mean(x[[i]]),
                                 y=y_at[length(y_at)],
                                 labels=as.expression(text), adj=0.5, cex=1, font=2)
                        }

                        # 2nd line: smooth_theta = c(1, 0.15)
                        if (F) {
                            ab <- c(1943.72485189, -0.09769246)
                            abline(a=ab[1], by=ab[2], lwd=2)
                            speed_cm_s <- 3.086168
                            if (T) {
                                text <- substitute(paste(#bold(u)[LM],
                                                         u[LR],
                                                         " = ", speed, " cm ", unit^-1),
                                                   list(speed=round(speed_cm_s, 2), unit="s"))
                                text(x=mean(x[[i]]),
                                     y=y_at[3],
                                     labels=as.expression(text), adj=0.5, cex=1, font=2)
                            }
                        }

                        # 3nd line: smooth_theta = c(1, 0.15)
                        ab <- c(1943.9474806, -0.1313065)
                        abline(a=ab[1], b=ab[2], lwd=2)
                        speed_cm_s <- 2.264085
                        if (T) {
                            text <- substitute(paste(u[LR], " = ", speed, " cm ", unit^-1),
                                               list(speed=round(speed_cm_s, 2), unit="s"))
                            text(x=mean(x[[i]]),
                                 y=y_at[6],
                                 labels=as.expression(text), adj=0.5, cex=1, font=2)
                        }

                    } # 19.5 °C isotherm lm fit

                    # radon fit velocities
                    if (T && any(dot_names == "radon_speeds")) {
                        radon_speeds <- dot_list[["radon_speeds"]]
                        if (any(dot_names == "radon_box")) {
                            radon_box <- dot_list[["radon_box"]]
                        }
                        if (regexpr("H5", znames_labels[i]) != -1) {
                        #if (!is.na(radon_speeds[i])) {
                            #message("add radon speed = ", radon_speeds[i], " ...")
                            # indicate region of readon calculation
                            if (F && exists("radon_box")) {
                                rect(radon_box[[i]][1], radon_box[[i]][3],
                                     radon_box[[i]][2], radon_box[[i]][4])
                            }
                            segments(xlim[2], ylim[1],
                                     xlim[2] - radon_speeds[i] * diff(ylim),
                                     ylim[2])
                            if (T && any(dot_names == "radon_sd_speeds")) {
                                radon_sd_speeds <- dot_list[["radon_sd_speeds"]]
                                #message("add radon sd speed = ", radon_sd_speeds[i], " ...")
                                segments(xlim[2], ylim[1],
                                         xlim[2] - (radon_speeds[i] + radon_sd_speeds[i]) * diff(ylim), ylim[2],
                                         lty=2)
                                segments(xlim[2], ylim[1],
                                         xlim[2] - (radon_speeds[i] - radon_sd_speeds[i]) * diff(ylim), ylim[2],
                                         lty=2)
                            } # if radon_sd_speeds
                        } # if not NA
                    } # if radon_speeds

                    # ssh lm fit
                    if (F && (znames_labels[i] == "H1" || znames_labels[i] == "H5")) {
                        from <- c(-48.36050, 1948.000)
                        to <- c(-80.91727, 1950.614)
                        segments(from[1], from[2], to[1], to[2], lwd=3)
                        speed_cm_s <- 3.78968
                        text <- substitute(paste("|", bold(u), "| = ", speed, " cm ", unit^-1),
                                           list(speed=round(speed_cm_s, 2), unit="s"))
                        if (F) {
                            text(x=mean(c(from[1], to[1])),
                                 y=to[2] + 0.05*diff(ylim),
                                 text, adj=0.5, cex=1)
                        }
                    } # ssh fit

                    # ssh
                    if (F && (znames_labels[i] == "H1" || znames_labels[i] == "H5")) {
                        from <- c(-45.66910, 1951.561)
                        to <- c(-73.16634, 1954.129)
                        segments(from[1], from[2], to[1], to[2], lwd=3)
                        speed_cm_s <- 3.26146420
                        text <- substitute(paste("|", bold(u), "| = ", speed, " cm ", unit^-1),
                                           list(speed=round(speed_cm_s, 2), unit="s"))
                        text(x=mean(c(from[1], to[1])),
                             y=to[2] + 0.05*diff(ylim),
                             text, adj=0.5, cex=1)

                        from <- c(-31.61495, 1953.786)
                        to <- c(-52.08512, 1956.273)
                        segments(from[1], from[2], to[1], to[2], lwd=3)
                        speed_cm_s <- 2.50969579
                        text <- substitute(paste("|", bold(u), "| = ", speed, " cm ", unit^-1),
                                           list(speed=round(speed_cm_s, 2), unit="s"))
                        text(x=mean(c(from[1], to[1])),
                             y=to[2] + 0.05*diff(ylim),
                             text, adj=0.5, cex=1)
                    } # ssh

                    # horbarstreamf
                    if (F && (znames_labels[i] == "H1" || znames_labels[i] == "H5")) {
                        from <- c(-35.12849, 1948.251)
                        to <- c(-59.41772, 1950.495)
                        segments(from[1], from[2], to[1], to[2], lwd=3)
                        speed_cm_s <- 3.29802776
                        text <- substitute(paste("|", bold(u), "| = ", speed, " cm ", unit^-1),
                                           list(speed=round(speed_cm_s, 2), unit="s"))
                        text(x=mean(c(from[1], to[1])),
                             y=to[2] + 0.05*diff(ylim),
                             text, adj=0.5, cex=1)
                    } # horbarstreamf

                    # 19.5°C isotherme depth at 30° N in North Atlantic
                    if (F && (znames_labels[i] == "H1" || znames_labels[i] == "H5")) {
                        from <- c(-57.89010, 1949.135)
                        to <- c(-67.05584, 1950.146)
                        segments(from[1], from[2], to[1], to[2], lwd=3)
                        speed_cm_s <- 2.76738650
                        text <- substitute(paste("|", bold(u), "| = ", speed, " cm ", unit^-1),
                                           list(speed=round(speed_cm_s, 2), unit="s"))
                        text(x=mean(c(from[1], to[1])),
                             y=to[2] + 0.05*diff(ylim),
                             text, adj=0.5, cex=1)

                        from <- c(-48.5715861834847, 1955.54233853961)
                        to <- c(-62.778494441144, 1956.53842173192)
                        segments(from[1], from[2], to[1], to[2], lwd=3)
                        speed_cm_s <- 4.35244704
                        text <- substitute(paste("|", bold(u), "| = ", speed, " cm ", unit^-1),
                                           list(speed=round(speed_cm_s, 2), unit="s"))
                        text(x=mean(c(from[1], to[1])),
                             y=to[2] + 0.05*diff(ylim),
                             text, adj=0.5, cex=1)

                        from <- c(-56.20971, 1953.875)
                        to <- c(-64.15336, 1954.878)
                        segments(from[1], from[2], to[1], to[2], lwd=3)
                        speed_cm_s <- 2.41680232
                        text <- substitute(paste("|", bold(u), "| = ", speed, " cm ", unit^-1),
                                           list(speed=round(speed_cm_s, 2), unit="s"))
                        text(x=mean(c(from[1], to[1])),
                             y=to[2] + 0.05*diff(ylim),
                             text, adj=0.5, cex=1)
                    } # isotherme

                } # rossby

                # kelvin_EqPac
                if (F) {

                    if (F && (znames_labels[i] == "H1" || znames_labels[i] == "H5")) {
                        from <- c(96.93963, 1949.963)
                        to <- c(125.13402, 1950.549)
                        segments(from[1], from[2], to[1], to[2], lwd=3)
                        speed_m_s <- 0.1694675
                        text <- substitute(paste("|", bold(u), "| = ", speed, " m ", unit^-1),
                                           list(speed=round(speed_m_s, 2), unit="s"))
                        text(x=mean(c(from[1], to[1])),
                             y=to[2] + 0.05*diff(ylim),
                             text, adj=0.5, cex=1)

                        from <- c(138.8956, 1951.156)
                        to <- c(171.7890, 1951.277)
                        segments(from[1], from[2], to[1], to[2], lwd=3)
                        speed_m_s <- 0.9556082
                        text <- substitute(paste("|", bold(u), "| = ", speed, " m ", unit^-1),
                                           list(speed=round(speed_m_s, 2), unit="s"))
                        text(x=mean(c(from[1], to[1])),
                             y=to[2] + 0.05*diff(ylim),
                             text, adj=0.5, cex=1)

                        from <- c(56.99759, 1952.714)
                        to <- c(86.19892, 1952.774)
                        segments(from[1], from[2], to[1], to[2], lwd=3)
                        speed_m_s <- 1.696692
                        text <- substitute(paste("|", bold(u), "| = ", speed, " m ", unit^-1),
                                           list(speed=round(speed_m_s, 2), unit="s"))
                        text(x=mean(c(from[1], to[1])),
                             y=to[2] + 0.05*diff(ylim),
                             text, adj=0.5, cex=1)

                        from <- c(53.93897, 1948.799)
                        to <- c(83.57913, 1948.933)
                        segments(from[1], from[2], to[1], to[2], lwd=3)
                        speed_m_s <- 0.7779232
                        text <- substitute(paste("|", bold(u), "| = ", speed, " m ", unit^-1),
                                           list(speed=round(speed_m_s, 2), unit="s"))
                        text(x=mean(c(from[1], to[1])),
                             y=to[2] + 0.05*diff(ylim),
                             text, adj=0.5, cex=1)

                    } # kelvin_EqPac

                    # kelvin_EqAtl
                    if (F && (znames_labels[i] == "H1" || znames_labels[i] == "H5")) {
                        from <- c(-28.907494, 1949.316)
                        to <- c(-3.644403, 1949.761)
                        segments(from[1], from[2], to[1], to[2], lwd=3)
                        speed_m_s <- 0.2
                        text <- substitute(paste("|", bold(u), "| = ", speed, " m ", unit^-1),
                                           list(speed=round(speed_m_s, 2), unit="s"))
                        text(x=mean(c(from[1], to[1])),
                             y=to[2] + 0.05*diff(ylim),
                             text, adj=0.5, cex=1)
                    } # kelvin_EqAtl

                    # kelvin_EastAtl2
                    if (F && (znames_labels[i] == "H1" || znames_labels[i] == "H5")) {
                        from <- c(5.301791, 1949.430)
                        to <- c(13.135110, 1949.677)
                        segments(from[1], from[2], to[1], to[2], lwd=3)
                        speed_m_s <- 0.1118192
                        text <- substitute(paste("|", bold(u), "| = ", speed, " m ", unit^-1),
                                           list(speed=round(speed_m_s, 2), unit="s"))
                        text(x=mean(c(from[1], to[1])),
                             y=to[2] + 0.05*diff(ylim),
                             text, adj=0.5, cex=1)
                    } # kelvin_EastAtl2

                    # kelvin_WestAtl
                    if (T && (znames_labels[i] == "H1" || znames_labels[i] == "H5")) {
                        from <- c(9.577463, 1949.331)
                        to <- c(20.612959, 1949.781)
                        segments(from[1], from[2], to[1], to[2], lwd=3)
                        speed_m_s <- 0.08637931
                        text <- substitute(paste("|", bold(u), "| = ", speed, " m ", unit^-1),
                                           list(speed=round(speed_m_s, 2), unit="s"))
                        text(x=mean(c(from[1], to[1])),
                             y=to[2] + 0.05*diff(ylim),
                             text, adj=0.5, cex=1)
                    } # kelvin_WestAtl

                } # kelvin

            } # add something special to subplot

        } # if length(x) != nplots - 1 && i != nplots

    } # for i n*m subplots

    if (F) stop("asd") # check stuff in main plot

    ## draw legend
	#savepar <- par(mar=c(4, 0.5, 4, 0.5),
    #               xaxs="i", yaxs="i", lwd=lwd)
    if (!contour_only) { # only if needed

        if (verbose) message("\nplot.new() for colorbar plot ...")
        graphics::plot.new()

        if (horizontal) {
            stop("not yet")

        } else if (!horizontal) {

            if (verbose) message("vertical colorbar")
            y <- 1:nlevels
            y_midpoints <- (y[1:(nlevels - 1)] + y[2:nlevels])/2
            if (length(unique(diff(y_midpoints))) != 1) {
                if (verbose) message("warning: steps in 'y_midpoints' are uneven. use the first one ...")
            }
            y_midpoints <- c(y_midpoints[1] - diff(y_midpoints)[1], y_midpoints)

            if (F) {
                plot.window(xlim=c(1, 2),  # (0, 1) can be anything here, just to have a dimension
                            ylim=c(1, nlevels)
                            )
            }

            if (T) {
                #par(mar=c(2,0.5,2,10))
                if (verbose) message("par(mai)")
                par(mai=c(1, # translate from cm to inches
                          colorbar_dist_cm,
                          1,
                          cm_right - colorbar_width_cm - colorbar_dist_cm)/cm(1))
                if (verbose) {
                    cat("fin=")
                    dput(par("fin"))
                    cat(paste0("in cm = c(", paste0(cm(par("fin")), collapse=","), ")\n"))
                    cat("oma=")
                    dput(par("oma"))
                    cat("omi=")
                    dput(par("omi"))
                    cat("mar=")
                    dput(par("mar"))
                    cat("mai=")
                    dput(par("mai"))
                    cat("usr=")
                    dput(par("usr"))
                    cat("    c(x1, x2, y1, y2)\n")
                    cat("plt=")
                    dput(par("plt"))
                    cat("    c(x1, x2, y1, y2)\n")
                    cat("pty=")
                    dput(par("pty"))
                    message("y_midpoints:")
                    cat(capture.output(str(y_midpoints)), sep="\n")
                    cat("range(y_midpoints)=")
                    dput(range(y_midpoints))
                    message("breaks:")
                    cat(capture.output(str(breaks)), sep="\n")
                    cat("range(breaks)=")
                    dput(range(breaks))
                    message("axis.at:")
                    print(axis.at)
                    message("axis.labels:")
                    cat(capture.output(str(axis.labels)), sep="\n")
                }
                temp <- fields::imageplot.setup(add=T)
                plt <- temp$bigplot
                if (verbose) {
                    message("temp:")
                    cat(capture.output(str(temp)), sep="\n")
                }
            }

            if (F) {
                plot.window(xlim=c(1, 2),  # (0, 1) can be anything here, just to have a dimension
                            ylim=c(1, nlevels)
                            )
            }

            # open colorbar plot
            if (verbose) message("par(new=T)")
            par(new=T, pty="m", err=-1)
            ix <- 1:2
            if (F) { # as in fields::image.plot()
                if (verbose) message("iy = breaks !!!!!!!!!!!!!!!!!!!!")
                iy <- breaks # use levels as indices in colorbar
                # constant dy for useRaster=T usage
                # --> maybe not possible due to unequal zlevels, e.g. c(zlim[1], 2, 3, zlim[2])
                #iy <- seq(min(iy), max(iy), length.out=length(iy))
                colorbar_breaks <- breaks
                colorbar_at <- axis.at
            } else if (T) {
                #if (verbose) message("iy = axis.at.ind !!!!!!!!!!!!!!!!!!!!")
                #iy <- axis.at.ind # use indices as indices in colorbar
                if (verbose) message("iy = seq_len(nlevels) !!!!!!!!!!!!!!!!!!!!")
                iy <- seq_len(nlevels)
                colorbar_breaks <- seq_len(nlevels)
                colorbar_at <- axis.at.ind
            }
            midpoints <- (iy[1:(length(iy) - 1)] + iy[2:length(iy)])/2
            iz <- matrix(midpoints, nrow=1, ncol=length(midpoints))
            if (verbose) {
                message("ix:")
                cat(capture.output(str(ix)), sep="\n")
                cat("range(ix) = ")
                dput(range(ix))
                message("iy:")
                cat(capture.output(str(iy)), sep="\n")
                cat("range(iy) = ")
                dput(range(iy))
                message("iz:")
                cat(capture.output(str(iz)), sep="\n")
                cat("range(iz) = ")
                dput(range(iz))
            }

            # add colorbar
            graphics::image(ix, iy, iz,
                            breaks=colorbar_breaks,
                            col=cols,
                            axes=F, lwd=lwd,
                            xlab=NA, ylab=NA
                            #, useRaster=T # does not work through iy
                            )

            # add colorbar axis labels
            axis.args <- c(list(side=ifelse(horizontal, 1, 4),
                                #, mgp=c(3, 1, 0),
                                las=ifelse(horizontal, 0, 2),
                                at=colorbar_at,
                                labels=axis.labels,
                                lwd=0, lwd.ticks=lwd.ticks,
                                cex.axis=colorbar.cex), # *not* `colorbar.cex*cex_scale`: `axis()` (unlike `mtext()`) already multiplies `cex.axis` by the active `par("cex")`, which is `cex_scale` (set once after layout() above) -- multiplying it in here too double-applied `cex_scale` (as `cex_scale^2`), making these labels balloon on a large device
                           axis.args)
            if (!is.null(axis.args)) {
                if (verbose) message("do.call(\"axis\", axis.args) ...")
                do.call("axis", axis.args)
            }

            # add colorbar text
            #axis(4, at=axis.at, labels=axis.labels, las=2,
            #     lwd=0, lwd.ticks=lwd.ticks, cex.axis=1.5)
            legend.args <- list(text=as.expression(zlab),
                                side=ifelse(horizontal, 1, 4),
                                line=legend.line, cex=legend.cex*cex_scale) # `fields::image.plot()` draws this via its own internal `mtext()`, same `cex=` behavior as the xlab/ylab mtext() calls above -- pre-scale here since there's no `par("cex")` to rely on from outside
            #mtext(side=4, line=legend.line, text=zlab, cex=cex.axis)
            if (!is.null(legend.args)) {
                if (verbose) message("do.call(mtext, legend.args) ...")
                do.call(mtext, legend.args)
            }

        } # if horizontal or not

        box(lwd=lwd)
        #par(savepar)
    } # if !contour_only

    ## Save plot
    if (plot_type != "active") {
        if (verbose) message("save ", plotname, " ...")
        # `my_dev.off()` (myfunctions.r) also embeds fonts (pdf) and crops whitespace (mogrify -trim, png) --
        # use it when available (the normal case: plot.r always sources myfunctions.r before this file), a
        # plain `dev.off()` otherwise so this function still works with only itself sourced. Either way, a
        # caller that opened this device itself (`plot_type`="png"/"pdf") must NOT also call `my_dev.off()`/
        # `dev.off()` again afterwards -- the device is already closed by the time this function returns
        if (exists("my_dev.off", mode="function")) my_dev.off(plotname) else dev.off()
    }

    return(return_list)

} # function end

## https://stackoverflow.com/questions/30765866/get-margin-line-locations-in-log-space/30835971#30835971
line2user <- function(line, side) {
  lh <- par('cin')[2] * par('cex') * par('lheight')
  x_off <- diff(grconvertX(c(0, lh), 'inches', 'npc'))
  y_off <- diff(grconvertY(c(0, lh), 'inches', 'npc'))
  switch(side,
         `1` = grconvertY(-line * y_off, 'npc', 'user'),
         `2` = grconvertX(-line * x_off, 'npc', 'user'),
         `3` = grconvertY(1 + line * y_off, 'npc', 'user'),
         `4` = grconvertX(1 + line * x_off, 'npc', 'user'),
         stop("Side must be 1, 2, 3, or 4", call.=FALSE))
}

if (F) {
  ## from the image.plot help:
  # figs: matrix with 4 columns: each row describes a screen with
  # values for the left, right, bottom, and top of the screen (in
  # that order) in NDC units, that is 0 at the lower left corner
  # of the device surface, and 1 at the upper right corner.
  figs <- rbind(c(0, 1, 0.15, 1), # 1st subplot on top: map and colorbar
                c(0, 1, 0, 0.15)) # 2nd subplot below: boxplot

  # open the 2 screens
  split.screen(figs=figs)

  # activate 1st screen: map plot and colorbar
  screen(1)

  # increase lower margin of 1st. subplot for colorbar
  par(mar=c(8.1, 4.1, 4.1, 2.1)) # default: 5.1, 4.1, 4.1, 2.1

  plot(1)

  # activate 2nd screen: boxplot
  screen(2)

  # close screens
  close.screen(all=T)

  # save plot
  dev.off()

  # get coordinates of colorbar in user coordinates (from image.plot)
  old.par <- par(no.readonly=T)
  bigplot <- old.par$plt
  ndc_coords <- fields::imageplot.setup(add=T, legend.mar=distance_of_colorbar_from_mapplot,
                                        legend.width=legend.width, horizontal=T, bigplot=bigplot)
  # -> ndc = normalized device coordinates
  # -> other parameters of the image.plot(legend.only=T) call may need to handed to imageplot.setup()
  usr_coords <- grconvertX(ndc_coords$bigplot[1:2], from="ndc", to="user")
  usr_coords[3:4] <- grconvertY(ndc_coords$bigplot[3:4], from="ndc", to="user")
  message("bigplot:")
  message(usr_coords)
  rect(usr_coords[1], usr_coords[3], usr_coords[2], usr_coords[4], border="red", xpd=T)
  usr_coords <- grconvertX(ndc_coords$smallplot[1:2], from="ndc", to="user")
  usr_coords[3:4] <- grconvertY(ndc_coords$smallplot[3:4], from="ndc", to="user")
  rect(usr_coords[1], usr_coords[3], usr_coords[2], usr_coords[4], border="red", xpd=T)
  message("smallplot:")
  message(usr_coords)

} # split.screen!!!
