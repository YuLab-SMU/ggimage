## Convert only stable, local subview objects. Functions/formulas and other
## classes may have side effects when printed, so leave those uncached.
.subview_cache_key <- function(subview) {
    if (!inherits(subview, c("grob", "ggplot", "magick-image"))) {
        return(NULL)
    }
    if (inherits(subview, "magick-image")) {
        ## digest() of an image object hashes its pointer, not its pixels
        key <- magick_image_key(subview)
        if (is.null(key)) return(NULL)
        return(paste0("magick-image|", key))
    }
    tryCatch(
        paste(class(subview)[[1L]], digest(subview), sep = "|"),
        error = function(e) NULL
    )
}

.subview_grob_memo <- function(converter = as.grob) {
    cache <- new.env(parent = emptyenv())

    function(subview) {
        key <- .subview_cache_key(subview)
        if (!is.null(key) && exists(key, envir = cache, inherits = FALSE)) {
            return(get(key, envir = cache, inherits = FALSE))
        }

        grob <- converter(subview)
        if (!is.null(key)) {
            assign(key, grob, envir = cache)
        }
        grob
    }
}

##' subview geom
##'
##'
##' @title geom_subview
##' @param mapping aes mapping, requires 'x', 'y' and 'subview'
##' @param data data frame
##' @param width width
##' @param height height
##' @param x x position of subview. This parameter works if mapping and data is not provided
##' @param y y position of subview. This parameter works if mapping and data is not provided
##' @param subview subview to plot, if not provided in data and specify by mapping
##' @return layer
##' @details
##' Subviews can be placed in three ways.  The positions and the subviews may be
##' taken from the plot's own mapping, the usual 'ggplot2' idiom:
##'
##' ```
##' ggplot(df, aes(x, y, subview = pie)) + geom_subview()
##' ggplot(df, aes(x, y)) + geom_subview(aes(subview = pie))
##' ```
##'
##' They may also all be given to the layer, with the positions and the subviews
##' taken from its own data:
##'
##' ```
##' geom_subview(aes(x = x, y = y, subview = pie, width = width, height = width),
##'              data = df)
##' ```
##'
##' For one or more subviews given by position, the first argument is read as the
##' subview rather than as a mapping:
##'
##' ```
##' geom_subview(legend, x = 10, y = 50)
##' geom_subview(df$pie, df$x, df$y, width = df$width, height = df$height)
##' ```
##'
##' A `geom_subview()` whose aesthetics are not all supplied by its own arguments
##' is resolved when it is added to a plot, so that an `x`, `y` or `subview`
##' inherited from `ggplot()` can be seen; what is missing from both places is
##' reported then, at the `+`, with the same message.
##'
##' @importFrom ggplot2 ggplot_add
##' @importFrom tibble as_tibble
##' @importFrom tibble tibble
##' @importFrom ggplotify as.grob
##' @importFrom ggfun get_aes_var
## @importFrom grid convertUnit
## @importFrom grid viewport
## @importFrom grid pushViewport
##' @export
##' @author guangchuang yu

geom_subview <- function(mapping = NULL, data = NULL, width=.1, height=.1, x = NULL, y = NULL, subview = NULL) {
    if (!is.null(mapping) && !inherits(mapping, c("uneval", "ggplot2::mapping"))) {
        ## Before the `aes` mapping was supported, the first argument of
        ## geom_subview() was the subview itself:
        ##     geom_subview(subview, x, y, width = , height = )
        ## That form is still the natural one to reach for, and passing a
        ## subview there used to fail with a message that never mentioned the
        ## subview, so keep reading the first argument that way.
        if (!is.null(data) && !is.atomic(data)) {
            stop("the first argument of geom_subview() is `mapping`, but it ",
                 "does not look like an aes() mapping.\n",
                 "  * subviews by position: ",
                 "geom_subview(subview, x, y, width = , height = )\n",
                 "  * with a mapping: ",
                 "geom_subview(aes(x = x, y = y, subview = subview), data = data)",
                 call. = FALSE)
        }
        subview <- mapping
        mapping <- NULL
        if (!is.null(data)) {
            ## the subview was followed by the x and then the y values
            if (!is.null(x)) {
                y <- x
            } else if (is.null(y) && !missing(width)) {
                ## geom_subview(subview, x, y): with nothing named, the third
                ## positional argument lands on `width`, so `y` is there and
                ## `width` goes back to its default (mirrors the signature).
                y <- width
                width <- .1
            }
            x <- data
        }
        data <- NULL
    }

    ## The annotations this layer builds carry their geometry as fixed numbers,
    ## so every aesthetic must be known before they can be made.  Positions or
    ## a subview taken from `ggplot()`'s own mapping -- or data taken from
    ## `ggplot()`'s own data -- cannot be seen yet: `+` hands the layer
    ## `mapping = NULL` and the plot supplies it afterwards.  Defer exactly then.
    mapping_list <- if (is.null(mapping)) NULL else as.list(mapping)
    given <- function(aes_name, arg) {
        (!is.null(mapping_list) && !is.null(mapping_list[[aes_name]])) ||
            !is.null(arg)
    }
    needs_plot <- !given("x", x) || !given("y", y) || !given("subview", subview) ||
        (!is.null(mapping_list) && is.null(data))
    if (needs_plot) {
        return(structure(
            list(mapping = mapping, data = data, x = x, y = y,
                 subview = subview, width = width, height = height),
            class = "subview"))
    }

    .subview_layers(mapping, data, x = x, y = y, subview = subview,
                    width = width, height = height)
}

##' @method ggplot_add subview
##' @export
ggplot_add.subview <- function(object, plot, object_name, ...) {
    layers <- .subview_layers(
        object$mapping, object$data,
        x = object$x, y = object$y, subview = object$subview,
        width = object$width, height = object$height,
        plot_data = plot$data, plot_mapping = plot$mapping)
    if (length(layers) == 0L) {
        return(plot)
    }
    plot$layers <- c(plot$layers, layers)
    plot
}

## A deferred geom_subview() is not a layer until it is added to a plot, and a
## bare list would print as one.  Say what it is instead.
##' @method print subview
##' @export
print.subview <- function(x, ...) {
    stop("geom_subview() is waiting for the plot it is added to: it takes ",
         "x, y or subview from the plot's own mapping or data, which only ",
         "exist once it is used with +.", call. = FALSE)
}

.eval_subview_aes <- function(quo_or_expr, data) {
    if (rlang::is_quosure(quo_or_expr)) {
        return(rlang::eval_tidy(quo_or_expr, data))
    }
    sym_name <- ggfun::get_aes_var(list(v = quo_or_expr), "v")
    if (!is.null(sym_name) && sym_name %in% names(data)) {
        return(data[[sym_name]])
    }
    rlang::eval_tidy(quo_or_expr, data)
}

.subview_annotation_id <- local({
    i <- 0L
    function() {
        i <<- i + 1L
        i
    }
})

##' @importFrom ggplot2 GeomCustomAnn StatIdentity PositionIdentity zeroGrob
GeomSubviewAnn <- ggproto("GeomSubviewAnn", ggplot2::GeomCustomAnn,
    draw_panel = function(data, panel_params, coord, grob,
                          xmin, xmax, ymin, ymax,
                          x_orig = NULL, y_orig = NULL,
                          width = NULL, height = NULL) {
        if (is.null(data) || nrow(data) == 0L || is.null(grob) ||
            inherits(grob, "zeroGrob")) {
            return(ggplot2::zeroGrob())
        }
        if (!inherits(coord, "CoordCartesian")) {
            stop("geom_subview() only works with Cartesian coordinates.", call. = FALSE)
        }

        pp_x_sc <- if (!is.null(panel_params$x)) panel_params$x$scale else NULL
        pp_y_sc <- if (!is.null(panel_params$y)) panel_params$y$scale else NULL
        swapped <- (!is.null(pp_x_sc) && "y" %in% pp_x_sc$aesthetics) ||
                   inherits(coord, "CoordFlip")
        x_scale <- if (swapped) pp_y_sc else pp_x_sc
        y_scale <- if (swapped) pp_x_sc else pp_y_sc

        resolve_axis <- function(scale_obj, orig_val, span, lo_num, hi_num) {
            if (length(span) != 1L || !is.finite(span) || span <= 0) {
                return(c(NA_real_, NA_real_))
            }
            if (!is.null(scale_obj) && scale_obj$is_discrete()) {
                if (is.null(orig_val) || length(orig_val) == 0L || is.na(orig_val)) {
                    return(c(NA_real_, NA_real_))
                }
                if (is.factor(orig_val)) orig_val <- as.character(orig_val)
                center <- if (is.numeric(orig_val)) {
                    as.numeric(orig_val)
                } else {
                    as.numeric(scale_obj$map(orig_val))
                }
                return(c(center - span / 2, center + span / 2))
            }
            if (!is.null(scale_obj) && !is.null(orig_val) &&
                length(orig_val) == 1L && !is.na(orig_val)) {
                lo_raw <- tryCatch(orig_val - span / 2, error = function(e) NA_real_)
                hi_raw <- tryCatch(orig_val + span / 2, error = function(e) NA_real_)
                t_lo <- suppressWarnings(tryCatch(as.numeric(scale_obj$transform(lo_raw)),
                                                  error = function(e) NA_real_))
                t_hi <- suppressWarnings(tryCatch(as.numeric(scale_obj$transform(hi_raw)),
                                                  error = function(e) NA_real_))
                if (length(t_lo) == 1L && is.finite(t_lo) &&
                    length(t_hi) == 1L && is.finite(t_hi)) {
                    return(c(t_lo, t_hi))
                }
                t_c <- suppressWarnings(tryCatch(as.numeric(scale_obj$transform(orig_val)),
                                                 error = function(e) NA_real_))
                if (length(t_c) == 1L && is.finite(t_c)) {
                    return(c(t_c - span / 2, t_c + span / 2))
                }
                return(c(NA_real_, NA_real_))
            }
            c(lo_num, hi_num)
        }

        xr <- resolve_axis(x_scale, x_orig, width, xmin, xmax)
        yr <- resolve_axis(y_scale, y_orig, height, ymin, ymax)
        if (any(!is.finite(c(xr, yr)))) {
            return(ggplot2::zeroGrob())
        }

        pts <- coord$transform(data.frame(x = xr, y = yr), panel_params)
        rx <- range(pts$x, na.rm = TRUE)
        ry <- range(pts$y, na.rm = TRUE)
        if (any(!is.finite(c(rx, ry)))) {
            return(ggplot2::zeroGrob())
        }

        vp <- grid::viewport(
            x = mean(rx), y = mean(ry),
            width = diff(rx), height = diff(ry),
            just = c("center", "center")
        )
        grid::editGrob(grob, vp = vp,
                       name = paste(grob$name, .subview_annotation_id()))
    }
)

## Build the annotation layers once the aesthetics are known.  The layer's own
## mapping wins over the plot's, and its own data over the plot's; the errors
## name the same missing aesthetic whenever it is missing from both.
.subview_layers <- function(mapping, data, x, y, subview, width, height,
                            plot_data = NULL, plot_mapping = NULL) {
    if (is.null(mapping)) {
        mapping <- plot_mapping
    } else {
        mapping <- as.list(mapping)
        if (!is.null(plot_mapping)) {
            for (name in names(plot_mapping)) {
                if (is.null(mapping[[name]])) mapping[[name]] <- plot_mapping[[name]]
            }
        }
    }
    ## an empty ggplot() carries `waiver()` as its data, not a missing value
    if (inherits(plot_data, "waiver")) {
        plot_data <- NULL
    }
    if (is.null(data) && !is.null(plot_data)) {
        data <- plot_data
    }

    if (is.null(data)) {
        n_pos <- max(length(x), length(y), 0L)
        if (n_pos == 0L && !is.null(x) && !is.null(y)) {
            data <- tibble(x = numeric(0), y = numeric(0))
        } else {
            data <- tibble(x = x, y = y)
        }
    } else if (!inherits(data, 'tbl')) {
        data <- as_tibble(data)
    }

    if (is.null(mapping)) {
        mapping <- aes(x = x, y = y)
    }
    mapping <- as.list(mapping)
    if (is.null(mapping$x)) {
        stop("geom_subview() needs an `x` aesthetic.\n",
             "  * ggplot(data, aes(x, y, subview = subview)) + geom_subview()\n",
             "  * geom_subview(aes(x = x, y = y, subview = subview), data = data)\n",
             "  * geom_subview(subview = subview, x = x, y = y)",
             call. = FALSE)
    }
    if (is.null(mapping$y)) {
        stop("geom_subview() needs a `y` aesthetic.\n",
             "  * ggplot(data, aes(x, y, subview = subview)) + geom_subview()\n",
             "  * geom_subview(aes(x = x, y = y, subview = subview), data = data)\n",
             "  * geom_subview(subview = subview, x = x, y = y)",
             call. = FALSE)
    }
    if (is.null(mapping$subview) && is.null(subview)) {
        stop("geom_subview() needs a subview.\n",
             "  * ggplot(data, aes(x, y, subview = subview)) + geom_subview()\n",
             "  * geom_subview(aes(x = x, y = y, subview = subview), data = data)\n",
             "  * geom_subview(subview = subview, x = x, y = y)",
             call. = FALSE)
    }

    n_rows <- nrow(data)
    if (n_rows == 0L) {
        return(list())
    }

    if (is.null(mapping$subview)) {
        if (!is.list(subview) || inherits(subview, c("grob", "ggplot", "magick-image"))) {
            subview <- list(subview)
        }
        sv_list <- rep(subview, length.out = n_rows)
    } else {
        sv_raw <- .eval_subview_aes(mapping$subview, data)
        if (!is.list(sv_raw) || inherits(sv_raw, c("grob", "ggplot", "magick-image"))) {
            sv_raw <- as.list(sv_raw)
        }
        sv_list <- rep(sv_raw, length.out = n_rows)
    }

    x_vals <- rep(.eval_subview_aes(mapping$x, data), length.out = n_rows)
    y_vals <- rep(.eval_subview_aes(mapping$y, data), length.out = n_rows)

    w_vals <- if (is.null(mapping$width)) {
        rep(as.numeric(width), length.out = n_rows)
    } else {
        rep(as.numeric(.eval_subview_aes(mapping$width, data)), length.out = n_rows)
    }

    h_vals <- if (is.null(mapping$height)) {
        rep(as.numeric(height), length.out = n_rows)
    } else {
        rep(as.numeric(.eval_subview_aes(mapping$height, data)), length.out = n_rows)
    }

    is_num_like <- function(v) is.numeric(v) || inherits(v, c("Date", "POSIXt"))
    xmin_vec <- if (is_num_like(x_vals)) as.numeric(x_vals) - w_vals / 2 else rep(NA_real_, n_rows)
    xmax_vec <- if (is_num_like(x_vals)) as.numeric(x_vals) + w_vals / 2 else rep(NA_real_, n_rows)
    ymin_vec <- if (is_num_like(y_vals)) as.numeric(y_vals) - h_vals / 2 else rep(NA_real_, n_rows)
    ymax_vec <- if (is_num_like(y_vals)) as.numeric(y_vals) + h_vals / 2 else rep(NA_real_, n_rows)

    ## Preserve non-list columns on each 1-row layer frame so FacetWrap and
    ## FacetGrid (including computed facet expressions) route each subview only
    ## to its own panel instead of duplicating across all panels.
    keep_cols <- names(data)[!vapply(data, is.list, logical(1))]
    base_df <- if (length(keep_cols) > 0L) {
        as.data.frame(data[, keep_cols, drop = FALSE], stringsAsFactors = FALSE)
    } else {
        data.frame(.subview_row = seq_len(n_rows))
    }

    grob_for_subview <- .subview_grob_memo()
    lapply(seq_len(n_rows), function(i) {
        sv_i <- sv_list[[i]]
        xi <- x_vals[i]
        yi <- y_vals[i]
        wi <- w_vals[i]
        hi <- h_vals[i]
        invalid_geom <- is.null(sv_i) || is.na(xi) || is.na(yi) ||
            !is.finite(wi) || wi <= 0 || !is.finite(hi) || hi <= 0
        grob_i <- if (invalid_geom) ggplot2::zeroGrob() else grob_for_subview(sv_i)
        ggplot2::layer(
            geom = GeomSubviewAnn,
            stat = ggplot2::StatIdentity,
            data = base_df[i, , drop = FALSE],
            mapping = NULL,
            position = ggplot2::PositionIdentity,
            show.legend = FALSE,
            inherit.aes = FALSE,
            params = list(
                grob = grob_i,
                xmin = xmin_vec[i],
                xmax = xmax_vec[i],
                ymin = ymin_vec[i],
                ymax = ymax_vec[i],
                x_orig = xi,
                y_orig = yi,
                width = wi,
                height = hi
            )
        )
    })
}


unit <- grid::unit

