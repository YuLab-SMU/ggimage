##' set background for ggplot
##'
##'
##' @title ggbackground
##' @param gg gg object
##' @param background background image
##' @param ... additional parameter to manipulate background image, see also geom_image
##' @return gg object, with the background as its first layer. The layer sits on
##' one of the observations the plot already has, so it does not widen the axis
##' ranges and needs no continuous axis. The observation is taken from the
##' plot-level `aes()`, or from the first layer that maps `x` and `y`.
##' @importFrom ggplot2 ggplot
##' @export
##' @author guangchuang yu
ggbackground <- function(gg, background, ...) {
    ## Add an isolated image layer as the first layer instead of wrapping `gg`
    ## in an annotation_custom grob.  Wrapping replaces the plot's coordinate
    ## system with the helper plot's 0:1 ranges, so annotations added after
    ## ggbackground() can be transformed to the wrong position (or clipped).
    ##
    ## The layer must not inherit the plot's global aesthetics: a mapping such
    ## as colour/alpha would otherwise be applied to the background once per
    ## observation and could tint or duplicate the image.
    orig_labs <- tryCatch(ggplot2::get_labs(gg), error = function(e) gg$labels)
    anchor <- ggbackground_anchor(gg)
    background_layer <- geom_image(
        data = anchor$data,
        mapping = anchor$mapping,
        inherit.aes = FALSE,
        image = background,
        size = Inf,
        ...
    )
    gg$layers <- c(list(background_layer), gg$layers)
    if (is.null(gg$labels$x) && !is.null(orig_labs$x)) {
        gg$labels$x <- orig_labs$x
    }
    if (is.null(gg$labels$y) && !is.null(orig_labs$y)) {
        gg$labels$y <- orig_labs$y
    }
    gg
}

## The image fills the panel in npc and its x/y are never read -- with
## `size = Inf`, `imageGrob()` replaces them with the panel centre, so only the
## training of the scales depends on the values -- but the layer still needs one
## row (or one row per facet panel when faceted), and those rows train the
## scales: fixed values can extend the panel range and cannot be mapped onto a
## discrete axis at all, while omitting facet columns on a `scales = "free"`
## faceted plot would inject panel 1's point into every other panel.
ggbackground_anchor <- function(gg) {
    is_faceted <- !is.null(gg$facet) && !inherits(gg$facet, "FacetNull")
    facet_quos <- if (is_faceted) {
        c(gg$facet$params$facets, gg$facet$params$rows, gg$facet$params$cols)
    } else {
        list()
    }

    pairs <- c(
        list(list(mapping = gg$mapping, data = gg$data)),
        lapply(gg$layers, function(l) {
            l_map <- if (is.null(l$mapping)) gg$mapping else utils::modifyList(as.list(gg$mapping %||% list()), as.list(l$mapping))
            l_dat <- if (is.data.frame(l$data)) l$data else gg$data
            list(mapping = l_map, data = l_dat)
        })
    )
    all_candidates <- Filter(function(d) is.data.frame(d) && nrow(d) > 0L,
                             c(list(gg$data), lapply(gg$layers, function(l) l$data)))

    try_resolve <- function(mapping, candidate) {
        if (is.null(mapping) || is.null(mapping$x) || is.null(mapping$y)) return(NULL)
        if (!is.data.frame(candidate) || nrow(candidate) == 0L) return(NULL)

        x_col <- tryCatch(rlang::eval_tidy(mapping$x, candidate), error = function(e) NULL)
        y_col <- tryCatch(rlang::eval_tidy(mapping$y, candidate), error = function(e) NULL)
        if (is.null(x_col) || is.null(y_col)) return(NULL)
        x_col <- rep(x_col, length.out = nrow(candidate))
        y_col <- rep(y_col, length.out = nrow(candidate))
        valid <- !is.na(x_col) & !is.na(y_col)
        if (!any(valid)) return(NULL)

        if (!is_faceted || length(facet_quos) == 0L) {
            idx <- which(valid)[[1L]]
            return(list(
                data = data.frame(x = x_col[idx], y = y_col[idx]),
                mapping = ggplot2::aes(x = !!rlang::sym("x"), y = !!rlang::sym("y"))
            ))
        }

        ## Evaluate facet quosures (handles both plain columns and expressions
        ## like `~ factor(cyl, levels = ...)`), selecting 1 valid row per facet group
        f_vals <- lapply(facet_quos, function(fq) {
            tryCatch(rlang::eval_tidy(fq, candidate), error = function(e) NULL)
        })
        if (any(vapply(f_vals, is.null, logical(1)))) {
            idx <- which(valid)[[1L]]
        } else {
            f_keys <- do.call(paste, c(lapply(f_vals, function(v) rep(as.character(v), length.out = nrow(candidate))), list(sep = "\r")))
            valid_idx <- which(valid)
            idx <- valid_idx[!duplicated(f_keys[valid_idx])]
        }

        keep_cols <- names(candidate)[!vapply(candidate, is.list, logical(1))]
        out_df <- as.data.frame(candidate[idx, keep_cols, drop = FALSE], stringsAsFactors = FALSE)
        out_df[[".ggbg_x"]] <- x_col[idx]
        out_df[[".ggbg_y"]] <- y_col[idx]
        rownames(out_df) <- NULL
        list(
            data = out_df,
            mapping = ggplot2::aes(x = !!rlang::sym(".ggbg_x"), y = !!rlang::sym(".ggbg_y"))
        )
    }

    for (pr in pairs) {
        res <- try_resolve(pr$mapping, pr$data)
        if (!is.null(res)) return(res)
        for (cand in all_candidates) {
            res <- try_resolve(pr$mapping, cand)
            if (!is.null(res)) return(res)
        }
    }

    ## nothing usable was found: keep the historical data point so that a plot
    ## without any x/y mapping still draws its background
    list(
        data = data.frame(x = 0.5, y = 0.5),
        mapping = ggplot2::aes(x = !!rlang::sym("x"), y = !!rlang::sym("y"))
    )
}
