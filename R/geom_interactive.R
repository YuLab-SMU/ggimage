#' @title Create interactive image of ggimage 
#' @description
#' The geometry is based on `geom_image()`.
#' See the documentation for those functions for more details.
#' @param ... see also the parameters of `geom_image()` of `ggimage`
#' @export
#' @examples
#' \dontrun{
#' library("ggplot2")
#' library("ggimage")
#' library("ggiraph")
#' set.seed(2017-02-21)
#' d <- data.frame(x = rnorm(10),
#'                 y = rnorm(10),
#'                 image = sample(c("https://www.r-project.org/logo/Rlogo.png",
#'                                 "https://jeroenooms.github.io/images/frink.png"),
#'                               size=10, replace = TRUE)
#'                )
#' d$id <- sample(10)
#' p <- ggplot(d, aes(x, y)) + 
#'      geom_image_interactive(aes(image=image, tooltip = id, data_id = id))
#' girafe(ggobj = p)
#' }
geom_image_interactive <- function(...){
  # rlang::check_installed(c('ggiraph'), "for `geom_image_interactive()`.")
  layer_interactive(geom_image, interactive_geom = GeomInteractiveImage,...)
}


#' @title Create interactive phylopic of ggimage
#' @description
#' The geometry is based on `geom_phylopic()`.
#' See the documentation for those functions for more details.
#' @param ... see also the parameters of `geom_phylopic()` of `ggimage`
#' @export
geom_phylopic_interactive <- function(...){
  # rlang::check_installed(c('ggiraph'), "for `geom_phylopic_interactive()`.")
  layer_interactive(geom_phylopic, interactive_geom = GeomInteractiveImage,...)
}

# the internal functions of ggiraph

#' @import ggiraph
layer_interactive <- getFromNamespace("layer_interactive", "ggiraph")
add_default_interactive_aes <- getFromNamespace("add_default_interactive_aes", "ggiraph")
interactive_geom_parameters <- getFromNamespace("interactive_geom_parameters", "ggiraph")
interactive_geom_draw_key <- getFromNamespace("interactive_geom_draw_key", "ggiraph")
IPAR_NAMES <- getFromNamespace("IPAR_NAMES", "ggiraph")
add_interactive_attrs <- getFromNamespace("add_interactive_attrs", "ggiraph")


#' @title ggproto classes for ggiraph
#' @description
#' ggproto classes for ggiraph
#' @format NULL
#' @usage NULL
#' @importFrom ggplot2 ggproto
#' @export
GeomInteractiveImage <- ggproto(
  "GeomInteractiveImage",
  GeomImage,
  default_aes = add_default_interactive_aes(GeomImage),
  parameters = interactive_geom_parameters,
  draw_key = interactive_geom_draw_key,
  draw_panel = function(data, 
                        panel_params, 
                        coord,
                        by,
                        na.rm = FALSE, 
                        .fun = NULL,
                        image_fun = NULL, 
                        hjust = .5,
                        nudge_x = 0, 
                        nudge_y = 0,
                        asp = 1,
                        use_cache = TRUE,
                        width = NULL,
                        height = NULL,
                        .ipar = IPAR_NAMES
                        ){
    if (is.null(data) || nrow(data) == 0L) {
        return(zeroGrob())
    }
    if (!.check_ipar_params(data)){
        return(GeomImage$draw_panel(data, panel_params, coord, by, na.rm,
                                    .fun, image_fun, hjust, nudge_x, nudge_y,
                                    asp, use_cache, width, height)
        )
    }
    data <- GeomImage$make_image_data(data, panel_params, coord, .fun, nudge_x, nudge_y)
    if (is.null(data) || nrow(data) == 0L) {
        return(zeroGrob())
    }
    widths <- resolve_image_dimension(
      if ("width" %in% names(data)) data$width else NULL, width, nrow(data)
    )
    heights <- resolve_image_dimension(
      if ("height" %in% names(data)) data$height else NULL, height, nrow(data)
    )
    image_fun_key <- if (use_cache) image_fun_cache_key(image_fun) else NULL
    adjs <- GeomImage$build_adjust(data, panel_params, by, coord = coord, asp = asp)
    batch <- prepare_image_batch(
      img = data$image,
      colour = if ("colour" %in% names(data)) data$colour else NULL,
      opacity = if ("alpha" %in% names(data)) data$alpha else 1,
      angle = if ("angle" %in% names(data)) data$angle else 0,
      image_fun = image_fun,
      use_cache = use_cache,
      image_fun_key = image_fun_key,
      return_keys = TRUE
    )
    prepared_images <- batch$images
    batch_keys <- batch$keys
    raster_images <- new.env(hash = TRUE, parent = emptyenv())
    aspect_ratios <- new.env(hash = TRUE, parent = emptyenv())
    grobs <- lapply(seq_len(nrow(data)), function(i){
         prepared_image <- prepared_images[[i]]
         raster_image <- prepared_image
         prep_ar <- NA_real_
         if (!is.null(prepared_image) &&
             methods::is(prepared_image, "magick-image")) {
           rkey <- batch_keys[[i]]
           if (exists(rkey, envir = aspect_ratios, inherits = FALSE)) {
             prep_ar <- get(rkey, envir = aspect_ratios, inherits = FALSE)
           } else {
             prep_ar <- getAR2(prepared_image)
             assign(rkey, prep_ar, envir = aspect_ratios)
           }
           if (!is.na(data$size[i]) && data$size[i] != Inf) {
             if (exists(rkey, envir = raster_images, inherits = FALSE)) {
               raster_image <- get(rkey, envir = raster_images, inherits = FALSE)
             } else {
               raster_image <- as.raster(prepared_image)
               assign(rkey, raster_image, envir = raster_images)
             }
           }
         }
         gb <- imageGrob(x = data$x[i],
                   y = data$y[i],
                   size = data$size[i],
                   img = image_at(data$image, i),
                   colour = data$colour[i],
                   opacity = data$alpha[i],
                   angle = data$angle[i],
                   adj = adjs[i],
                   image_fun = image_fun,
                   image_fun_key = image_fun_key,
                   hjust = hjust,
                   by = by,
                   asp = asp,
                   use_cache = use_cache,
                   width = widths[i],
                   height = heights[i],
                   prepared_image = prepared_image,
                   prepared = TRUE,
                   prepared_raster = raster_image,
                   prepared_ar = prep_ar
         )
         gb <- add_interactive_attrs(gb, data[i,], ipar=.ipar)
         return(gb)
        })
    ggname("geom_image_interactive", gTree(children = do.call(gList, grobs)))    
  }
)

.check_ipar_params <- function(x){
  any(colnames(x) %in% IPAR_NAMES)
}
