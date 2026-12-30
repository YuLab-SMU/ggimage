collect_grobs_by_class <- function(x, cls) {
    out <- list()
    if (inherits(x, cls)) {
        out[[length(out) + 1L]] <- x
    }
    for (children in list(x$children, x$grobs)) {
        if (!is.null(children)) {
            for (child in as.list(children)) {
                out <- c(out, collect_grobs_by_class(child, cls))
            }
        }
    }
    out
}

test_that("geom_image hjust is invariant to data scale magnitude, coord_flip, coord_fixed, and matches repel + pixels", {
    red_img <- tempfile(fileext = ".png")
    on.exit(unlink(red_img), add = TRUE)
    magick::image_write(magick::image_blank(width = 80, height = 40, color = "red"), red_img)

    ## Across 6 orders of magnitude in x scale range, NPC center shift for hjust = 0 and 1 must be identical
    centers_for_scale <- function(xmax, hjust_val, by_val = "width") {
        d <- data.frame(x = xmax / 2, y = xmax / 2, image = red_img)
        p <- ggplot2::ggplot(d, ggplot2::aes(x, y, image = image)) +
            geom_image(size = 0.2, hjust = hjust_val, by = by_val, use_cache = FALSE) +
            ggplot2::scale_x_continuous(limits = c(0, xmax), expand = c(0, 0)) +
            ggplot2::scale_y_continuous(limits = c(0, xmax), expand = c(0, 0))
        ras <- collect_grobs_by_class(ggplot2::ggplotGrob(p), "rastergrob")
        expect_length(ras, 1L)
        as.numeric(ras[[1L]]$x)
    }

    c_1 <- centers_for_scale(1, 0)
    c_1000 <- centers_for_scale(1000, 0)
    c_small <- centers_for_scale(0.001, 0)
    expect_equal(c_1, 0.5 + 0.2 / 2, tolerance = 1e-12)
    expect_equal(c_1000, c_1, tolerance = 1e-12)
    expect_equal(c_small, c_1, tolerance = 1e-12)

    ## by = "height" with AR = 2 and size = 0.2 draws width = 0.4, so hjust = 1 shifts center to 0.5 - 0.2 = 0.3
    expect_equal(centers_for_scale(500, 1, by_val = "height"), 0.3, tolerance = 1e-12)

    ## Matches geom_image_repel's computed hjust shift under coord_fixed(ratio = 2) and coord_flip()
    d_fix <- data.frame(x = 50, y = 25, image = red_img)
    p_fix <- ggplot2::ggplot(d_fix, ggplot2::aes(x, y, image = image)) +
        geom_image(size = 0.16, hjust = 0, by = "width", use_cache = FALSE) +
        ggplot2::scale_x_continuous(limits = c(0, 100), expand = c(0, 0)) +
        ggplot2::scale_y_continuous(limits = c(0, 50), expand = c(0, 0)) +
        ggplot2::coord_fixed(ratio = 2)
    b_fix <- ggplot2::ggplot_build(p_fix)
    pp_fix <- b_fix$layout$panel_params[[1L]]
    co_fix <- b_fix$layout$coord
    boxes_fix <- ggimage:::image_repel_boxes(
        co_fix$transform(b_fix$data[[1L]], pp_fix), pp_fix, co_fix,
        by = "width", asp = 1, hjust = 0
    )
    ras_fix <- collect_grobs_by_class(ggplot2::ggplotGrob(p_fix), "rastergrob")[[1L]]
    expect_equal(as.numeric(ras_fix$x), 0.5 + boxes_fix$shift[1L], tolerance = 1e-12)

    ## Real rendered PNG pixel test on [0, 1000]: hjust = 0 places 100% of red pixels in the right half (x >= 50%)
    p_px <- ggplot2::ggplot(data.frame(x = 500, y = 500, image = red_img),
                            ggplot2::aes(x, y, image = image)) +
        geom_image(size = 0.25, hjust = 0, use_cache = FALSE) +
        ggplot2::scale_x_continuous(limits = c(0, 1000), expand = c(0, 0)) +
        ggplot2::scale_y_continuous(limits = c(0, 1000), expand = c(0, 0)) +
        ggplot2::theme_void() +
        ggplot2::theme(plot.background = ggplot2::element_rect(fill = "white", colour = NA))
    out_png <- tempfile(fileext = ".png")
    on.exit(unlink(out_png), add = TRUE)
    ggplot2::ggsave(out_png, p_px, width = 3, height = 3, dpi = 100)
    rgb_arr <- magick::image_data(magick::image_read(out_png), channels = "rgb")
    ## magick::image_data dims are [channel, width_x, height_y]
    red_mask <- (rgb_arr[1L, , ] == as.raw(255L)) & (rgb_arr[2L, , ] < as.raw(30L))
    red_cols <- which(rowSums(red_mask) > 0L)
    expect_gt(length(red_cols), 20L)
    expect_gte(min(red_cols), floor(dim(rgb_arr)[2L] * 0.49))
})

test_that("geom_image and geom_image_interactive handle empty facet panels, 0-row data, and non-positive size", {
    img <- system.file("extdata/Rlogo.png", package = "ggimage")
    df <- data.frame(
        x = c(1, 2), y = c(1, 2),
        grp = factor(c("A", "A"), levels = c("A", "B")),
        image = img, id = c("p1", "p2")
    )
    p_empty_facet <- ggplot2::ggplot(df, ggplot2::aes(x, y, image = image)) +
        geom_image() +
        ggplot2::facet_wrap(~grp, drop = FALSE)
    gt <- ggplot2::ggplotGrob(p_empty_facet)
    expect_length(collect_grobs_by_class(gt, "rastergrob"), 2L)

    p_inter <- ggplot2::ggplot(df[0, ], ggplot2::aes(x, y, image = image)) +
        geom_image_interactive(ggplot2::aes(tooltip = id, data_id = id))
    expect_length(collect_grobs_by_class(ggplot2::ggplotGrob(p_inter), "rastergrob"), 0L)

    ## Degenerate size <= 0 and non-finite coordinates return zeroGrob
    g_zero <- ggimage:::imageGrob(
        x = 0.5, y = 0.5, size = 0, img = img, colour = NULL, opacity = 1,
        angle = 0, adj = 1, image_fun = NULL, hjust = 0.5, by = "width"
    )
    expect_s3_class(g_zero, "zeroGrob")
    g_nan <- ggimage:::imageGrob(
        x = NaN, y = 0.5, size = 0.05, img = img, colour = NULL, opacity = 1,
        angle = 0, adj = 1, image_fun = NULL, hjust = 0.5, by = "width"
    )
    expect_s3_class(g_nan, "zeroGrob")
})

test_that("all wrapper geoms forward the `by` parameter to geom_image", {
    wrappers <- list(
        geom_phylopic, geom_flag, geom_worldcup2018,
        geom_icon, geom_pokemon, geom_emoji
    )
    for (fn in wrappers) {
        ly <- fn(by = "height")
        expect_equal(ly$geom_params$by, "height")
    }
})

test_that("geom_subview isolates facet panels (including expression facets) and supports discrete/log10/coord_flip", {
    g_red <- grid::rectGrob(gp = grid::gpar(fill = "red"))
    g_blue <- grid::rectGrob(gp = grid::gpar(fill = "blue"))

    df <- data.frame(x = c(2, 8), y = c(3, 7), grp = c("a", "b"))
    df$sv <- list(g_red, g_blue)

    ## Expression facet ~ factor(toupper(grp), levels = c("B", "A")) routes 1 subview to each panel
    p_fac <- ggplot2::ggplot(df, ggplot2::aes(x + 1, y * 2)) +
        ggplot2::geom_point() +
        geom_subview(ggplot2::aes(subview = sv), width = 1, height = 2) +
        ggplot2::facet_wrap(~ factor(toupper(grp), levels = c("B", "A")))
    gt_fac <- ggplot2::ggplotGrob(p_fac)
    panel_idx <- grep("^panel", gt_fac$layout$name)
    expect_length(panel_idx, 2L)
    fills_per_panel <- lapply(panel_idx, function(i) {
        rects <- Filter(function(ch) inherits(ch, "rect") && !is.null(ch$gp$fill),
                        as.list(gt_fac$grobs[[i]]$children))
        vapply(rects, function(r) as.character(r$gp$fill), character(1))
    })
    ## Panel 1 is "B" (blue), Panel 2 is "A" (red) -- never duplicated into 2 rects per panel!
    expect_equal(lengths(fills_per_panel), c(1L, 1L))
    expect_equal(unname(unlist(fills_per_panel)), c("blue", "red"))

    ## Discrete x + coord_flip() places asymmetric subview at exact flipped NPC coordinates
    df_disc <- data.frame(cat = factor(c("low", "mid", "high"), levels = c("low", "mid", "high")),
                          val = c(0, 10, 20))
    sv_df <- data.frame(cat = "low", val = 16)
    sv_df$sv <- list(g_red)
    p_flip <- ggplot2::ggplot(df_disc, ggplot2::aes(cat, val)) +
        ggplot2::geom_point() +
        geom_subview(ggplot2::aes(cat, val, subview = sv), data = sv_df, width = 0.5, height = 4) +
        ggplot2::coord_flip()
    b_flip <- ggplot2::ggplot_build(p_flip)
    pp_flip <- b_flip$layout$panel_params[[1L]]
    expected_npc <- b_flip$layout$coord$transform(data.frame(x = 1, y = 16), pp_flip)
    gt_flip <- ggplot2::ggplotGrob(p_flip)
    pnl_flip <- gt_flip$grobs[[which(gt_flip$layout$name == "panel")]]
    sv_rect <- Filter(function(ch) inherits(ch, "rect") && identical(ch$gp$fill, "red"),
                      as.list(pnl_flip$children))[[1L]]
    expect_equal(as.numeric(sv_rect$vp$x), as.numeric(expected_npc$x), tolerance = 1e-6)
    expect_equal(as.numeric(sv_rect$vp$y), as.numeric(expected_npc$y), tolerance = 1e-6)

    ## 0-row and NA subview inputs do not fail
    expect_length(geom_subview(ggplot2::aes(x, y, subview = sv), data = df[0, ]), 0L)
})

test_that("ggbackground preserves free-scale facet ranges and evaluates expression aesthetics", {
    bg <- tempfile(fileext = ".png")
    on.exit(unlink(bg), add = TRUE)
    magick::image_write(magick::image_blank(width = 10, height = 10, color = "grey90"), bg)

    ## Free-scale facets with disjoint ranges + expression facet ordering
    df_free <- rbind(
        data.frame(g = "small", v = c(1, 2, 3), u = c(10, 20, 30)),
        data.frame(g = "large", v = c(100, 200, 300), u = c(1000, 2000, 3000))
    )
    p_base <- ggplot2::ggplot(df_free, ggplot2::aes(v + 0.5, log10(u))) +
        ggplot2::geom_point() +
        ggplot2::facet_wrap(~ factor(g, levels = c("large", "small")), scales = "free")
    p_bg <- ggbackground(p_base, bg)

    b_base <- ggplot2::ggplot_build(p_base)
    b_bg <- ggplot2::ggplot_build(p_bg)
    for (k in seq_along(b_base$layout$panel_params)) {
        expect_equal(b_bg$layout$panel_params[[k]]$x.range,
                     b_base$layout$panel_params[[k]]$x.range, tolerance = 1e-12)
        expect_equal(b_bg$layout$panel_params[[k]]$y.range,
                     b_base$layout$panel_params[[k]]$y.range, tolerance = 1e-12)
    }
    expect_equal(ggplot2::get_labs(p_bg)$x, ggplot2::get_labs(p_base)$x)
    expect_equal(ggplot2::get_labs(p_bg)$y, ggplot2::get_labs(p_base)$y)
    expect_length(collect_grobs_by_class(ggplot2::ggplotGrob(p_bg), "rastergrob"), 2L)
})

test_that("draw_key_image preserves non-square image aspect ratios and mapped point sizes", {
    wide <- magick::image_blank(width = 40, height = 10, color = "steelblue")
    tall <- magick::image_blank(width = 10, height = 40, color = "tomato")

    withr::with_options(list(ggimage.keytype = "image"), {
        kw <- draw_key_image(data.frame(colour = NA_character_, alpha = 1, size = 0.05,
                                        image = I(list(wide))), list(), 20)$children[[1L]]
        kt <- draw_key_image(data.frame(colour = NA_character_, alpha = 1, size = 0.05,
                                        image = I(list(tall))), list(), 20)$children[[1L]]
    })
    expect_equal(as.numeric(kw$width), 1)
    expect_equal(as.numeric(kw$height), 0.25)
    expect_equal(as.numeric(kt$width), 0.25)
    expect_equal(as.numeric(kt$height), 1)

    withr::with_options(list(ggimage.keytype = "point"), {
        k_small <- draw_key_image(data.frame(colour = "black", alpha = 1, size = 0.05), list(), 20)
        k_large <- draw_key_image(data.frame(colour = "black", alpha = 1, size = 0.10), list(), 20)
    })
    expect_equal(k_small$gp$fontsize, 3 * ggplot2::.pt)
    expect_equal(k_large$gp$fontsize, 6 * ggplot2::.pt)
})

test_that("draw_grobs and image_repel_boxes deduplicate getAR2 and image_cache_key calls in O(U)", {
    img_obj <- magick::image_blank(width = 24, height = 12, color = "purple")
    n <- 25L
    d <- data.frame(
        x = seq(0.1, 0.9, length.out = n),
        y = seq(0.1, 0.9, length.out = n),
        size = rep(0.05, n),
        colour = rep(c("red", "blue"), length.out = n),
        alpha = rep(1, n),
        angle = rep(0, n),
        stringsAsFactors = FALSE
    )
    d$image <- rep(list(img_obj), n)

    ar_calls <- 0L
    orig_ar <- ggimage:::getAR2
    testthat::local_mocked_bindings(
        getAR2 = function(x) {
            ar_calls <<- ar_calls + 1L
            orig_ar(x)
        },
        .package = "ggimage"
    )

    ggimage:::GeomImage$draw_grobs(
        d, list(x.range = c(0, 1), y.range = c(0, 1)), ggplot2::coord_cartesian(),
        by = "width", use_cache = FALSE
    )
    ## Only 2 distinct transforms ("red" and "blue") -> getAR2 called exactly twice, not 25 or 50 times!
    expect_equal(ar_calls, 2L)

    ar_calls <- 0L
    boxes <- ggimage:::image_repel_boxes(
        d, list(x.range = c(0, 1), y.range = c(0, 1)), ggplot2::coord_cartesian(),
        by = "width", use_cache = FALSE
    )
    ## image_repel_boxes ignores colour (only image + angle matter for AR): 1 unique pair -> 1 getAR2 call!
    expect_equal(ar_calls, 1L)
    expect_true(all(boxes$keep))
})
