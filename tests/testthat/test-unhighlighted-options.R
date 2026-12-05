test_that("unhighlighted styles use the session default for omitted arguments", {
  plot <- ggplot(data.frame(x = 1:3, y = 3:1), aes(x, y)) +
    geom_point(shape = 21, colour = "black", fill = "white")

  previous <- options(gghighlight_unhighlighted_params = NULL)
  tryCatch({
    standard <- ggplot_build(plot + gghighlight(
      x >= 2, use_group_by = FALSE, use_direct_label = FALSE
    ))$data

    options(gghighlight_unhighlighted_params = list(color = "grey50", fill = "grey"))
    styled <- ggplot_build(plot + gghighlight(
      x >= 2, use_group_by = FALSE, use_direct_label = FALSE
    ))$data
    expect_identical(unique(styled[[1]]$colour), "grey50")
    expect_identical(unique(styled[[1]]$fill), "grey")
    expect_identical(styled[[2]], standard[[2]])

    overridden <- ggplot_build(plot + gghighlight(
      x >= 2, use_group_by = FALSE, use_direct_label = FALSE,
      unhighlighted_params = list(colour = "navy", fill = "orange")
    ))$data
    expect_identical(unique(overridden[[1]]$colour), "navy")
    expect_identical(unique(overridden[[1]]$fill), "orange")

    reset <- ggplot_build(plot + gghighlight(
      x >= 2, use_group_by = FALSE, use_direct_label = FALSE,
      unhighlighted_params = list()
    ))$data
    expect_identical(reset, standard)
  }, finally = options(previous))
})
