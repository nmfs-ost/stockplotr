test_that("plot_selectivity generates plots without errors", {
  # expect error-free plot with minimal arguments
  expect_no_error(
    plot_selectivity(
      stockplotr::example_data,
      interactive = FALSE
    )
  )

  # expect error-free plot with many arguments
  expect_no_error(
    plot_selectivity(
      stockplotr::example_data |>
        dplyr::filter(year == 2020),
      group = NULL,
      facet = NULL,
      interactive = FALSE,
      module = "AGE_SELEX",
      make_rda = FALSE,
      figures_dir = getwd()
    )
  )

  expect_no_error(
    plot_selectivity(
      stockplotr::example_data |>
        dplyr::filter(year == 2008),
      unit_label = "mm",
      group = NULL,
      facet = NULL,
      interactive = FALSE,
      module = "LEN_SELEX",
      make_rda = FALSE,
      figures_dir = getwd()
    )
  )

  # expect ggplot object is returned
  expect_s3_class(
    plot_selectivity(
      stockplotr::example_data,
      interactive = FALSE
    ),
    "gg"
  )
})

test_that("selectivity blocks compare complete curves within each model and fleet", {
  dat <- tidyr::expand_grid(
    year = 2000:2004,
    age = 0:2,
    fleet = c("A", "B"),
    model = c("first", "second")
  ) |>
    dplyr::mutate(
      label = "selectivity_age",
      module_name = "AGE_SELEX",
      unit = "years",
      uncertainty = NA_real_,
      uncertainty_label = NA_character_,
      estimate = dplyr::if_else(
        year == 2002 & age == 1 & fleet == "A" & model == "first",
        0.5 + 1e-12,
        age / 2
      )
    ) |>
    dplyr::arrange(dplyr::desc(age), dplyr::desc(year))

  plot <- plot_selectivity(
    dat,
    facet = "fleet",
    model = c("first", "second"),
    interactive = FALSE
  )
  curves <- plot$layers[[2]]$data
  changed <- curves |>
    dplyr::filter(model == "first", fleet == "A")

  expect_equal(unique(changed$block), c("2000-2001", "2002", "2003-2004"))
  expect_equal(
    changed |> dplyr::distinct(year, block),
    tibble::tibble(
      year = 2000:2004,
      block = c("2000-2001", "2000-2001", "2002", "2003-2004", "2003-2004")
    )
  )
  expect_equal(nrow(changed), 15L)
  expect_equal(changed$group_var, changed$block)
  unchanged <- curves |>
    dplyr::filter(model != "first" | fleet != "A")
  expect_equal(unique(unchanged$block), "2000-2004")
  expect_equal(nrow(unchanged), 45L)
  expect_setequal(unchanged$year, 2000:2004)
  columns <- c("model", "fleet", "year", "age", "estimate")
  expect_equal(
    curves |>
      dplyr::select(dplyr::all_of(columns)) |>
      dplyr::arrange(model, fleet, year, age),
    dat |>
      dplyr::select(dplyr::all_of(columns)) |>
      dplyr::arrange(model, fleet, year, age)
  )
  expect_no_error(ggplot2::ggplot_build(plot))
})

test_that("length blocks split at missing years and changed bin coverage", {
  dat <- tidyr::expand_grid(
    year = c(2000:2002, 2004:2006),
    length_bins = c(10, 20, 30)
  ) |>
    dplyr::filter(!(year == 2002 & length_bins == 30)) |>
    dplyr::mutate(
      model = "first",
      label = "selectivity_length",
      module_name = "LEN_SELEX",
      unit = "cm",
      uncertainty = NA_real_,
      uncertainty_label = NA_character_,
      estimate = dplyr::case_when(
        length_bins == 10 ~ NA_real_,
        year == 2006 & length_bins == 20 ~ 1,
        year == 2006 & length_bins == 30 ~ 0.5,
        TRUE ~ length_bins / 20 - 0.5
      )
    ) |>
    dplyr::arrange(dplyr::desc(length_bins), dplyr::desc(year))

  plot <- plot_selectivity(dat, interactive = FALSE)
  curves <- plot$layers[[2]]$data

  expect_equal(
    unique(curves$block),
    c("2000-2001", "2002", "2004-2005", "2006")
  )
  expect_equal(as.integer(table(curves$block)), c(6L, 2L, 6L, 3L))
  expect_equal(
    curves |> dplyr::distinct(year, block),
    tibble::tibble(
      year = c(2000:2002, 2004:2006),
      block = c("2000-2001", "2000-2001", "2002", "2004-2005", "2004-2005", "2006")
    )
  )
  expect_equal(
    curves$estimate[curves$block == "2006"],
    c(NA_real_, 1, 0.5)
  )
  expect_equal(as.character(plot$labels$x), "Length (cm)")

  heatmap <- plot_selectivity(dat, geom = "heatmap", interactive = FALSE)
  expect_equal(
    heatmap$layers[[1]]$data |>
      dplyr::select(year, length_bins, estimate, block),
    curves |> dplyr::select(year, length_bins, estimate, block)
  )
  built_heatmap <- ggplot2::ggplot_build(heatmap)
  expect_setequal(built_heatmap$data[[1]]$y, c(10, 20, 30))
  expect_length(heatmap$layers, 1L)
  expect_equal(as.character(heatmap$labels$y), "Length (cm)")
  expect_no_error(ggplot2::ggplotGrob(heatmap))
})

test_that("selectivity metadata detection preserves multiple indexing facets", {
  dat <- tidyr::expand_grid(
    year = c(2000, 2001, NA_real_),
    fleet = c("A", "B"),
    sex = c("female", "male"),
    area = 1:2
  ) |>
    dplyr::mutate(
      age = "1",
      length_bins = NA_character_,
      model = "first",
      label = "selectivity_age",
      module_name = "AGE_SELEX",
      unit = "years",
      uncertainty = NA_real_,
      uncertainty_label = NA_character_,
      estimate = 1,
      block = NA_character_,
      initial = year
    )

  plot <- plot_selectivity(
    dat,
    group = "fleet",
    facet = c("sex", "area"),
    interactive = FALSE
  )
  curves <- plot$layers[[2]]$data
  layout <- ggplot2::ggplot_build(plot)$layout$layout

  expect_equal(unique(curves$block), "2000-2001")
  expect_equal(nrow(curves), 16L)
  expect_setequal(curves$year, 2000:2001)
  expect_equal(curves$group_var, curves$sex)
  expect_setequal(names(plot$facet$params$facets), c("fleet", "sex", "area"))
  expect_equal(nrow(layout), 8L)
})

test_that("metadata detection retains separated flat selectivity blocks", {
  dat <- tidyr::expand_grid(
    year = c(2000, 2002),
    age = 0:1,
    fleet = c("A", "B")
  ) |>
    dplyr::mutate(
      model = "first",
      label = "selectivity_age",
      module_name = "AGE_SELEX",
      uncertainty = NA_real_,
      uncertainty_label = NA_character_,
      estimate = 1
    )

  plot <- plot_selectivity(dat, interactive = FALSE)
  curves <- plot$layers[[2]]$data
  layout <- ggplot2::ggplot_build(plot)$layout$layout

  expect_equal(unique(curves$block), c("2000", "2002"))
  expect_equal(nrow(curves), 8L)
  expect_equal(curves$group_var, curves$block)
  expect_setequal(layout$fleet, c("A", "B"))
})

test_that("a single selectivity block supports no detected grouping", {
  dat <- tibble::tibble(
    year = 2000:2001,
    age = 1,
    model = "first",
    label = "selectivity_age",
    module_name = "AGE_SELEX",
    uncertainty = NA_real_,
    uncertainty_label = NA_character_,
    estimate = 1
  )

  plot <- plot_selectivity(dat, interactive = FALSE)
  curves <- plot$layers[[2]]$data

  expect_equal(curves$year, 2000:2001)
  expect_equal(curves$block, rep("2000-2001", 2))
  expect_equal(curves$group_var, rep("1", 2))
  expect_no_error(ggplot2::ggplot_build(plot))
})

test_that("supplied selectivity blocks bypass automatic blocking", {
  dat <- tidyr::expand_grid(year = 2000:2003, age = 0:1) |>
    dplyr::mutate(
      model = "first",
      label = "selectivity_age",
      module_name = "AGE_SELEX",
      uncertainty = NA_real_,
      uncertainty_label = NA_character_,
      estimate = age / 2,
      block = dplyr::if_else(year <= 2001, "early", "late")
    )

  plot <- plot_selectivity(dat, interactive = FALSE)
  curves <- plot$layers[[2]]$data
  columns <- c("year", "age", "estimate", "block")

  expect_equal(
    dplyr::select(curves, dplyr::all_of(columns)),
    dplyr::select(dat, dplyr::all_of(columns))
  )
  expect_equal(curves$group_var, curves$block)
  expect_no_error(ggplot2::ggplot_build(plot))
})

test_that("partially supplied selectivity blocks are preserved", {
  dat <- tidyr::expand_grid(year = 2000:2001, age = 0:1) |>
    dplyr::mutate(
      model = "first",
      label = "selectivity_age",
      module_name = "AGE_SELEX",
      uncertainty = NA_real_,
      uncertainty_label = NA_character_,
      estimate = age / 2,
      block = dplyr::if_else(year == 2000, "early", NA_character_)
    )

  plot <- plot_selectivity(dat, interactive = FALSE)
  curves <- plot$layers[[2]]$data
  columns <- c("year", "age", "estimate", "block")

  expect_equal(
    dplyr::select(curves, dplyr::all_of(columns)),
    dplyr::select(dat, dplyr::all_of(columns))
  )
  expect_equal(curves$group_var, curves$block)
})

make_selectivity_geom_data <- function(bin, models = "first") {
  is_age <- bin == "age"
  dat <- tidyr::expand_grid(
    year = 2000:2002,
    bin = if (is_age) 0:2 else c(10, 20, 30),
    model = models
  ) |>
    dplyr::mutate(
      label = if (is_age) "selectivity_age" else "selectivity_length",
      module_name = if (is_age) "AGE_SELEX" else "LEN_SELEX",
      unit = if (is_age) "years" else "cm",
      uncertainty = NA_real_,
      uncertainty_label = NA_character_,
      estimate = if (is_age) bin / 2 else (bin - 10) / 20
    )
  names(dat)[names(dat) == "bin"] <- bin
  dat
}

test_that("selectivity heatmaps retain contours and separate facets and models", {
  dat <- tidyr::crossing(
    make_selectivity_geom_data("age", c("first", "second")),
    area = c("A", "B")
  )
  plot <- plot_selectivity(
    dat,
    geom = "heatmap",
    facet = "area",
    contours = c(0.25, 0.75),
    interactive = FALSE
  )
  built <- ggplot2::ggplot_build(plot)

  expect_equal(nrow(built$data[[1]]), nrow(dat))
  expect_setequal(built$data[[1]]$x, 2000:2002)
  expect_setequal(built$data[[1]]$y, 0:2)
  expect_setequal(built$data[[2]]$level, c(0.25, 0.75))
  expect_equal(dplyr::n_distinct(built$data[[2]]$PANEL), 4L)
  expect_equal(nrow(built$layout$layout), 4L)
  expect_setequal(names(plot$facet$params$facets), c("area", "model"))
  expect_no_error(ggplot2::ggplotGrob(plot))
})

test_that("selectivity ridges use the available age or length bins", {
  skip_if_not_installed("ggridges")

  for (bin in c("age", "length_bins")) {
    dat <- make_selectivity_geom_data(bin)
    plot <- plot_selectivity(dat, geom = "ridge", interactive = FALSE)
    built <- ggplot2::ggplot_build(plot)

    expect_equal(nrow(built$data[[1]]), nrow(dat))
    expect_setequal(built$data[[1]]$x, dat[[bin]])
    expect_equal(sort(built$data[[1]]$height), sort(dat$estimate))
    expect_equal(nrow(built$layout$layout), 1L)
    expect_equal(as.character(plot$labels$x), if (bin == "age") "Age" else "Length (cm)")
    expect_no_error(ggplot2::ggplotGrob(plot))
  }
})

test_that("selectivity ridges use heatmap facets and separate models", {
  skip_if_not_installed("ggridges")

  dat <- make_selectivity_geom_data("age", c("first", "second"))
  model_only <- plot_selectivity(dat, geom = "ridge", interactive = FALSE)
  model_heatmap <- plot_selectivity(dat, geom = "heatmap", interactive = FALSE)
  expect_setequal(ggplot2::ggplot_build(model_only)$layout$layout$model, c("first", "second"))
  expect_setequal(ggplot2::ggplot_build(model_heatmap)$layout$layout$model, c("first", "second"))

  dat <- tidyr::crossing(dat, area = c("A", "B"))
  ridge <- plot_selectivity(dat, geom = "ridge", facet = "area", interactive = FALSE)
  heatmap <- plot_selectivity(dat, geom = "heatmap", facet = "area", interactive = FALSE)
  ridge_layout <- ggplot2::ggplot_build(ridge)$layout$layout
  heatmap_layout <- ggplot2::ggplot_build(heatmap)$layout$layout

  expect_setequal(names(ridge$facet$params$facets), c("area", "model"))
  expect_equal(ridge_layout[, c("area", "model")], heatmap_layout[, c("area", "model")])
  expect_equal(nrow(ridge_layout), 4L)
  expect_no_error(ggplot2::ggplotGrob(ridge))

  detected <- plot_selectivity(dat, geom = "ridge", interactive = FALSE)
  expect_setequal(names(detected$facet$params$facets), c("area", "model"))
  expect_equal(
    ggplot2::ggplot_build(detected)$layout$layout[, c("area", "model")],
    heatmap_layout[, c("area", "model")]
  )
})
