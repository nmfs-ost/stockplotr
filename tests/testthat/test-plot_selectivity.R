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
