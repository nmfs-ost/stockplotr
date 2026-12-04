make_utils_plot_data <- function() {
  tibble::tibble(
    label = c("biomass", "biomass", "biomass", "biomass_msy", "biomass_unfished"),
    estimate = c(100, 120, 140, 110, 200),
    module_name = c("TIME_SERIES", "TIME_SERIES", "TIME_SERIES", "TIME_SERIES", "TIME_SERIES"),
    year = c(2000, 2001, 2002, NA, NA),
    fleet = c("fleet_a", "fleet_a", "fleet_b", NA, NA),
    age = c(1, 2, 3, NA, NA),
    season = c("spring", "spring", "fall", NA, NA),
    uncertainty = c(10, 10, 10, NA, NA),
    uncertainty_label = c("se", "se", "se", NA, NA),
    era = c("time", "time", "time", "time", "time")
  )
}

make_utils_plot_multimodule_data <- function() {
  tibble::tibble(
    label = c("biomass", "biomass", "biomass", "biomass"),
    estimate = c(100, 120, 80, 90),
    module_name = c("TIME_SERIES", "TIME_SERIES", "AGE_SERIES", "AGE_SERIES"),
    year = c(2000, 2001, 2000, 2001),
    fleet = c("fleet_a", "fleet_a", "fleet_a", "fleet_a"),
    age = c(1, 1, 1, 1),
    season = c("spring", "spring", "spring", "spring"),
    uncertainty = c(10, 10, 10, 10),
    uncertainty_label = c("se", "se", "se", "se"),
    era = c("time", "time", "time", "time")
  )
}

make_utils_plot_multimodel_data <- function() {
  tibble::tibble(
    label = c("biomass", "biomass", "biomass", "biomass_msy", "biomass_unfished"),
    estimate = c(100, 120, 140, 110, 200),
    module_name = c("TIME_SERIES", "TIME_SERIES", "TIME_SERIES", "TIME_SERIES", "TIME_SERIES"),
    year = c(2000, 2001, 2002, NA, NA),
    fleet = c("fleet_a", "fleet_a", "fleet_b", NA, NA),
    age = c(1, 2, 3, NA, NA),
    season = c("spring", "spring", "fall", NA, NA),
    uncertainty = c(10, 10, 10, NA, NA),
    uncertainty_label = c("se", "se", "se", NA, NA),
    era = c("time", "time", "time", "time", "time"),
    model = c("model_one", "model_one", "model_two", "model_two", "model_two")
  )
}

test_that("filter_data handles data frames", {
  dat <- make_utils_plot_data()
  mm_dat <- make_utils_plot_multimodel_data()

  filtered <- filter_data(
    dat = dat,
    label_name = "biomass",
    geom = "line",
    interactive = FALSE
  )
  expect_true(is.data.frame(filtered))
  expect_true(all(filtered$group_var == "solid"))
  expect_equal(unique(filtered$model), "1")

  filtered_list <- filter_data(
    dat = mm_dat,
    label_name = "biomass",
    geom = "point",
    interactive = FALSE,
    model = c("model_one", "model_two")
  )
  expect_setequal(unique(filtered_list$model), c("model_one", "model_two"))
  expect_setequal(unique(filtered_list$group_var), c("model_one", "model_two"))
})

test_that("model defaults retain all models in interactive and non-interactive modes", {
  testthat::local_mocked_bindings(
    interactive = function() TRUE,
    .package = "base"
  )
  choices_seen <- NULL
  preselect_seen <- NULL
  selection <- character(0)
  testthat::local_mocked_bindings(select.list = function(choices, preselect, ...) {
    choices_seen <<- choices
    preselect_seen <<- preselect
    selection
  }, .package = "utils")

  dat <- make_utils_plot_multimodel_data()
  for (interactive in c(TRUE, FALSE)) {
    filtered <- filter_data(
      dat = dat,
      label_name = "^biomass$",
      geom = "line",
      interactive = interactive
    )
    expect_setequal(unique(filtered$model), c("model_one", "model_two"))
    expect_setequal(unique(filtered$group_var), c("model_one", "model_two"))
    expect_setequal(get("selected_model", envir = .GlobalEnv), c("model_one", "model_two"))
  }
  expect_equal(choices_seen, c("all", "model_one", "model_two"))
  expect_equal(preselect_seen, "all")

  selection <- "all"
  filtered <- filter_data(
    dat = dat, label_name = "^biomass$", geom = "line", interactive = TRUE
  )
  expect_setequal(unique(filtered$model), c("model_one", "model_two"))

  selection <- "model_two"
  filtered <- filter_data(
    dat = dat, label_name = "^biomass$", geom = "line", interactive = TRUE
  )
  expect_equal(unique(filtered$model), "model_two")

  selection <- c("all", "model_two")
  filtered <- filter_data(
    dat = dat, label_name = "^biomass$", geom = "line", interactive = TRUE
  )
  expect_equal(unique(filtered$model), "model_two")
  expect_equal(get("selected_model", envir = .GlobalEnv), "model_two")

  filtered <- filter_data(
    dat = dat, label_name = "^biomass$", geom = "line",
    model = "model_two", interactive = TRUE
  )
  expect_equal(unique(filtered$model), "model_two")
})

test_that("specific interactive model selections override all", {
  testthat::local_mocked_bindings(interactive = function() TRUE, .package = "base")
  testthat::local_mocked_bindings(
    select.list = function(...) c("all", "model_two", "model_three"),
    .package = "utils"
  )
  dat <- tibble::tibble(model = c("model_one", "model_two", "model_three", "model_four"))
  selected <- stockplotr:::filter_interactive(dat, "model", interactive = TRUE)
  expect_equal(selected$selected, c("model_two", "model_three"))
  expect_equal(selected$plot_data$model, c("model_two", "model_three"))
})

test_that("model defaults retain all models when the environment is non-interactive", {
  testthat::local_mocked_bindings(interactive = function() FALSE, .package = "base")
  for (interactive in c(TRUE, FALSE)) {
    selected <- stockplotr:::filter_interactive(
      make_utils_plot_multimodel_data(), "model", interactive = interactive
    )
    expect_setequal(unique(selected$plot_data$model), c("model_one", "model_two"))
    expect_setequal(selected$selected, c("model_one", "model_two"))
  }
})

test_that("all selects every model but remains a literal module name", {
  dat <- make_utils_plot_multimodel_data()
  selected <- stockplotr:::filter_interactive(dat, "model", column_value = "all")
  expect_identical(selected$plot_data, dat)
  expect_equal(selected$selected, c("model_one", "model_two"))

  models <- tibble::tibble(model = c("All", "OTHER"))
  selected <- stockplotr:::filter_interactive(models, "model", column_value = "All")
  expect_equal(selected$plot_data$model, "All")
  expect_equal(selected$selected, "All")

  modules <- tibble::tibble(module_name = c("all", "All", "OTHER"))
  selected <- stockplotr:::filter_interactive(modules, "module_name", column_value = "all")
  expect_equal(selected$plot_data$module_name, "all")
  expect_equal(selected$selected, "all")
})

test_that("single-model selection and module selection retain their defaults", {
  dat <- make_utils_plot_multimodel_data()
  selected <- stockplotr:::filter_interactive(
    dat, "model", interactive = FALSE, allow_multiple_selection = FALSE
  )
  expect_equal(unique(selected$plot_data$model), "model_one")
  expect_equal(selected$selected, "model_one")

  testthat::local_mocked_bindings(interactive = function() TRUE, .package = "base")
  testthat::local_mocked_bindings(
    select.list = function(...) "model_two",
    .package = "utils"
  )
  selected <- stockplotr:::filter_interactive(
    dat, "model", interactive = TRUE, allow_multiple_selection = FALSE
  )
  expect_equal(unique(selected$plot_data$model), "model_two")
  expect_equal(selected$selected, "model_two")

  modules <- make_utils_plot_multimodule_data()
  selected <- stockplotr:::filter_interactive(
    modules, "module_name", interactive = FALSE, allow_multiple_selection = TRUE
  )
  expect_equal(unique(selected$plot_data$module_name), "TIME_SERIES")
})

test_that("filter_data uses the first module when selection is empty", {
  testthat::local_mocked_bindings(
    interactive = function() TRUE,
    .package = "base"
  )
  testthat::local_mocked_bindings(
    select.list = function(...) character(0),
    .package = "utils"
  )

  filtered <- filter_data(
    dat = make_utils_plot_multimodule_data(),
    label_name = "biomass",
    geom = "line",
    interactive = TRUE
  )

  expect_equal(unique(filtered$module_name), "TIME_SERIES")
})

test_that("filter_data uses the first module in non-interactive mode", {
  filtered <- filter_data(
    dat = make_utils_plot_multimodule_data(),
    label_name = "biomass",
    geom = "line",
    interactive = FALSE
  )

  expect_equal(unique(filtered$module_name), "TIME_SERIES")
})

test_that("plot_timeseries and plot_error return expected layers", {
  dat <- filter_data(
    dat = make_utils_plot_data(),
    label_name = "biomass",
    geom = "line",
    interactive = FALSE
  )

  expect_s3_class(
    plot_timeseries(dat, geom = "line"),
    "gg"
  )

  point_plot <- plot_timeseries(dat, geom = "point", facet = "fleet")
  expect_s3_class(point_plot, "gg")
  expect_true(!is.null(point_plot$facet$params$facets))

  error_plot_hline <- plot_error(dat, hline = TRUE)
  error_plot_no_hline <- plot_error(dat, hline = FALSE)
  has_hline <- function(p) {
    any(vapply(p$layers, function(layer) inherits(layer$geom, "GeomHline"), logical(1)))
  }
  expect_true(has_hline(error_plot_hline))
  expect_false(has_hline(error_plot_no_hline))
})

test_that("plot_timeseries preserves facet expressions and model handling", {
  dat <- tidyr::expand_grid(
    year = 2000:2001,
    model = c("first", "second"),
    `fleet name` = c("A", "B")
  ) |>
    dplyr::mutate(estimate = 1, group_var = "1")

  plot <- plot_timeseries(dat, geom = "point", facet = "`fleet name`")
  layout <- ggplot2::ggplot_build(plot)$layout$layout
  expect_equal(names(plot$facet$params$facets), "fleet name")
  expect_equal(nrow(layout), 2L)
  expect_false("model" %in% names(layout))

  for (facet in list(NULL, character())) {
    unaugmented <- plot_timeseries(dat, geom = "point", facet = facet)
    expect_equal(nrow(ggplot2::ggplot_build(unaugmented)$layout$layout), 1L)
  }
})

test_that("plot_aa retains normalized facets and automatic model panels", {
  dat <- tidyr::expand_grid(
    year = 2000:2001,
    age = 1:2,
    model = c("first", "second"),
    fleet_name = c("A", "B")
  ) |>
    dplyr::mutate(estimate = age)

  plot <- plot_aa(dat, facet = "fleet name")
  layout <- ggplot2::ggplot_build(plot)$layout$layout
  expect_equal(names(plot$facet$params$facets), c("fleet_name", "model"))
  expect_equal(nrow(layout), 4L)
  expect_equal(
    plot$facet$params$labeller(tibble::tibble(fleet_name = "A", model = "first")),
    list("Fleet Name: A", "Model: first")
  )

  expect_equal(nrow(ggplot2::ggplot_build(plot_aa(dat))$layout$layout), 1L)
  expect_equal(
    names(plot_aa(dat, facet = character())$facet$params$facets),
    "model"
  )
  expect_error(
    plot_aa(dplyr::filter(dat, model == "first"), facet = character()),
    "facet"
  )
})

test_that("plot_aa and helper line builders return expected outputs", {
  aa_dat <- tibble::tibble(
    label = "abundance",
    estimate = c(10, 20, 15, 40, 30, 20),
    module_name = "AGE_SERIES",
    year = c(2000, 2000, 2001, 2001, 2002, 2002),
    fleet = c("a", "a", "a", "b", "b", "b"),
    age = c(1, 2, 1, 2, 1, 2),
    season = "spring",
    uncertainty = 1,
    uncertainty_label = "se",
    era = "time",
    model = "1",
    group_var = "1"
  )

  expect_no_warning(proportional_plot <- plot_aa(aa_dat, proportional = TRUE))
  expect_s3_class(proportional_plot, "gg")
  expect_equal(proportional_plot$theme$legend.position, "none")

  avg_layer <- stockplotr:::average_age_line(aa_dat, facet = "fleet")
  expect_type(avg_layer, "list")
  expect_s3_class(avg_layer[[1]], "LayerInstance")
  expect_true("avg" %in% names(avg_layer[[1]]$data))

  cohort_dat <- tibble::tibble(
    year = c(2000, 2001, 2002, 2000, 2001, 2002),
    age = c(1, 2, 3, 1, 2, 3),
    estimate = c(100, 120, 140, 5, 5, 5)
  )
  cohort_layer <- stockplotr:::cohort_line(cohort_dat)
  expect_type(cohort_layer, "list")
  expect_true("cohort" %in% names(cohort_layer[[1]]$data))
  expect_equal(length(unique(cohort_layer[[1]]$data$cohort)), 1)
})

test_that("heatmap contours group by all facet columns", {
  dat <- tidyr::expand_grid(
    year = 2000:2004,
    age = 0:4,
    fleet = c("A", "B"),
    sex = c("female", "male"),
    model = c("first", "second")
  ) |>
    dplyr::mutate(estimate = age / 4)
  cases <- list(
    list(
      facet = NULL,
      dat = dplyr::filter(dat, fleet == "A", sex == "female", model == "first"),
      panels = 1L
    ),
    list(
      facet = "fleet",
      dat = dplyr::filter(dat, sex == "female"),
      panels = 4L
    ),
    list(facet = c("fleet", "sex"), dat = dat, panels = 8L)
  )

  for (case in cases) {
    plot <- plot_heatmap(case$dat, facet = case$facet, contours = c(0.1, 0.5, 0.99))
    expect_no_warning(built <- ggplot2::ggplot_build(plot))
    contour_layer <- plot$layers[[2]]
    groups <- rlang::eval_tidy(contour_layer$mapping$group, contour_layer$data)

    expect_equal(dplyr::n_distinct(groups), case$panels)
    expect_equal(dplyr::n_distinct(built$data[[2]]$PANEL), case$panels)
    expect_equal(sort(unique(built$data[[2]]$level)), c(0.1, 0.5, 0.99))
  }
})

test_that("reference and scalar utility helpers behave as expected", {
  dat <- make_utils_plot_data()
  ts_dat <- filter_data(
    dat = dat,
    label_name = "biomass",
    geom = "line",
    interactive = FALSE
  )
  base_plot <- plot_timeseries(ts_dat, geom = "line")

  ref_plot <- base_plot + reference_line(
    ref_line = c("msy" = 110),
    label_name = "biomass"
  )
  has_hline <- function(p) {
    any(vapply(p$layers, function(layer) inherits(layer$geom, "GeomHline"), logical(1)))
  }
  expect_true(has_hline(ref_plot))

  mm_dat <- make_utils_plot_multimodel_data()
  mm_dat <- mm_dat |> dplyr::add_row(
    label = "biomass_msy",
    estimate = 120, module_name = "TIME_SERIES",
    year = NA, fleet = NA, age = NA, season = NA, uncertainty = NA, uncertainty_label = NA,
    era = "time", model = "model_one"
  )
  ts_dat <- filter_data(
    dat = mm_dat,
    label_name = "biomass",
    geom = "line",
    interactive = FALSE
  )
  base_plot <- plot_timeseries(ts_dat, geom = "line")

  ref_plot <- base_plot + add_reference_line(mm_dat, ref_line = "msy", label = "biomass")
  expect_true(has_hline(ref_plot)) # make sure it has A line
  expect_equal(sum(sapply(ref_plot$layers, function(layer) inherits(layer$geom, "GeomHline"))), 2) # make sure it has TWO lines

  # missing_ref_plot <- base_plot + reference_line(
  #   label_name = "biomass",
  #   ref_line = 50
  # )
  # expect_equal(length(missing_ref_plot$layers), length(base_plot$layers))

  expect_true(is.numeric(stockplotr:::axis_breaks(2000:2005)))
  expect_equal(stockplotr:::cap_first_letter("biomass"), "Biomass")
  expect_equal(stockplotr:::cap_first_letter(""), "")

  expect_equal(stockplotr:::get_id(list(1, 2, 3)), 1:3)
  expect_equal(stockplotr:::get_id(list(a = 1, b = 2)), c("a", "b"))

  expect_equal(
    stockplotr:::calculate_reference_point(dat, "biomass msy"),
    110
  )
  expect_equal(
    round(stockplotr:::calculate_reference_point(dat, "biomass msy", lbs = TRUE), 3),
    round(110 * 2.20462, 3)
  )
  expect_null(stockplotr:::calculate_reference_point(dat, "not_here"))

  expect_equal(
    stockplotr:::label_magnitude("Biomass", scale_amount = 1),
    "Biomass (mt)"
  )
  expect_match(
    stockplotr:::label_magnitude("Biomass", scale_amount = 1e6, unit_label = "kg"),
    "millions of kg"
  )
  expect_match(
    stockplotr:::label_magnitude("Biomass", legend = TRUE),
    "\n\\("
  )
  expect_error(stockplotr:::label_magnitude("Biomass", scale_amount = 1e10))
})

test_that("check_grouping finds indexing columns with multiple values", {
  dat <- tibble::tibble(
    year = c(2000, 2001, 2002),
    age = c(1, 1, 1),
    fleet = c("a", "a", "b")
  )
  grouped <- stockplotr:::check_grouping(dat)
  expect_true("year" %in% grouped)
  expect_true("fleet" %in% grouped)
  expect_false("age" %in% grouped)
})
