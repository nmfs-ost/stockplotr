test_that("plot_spawning_biomass generates plots without errors", {
  # expect error-free plot with minimal arguments
  expect_no_error(
    plot_spawning_biomass(
      stockplotr::example_data,
      interactive = FALSE
    )
  )

  # expect plot with warnings if ref_point not indicated
  expect_message(
    plot_spawning_biomass(
      stockplotr::example_data,
      interactive = FALSE
    )
  )

  # expect error-free plot with many arguments
  expect_no_error(
    plot_spawning_biomass(
      stockplotr::example_data,
      unit_label = "metric tons",
      scale_amount = 1,
      ref_line = "msy",
      interactive = FALSE
    )
  )

  # expect ggplot object is returned
  expect_s3_class(
    plot_spawning_biomass(
      stockplotr::example_data,
      unit_label = "metric tons",
      scale_amount = 1,
      ref_line = c("msy" = 2000000),
      relative = FALSE,
      interactive = FALSE
    ),
    "gg"
  )
})

test_that("plot_data_availability removes selection variables from the global environment", {
  selection_variables <- c("selected_model", "selected_module")
  existing_variables <- selection_variables[
    selection_variables %in% ls(.GlobalEnv, all.names = TRUE)
  ]
  existing_values <- mget(existing_variables, envir = .GlobalEnv, inherits = FALSE)
  on.exit(
    {
      rm(
        list = intersect(selection_variables, ls(.GlobalEnv, all.names = TRUE)),
        envir = .GlobalEnv
      )
      list2env(existing_values, envir = .GlobalEnv)
    },
    add = TRUE
  )

  assign("selected_model", "existing model", envir = .GlobalEnv)
  assign("selected_module", "existing module", envir = .GlobalEnv)

  plot_spawning_biomass(stockplotr::ss3_simple, interactive = FALSE)

  expect_false(exists("selected_model", envir = .GlobalEnv, inherits = FALSE))
  expect_false(exists("selected_module", envir = .GlobalEnv, inherits = FALSE))
})

test_that("plot_spawning_biomass plots all models by default", {
  testthat::local_mocked_bindings(interactive = function() TRUE, .package = "base")
  testthat::local_mocked_bindings(
    select.list = function(...) stop("Unexpected selection prompt"),
    .package = "utils"
  )
  dat <- dplyr::bind_rows(
    dplyr::mutate(stockplotr::example_data, model = "model1"),
    dplyr::mutate(stockplotr::example_data, model = "model2", estimate = estimate * 1.5)
  )
  plot <- plot_spawning_biomass(
    dat,
    module = "TIME_SERIES", unit_label = "mt",
    ref_line = c("msy" = 2000000), interactive = TRUE
  )
  expect_setequal(unique(plot$layers[[2]]$data$model), c("model1", "model2"))
  expect_length(unique(ggplot2::ggplot_build(plot)$data[[2]]$group), 2)

  plot <- plot_spawning_biomass(
    dat,
    module = "TIME_SERIES", model = "model2", unit_label = "mt",
    ref_line = c("msy" = 2000000), interactive = FALSE
  )
  expect_equal(unique(plot$layers[[2]]$data$model), "model2")
})

test_that("interactive model selection limits the plot", {
  testthat::local_mocked_bindings(interactive = function() TRUE, .package = "base")
  testthat::local_mocked_bindings(
    select.list = function(...) c("all", "model2"),
    .package = "utils"
  )
  dat <- dplyr::bind_rows(
    dplyr::mutate(stockplotr::example_data, model = "model1"),
    dplyr::mutate(stockplotr::example_data, model = "model2")
  )
  plot <- plot_spawning_biomass(
    dat,
    module = "TIME_SERIES", model = NULL, interactive = TRUE,
    unit_label = "mt", ref_line = c("msy" = 2000000)
  )
  expect_equal(unique(plot$layers[[2]]$data$model), "model2")
})

# test_that("rda file made when indicated", {
#   # export rda
#   plot_spawning_biomass(
#     stockplotr::example_data,
#     unit_label = "metric tons",
#     scale_amount = 1,
#     ref_line = "msy",
#     module = "TIME_SERIES",
#     interactive = FALSE,
#     make_rda = TRUE,
#     figures_dir = getwd()
#   )

#   # expect that both figures dir and the spawning_biomass_figure.rda file exist
#   check_and_remove_tmp_files("spawning_biomass_figure.rda")
# })

test_that("plot_spawning_biomass generates plots for multiple models", {
  dat <- convert_output(list(
    "model1" = r4ss::SS_output(test_path("fixtures", "ss3_models", "models", "platoons")),
    "model2" = r4ss::SS_output(test_path("fixtures", "ss3_models", "models", "Empirical_Wtatage_Age_Selex"))
  ))

  expect_no_error(plt <- plot_spawning_biomass(dat, module = "derived_quants", model = c("model1", "model2")))
  expect_s3_class(plt, "gg")

  p <- ggplot2::ggplot_build(plt)
  expect_equal(length(unique(p$data[[1]]$group)), 2)
})
