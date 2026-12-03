ss3_likelihood_data <- function() {
  skip_if_not_installed("r4ss")
  models <- c("Simple", "Simple_with_Discard", "Simple_NoCPUE")
  outputs <- lapply(stats::setNames(models, models), function(model) {
    r4ss::SS_output(
      test_path("fixtures", "ss3_models", "models", model),
      verbose = FALSE
    )
  })
  suppressMessages(convert_output(outputs))
}

# Packaged datasets with likelihood output: `ss3_simple` (SS3), `pollock`
# (Rceattle), and `vermilion_snapper` (BAM). All three report fleet-specific
# likelihood components in the standardized convert_output() format, under a
# module whose name contains "like".
packaged_likelihood_cases <- function() {
  list(
    ss3_simple = list(dat = stockplotr::ss3_simple),
    cod = list(dat = stockplotr::cod),
    vermilion_snapper = list(dat = stockplotr::vermilion_snapper),
    # fims = list(dat=dat_fims)
    fims = list(
      dat = convert_output(
        readRDS(test_path("fixtures", "fims_output", "fims_estimates.rds")),
        models = "fims"
      )
    )
  )
}

# Replicate the label cleaning of filter_data() and the label filters that
# plot_likelihoods() applies across all of its plotting modes.
likelihood_source <- function(dat) {
  bam_throw_away <- c(
    "w\\.", "^w_", "*_weight", "lk_total", "lk_unwgt_data", "gradient_max"
  )

  # This is specifically for FIMS which stores likelihood data without
  # a specific likelihood module.
  if("likelihoods" %notin% unique(dat$module_name)){
      dat <- dat |> dplyr::mutate(
          module_name = dplyr::case_when(
              !is.na(likelihood) ~ "likelihood",
              TRUE ~ module_name
          )
      )
  }

  dat |>
    dplyr::mutate(label = tolower(gsub(" ", "_", label))) |>
    dplyr::filter(
      grepl("like", module_name),
      !grepl("laplace_obj_fun", label),
      !grepl(paste(bam_throw_away, collapse = "|"), label)
    )
}

# Non-zero likelihood components as plot_likelihoods() plots them, with
# components that are not attributed to a fleet assigned to fleet "None".
expected_components <- function(source, by_fleet=FALSE) {

  if(!by_fleet){
      prepared_data3 <- source |>
        #   dplyr::distinct(label, fleet, likelihood, model) |>
        dplyr::group_by(label, model) |>
        dplyr::summarise(likelihood=sum(likelihood)) |>
        dplyr::ungroup() |>
        dplyr::mutate(
          fleet = "None"
        )
    }else{
      prepared_data3 <- source |>
        #   dplyr::distinct(label, fleet, likelihood, model) |>
        dplyr::group_by(label, fleet, model) |>
        dplyr::summarise(likelihood=sum(likelihood)) |>
        dplyr::ungroup()
    }

  prepared_data3 |>
    dplyr::mutate(fleet = dplyr::coalesce(fleet, "None")) |>
    dplyr::filter(!is.na(likelihood), likelihood != 0) |>
    dplyr::select(model, fleet, label, likelihood)
}

# The "total" rows appended by plot_likelihoods(): components summed per
# model, or per model and fleet when by_fleet = TRUE.
expected_totals <- function(source, by_fleet = FALSE) {
  group_by <- if (by_fleet) c("model", "fleet") else "model"
  source |>
    dplyr::mutate(fleet = dplyr::coalesce(fleet, "None")) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(group_by))) |>
    dplyr::summarise(likelihood = sum(likelihood, na.rm = TRUE), .groups = "drop") |>
    dplyr::mutate(label = "total", fleet = if (by_fleet) fleet else "None") |>
    dplyr::filter(!is.na(likelihood), likelihood != 0) |>
    dplyr::select(model, fleet, label, likelihood)
}

sorted_plot_data <- function(p, by_fleet = FALSE) {
  
  if(!by_fleet){
    p$data <- p$data |>
      dplyr::mutate(fleet = "None")
  }

  p$data |>
    dplyr::ungroup() |>
    dplyr::select(model, fleet, label, likelihood) |>
    dplyr::arrange(model, fleet, label, likelihood)
}

test_that("plot_likelihoods plots total likelihood components from the packaged datasets", {
  dats <-  packaged_likelihood_cases()
  for (case in dats) {
    p <- suppressMessages(plot_likelihoods(case$dat, interactive = FALSE))
    source <- likelihood_source(case$dat)
    expected <- dplyr::bind_rows(
      expected_components(source),
      expected_totals(source)
    ) |>
      dplyr::group_by(model, fleet, label) |>
      dplyr::summarise(likelihood = sum(likelihood, na.rm = TRUE), .groups = "drop") |>
      dplyr::arrange(model, fleet, label, likelihood)

    expect_s3_class(p, "ggplot")
    expect_gt(nrow(expected), 1)
    expect_equal(sorted_plot_data(p), expected)
    expect_equal(
      p$data$likelihood[p$data$label == "total"],
      sum(source$likelihood, na.rm = TRUE)
    )

    built <- ggplot2::ggplot_build(p)
    expect_equal(nrow(built$layout$layout), 1)
    expect_equal(sort(built$data[[1]]$x), sort(expected$likelihood))
    # A single model maps the fill to the likelihood component
    expect_setequal(
      built$plot$scales$get_scales("fill")$get_limits(),
      unique(expected$label)
    )
  }
})

test_that("plot_likelihoods facets fleet likelihood contributions from the packaged datasets", {
  for (case in packaged_likelihood_cases()) {
    p <- suppressMessages(plot_likelihoods(
      case$dat, by_fleet = TRUE, interactive = FALSE
    ))
    source <- likelihood_source(case$dat)
    components <- expected_components(source, by_fleet = TRUE)
    totals <- expected_totals(source, by_fleet = TRUE)
    expected <- dplyr::bind_rows(components, totals) |>
      dplyr::group_by(model, fleet, label) |>
      dplyr::summarise(likelihood = sum(likelihood, na.rm = TRUE), .groups = "drop") |>
      dplyr::arrange(model, fleet, label, likelihood)

    expect_s3_class(p, "ggplot")
    expect_gt(nrow(components), 0)
    expect_equal(sorted_plot_data(p, by_fleet = TRUE), expected)
    expect_equal(sum(p$data$label == "total"), nrow(totals))

    built <- ggplot2::ggplot_build(p)
    expect_setequal(built$layout$layout$fleet, expected$fleet)
    expect_equal(nrow(built$layout$layout), dplyr::n_distinct(expected$fleet))
    expect_equal(sort(built$data[[1]]$x), sort(expected$likelihood))
  }
})

test_that("plot_likelihoods summarises packaged dataset fleets into a Total facet", {
  for (case in packaged_likelihood_cases()) {
    p <- suppressMessages(plot_likelihoods(
      case$dat, by_fleet = TRUE, summarise_fleets = TRUE, interactive = FALSE
    ))
    source <- likelihood_source(case$dat)
    per_fleet <- dplyr::bind_rows(
      expected_components(source, by_fleet = TRUE),
      expected_totals(source, by_fleet = TRUE)
    )
    total_facet <- per_fleet |>
      dplyr::group_by(model, label) |>
      dplyr::summarise(likelihood = sum(likelihood), .groups = "drop") |>
      dplyr::mutate(fleet = "Total")

    plot_data <- p$data |> dplyr::ungroup()
    expect_s3_class(p, "ggplot")
    expect_s3_class(plot_data$fleet, "factor")
    expect_equal(levels(plot_data$fleet)[1], "Total")
    expect_equal(
      plot_data |>
        dplyr::filter(fleet == "Total") |>
        dplyr::mutate(fleet = as.character(fleet)) |>
        dplyr::select(model, label, likelihood, fleet) |>
        dplyr::arrange(model, label),
      total_facet |> dplyr::arrange(model, label)
    )
    # The per-fleet contributions are preserved alongside the Total facet.
    # Fleets absent from the original data ("None") are dropped to NA by the
    # fleet factor levels.
    expect_equal(
      plot_data |>
        dplyr::filter(fleet != "Total" | is.na(fleet)) |>
        dplyr::select(model, fleet, label, likelihood) |>
        dplyr::arrange(model, fleet, label, likelihood),
      per_fleet |>
        dplyr::mutate(
          fleet = factor(fleet, levels = c("Total", unique(case$dat$fleet)))
        ) |>
        dplyr::select(model, fleet, label, likelihood) |>
        dplyr::group_by(model, fleet, label) |>
        dplyr::summarise(likelihood = sum(likelihood, na.rm = TRUE), .groups = "drop") |>
        dplyr::arrange(model, fleet, label, likelihood)
    )

    built <- ggplot2::ggplot_build(p)
    expect_equal(as.character(built$layout$layout$fleet[1]), "Total")
    expect_equal(nrow(built$layout$layout), dplyr::n_distinct(plot_data$fleet))
  }
})

test_that("plot_likelihoods compares likelihood components across multiple SS3 models", {
  dat <- ss3_likelihood_data()
  models <- unique(dat$model)
  expect_length(models, 3)
  source <- likelihood_source(dat)

  # Model selection is pattern based, so "Simple" selects all three fixture
  # models
  p <- suppressMessages(plot_likelihoods(
    dat, model = "Simple", interactive = FALSE
  ))
  totals <- expected_totals(source)
  expected <- dplyr::bind_rows(expected_components(source), totals) |>
    dplyr::arrange(model, fleet, label, likelihood)

  expect_s3_class(p, "ggplot")
  expect_setequal(p$data$model, models)
  expect_equal(sum(p$data$label == "total"), length(models))
  expect_equal(sorted_plot_data(p), expected)

  built <- ggplot2::ggplot_build(p)
  expect_equal(nrow(built$layout$layout), 1)
  expect_equal(sort(built$data[[1]]$x), sort(expected$likelihood))
  # Multiple models map the fill to the model instead of the component
  expect_setequal(built$plot$scales$get_scales("fill")$get_limits(), models)

  p_fleet <- suppressMessages(plot_likelihoods(
    dat, model = "Simple", by_fleet = TRUE, interactive = FALSE
  ))
  fleet_totals <- expected_totals(source, by_fleet = TRUE)
  expected_fleet <- dplyr::bind_rows(
    expected_components(source, by_fleet=TRUE),
    fleet_totals
  ) |>
    dplyr::arrange(model, fleet, label, likelihood)

  expect_s3_class(p_fleet, "ggplot")
  expect_equal(sorted_plot_data(p_fleet, by_fleet=TRUE), expected_fleet)
  expect_equal(sum(p_fleet$data$label == "total"), nrow(fleet_totals))

  built_fleet <- ggplot2::ggplot_build(p_fleet)
  expect_setequal(built_fleet$layout$layout$fleet, expected_fleet$fleet)
  expect_equal(
    nrow(built_fleet$layout$layout),
    dplyr::n_distinct(expected_fleet$fleet)
  )
})
