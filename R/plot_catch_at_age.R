#' Plot catch-at-age
#'
#' @inheritParams plot_abundance_at_age
#' @param unit_label String. Units of catch used to label the axis
#'
#' Default: `r paste(deparse(formals(plot_catch_at_age)[["unit_label"]]), collapse = " ")`
#'
#' @param scale_amount Number. A number describing how much to scale down the catch at
#' age. Please choose a value ranging from 1-1,000,000,000 (one billion) in orders
#' of magnitude (e.g., 1, 10, 100, 1000, etc.). For example, scale_amount = 100
#' would scale down a value from 500,000 --> 5,000 and would report catch in
#' hundreds of the 'unit_label'. This scale will be reflected
#' in the legend label if proportional is set to FALSE.
#'
#' Default: `r paste(deparse(formals(plot_catch_at_age)[["scale_amount"]]), collapse = " ")`
#'
#' @param era String. Era of data.
#'
#' Default: `r paste(deparse(formals(plot_catch_at_age)[["era"]]), collapse = " ")`
#'
#' Options: "early", "time", "fore" (forecast), or NULL (all data)
#'
#' @param interactive Logical. TRUE/FALSE; indicate whether the environment is interactive.
#'
#' Default: `r paste(deparse(formals(plot_catch_at_age)[["interactive"]]), collapse = " ")`
#'
#' @param module Character vector. (Optional) Module name found in `dat$module_name`.
#' If selecting >1 module, place them in a vector like c("module1", "module2").
#'
#' Default: `r paste(deparse(formals(plot_catch_at_age)[["module"]]), collapse = " ")`
#'
#' If the interactive and >1 module_name is found, user will select the
#' module_name in the console. @seealso [filter_data()]
#'
#' @returns A plot showing catch or landings at age
#'
#' @details This plot is made only when catch or landings are explicitly named
#' in the output file. The current plot function does not combine all sources of
#' catch.
#' 
#' Plotting and table functions remove `selected_model` and `selected_module`
#' from the global environment when they finish, including when they error.
#' Any existing global variables with these names are also removed.
#' 
#' The input is from an assessment model output file
#' translated to a standardized output (\link[stockplotr]{convert_output}).
#' There are options to return a `ggplot2` object or export an .rda object
#' containing associated caption and alternative text for the figure.
#'
#' @seealso [convert_output()], [filter_data()], [process_data()], [plot_aa()], [export_kqs()], [insert_kqs()], [create_rda()]
#'
#' @export
#' @examples
#' plot_catch_at_age(
#'   dat = stockplotr::example_data,
#'   facet = "fleet",
#'   unit_label = "fish",
#'   scale_amount = 100,
#'   interactive = FALSE,
#'   make_rda = FALSE,
#'   figures_dir = getwd()
#' )
#'
#' plot_catch_at_age(
#'   dat = stockplotr::example_data,
#'   facet = "none",
#'   unit_label = "mt",
#'   scale_amount = 100,
#'   interactive = FALSE,
#'   era = "fore",
#'   proportional = FALSE
#' )
plot_catch_at_age <- function(
  dat,
  facet = NULL,
  era = NULL,
  unit_label = NULL,
  scale_amount = 1,
  proportional = TRUE,
  interactive = TRUE,
  module = NULL,
  model = "all",
  make_rda = FALSE,
  figures_dir = getwd()
) {
  on.exit(clear_plot_selections(), add = TRUE)

  check_data(dat)

  # Filter data
  catch <- filter_data(
    dat = dat |>
      dplyr::filter(!is.na(age)),
    label_name = "catch|landings",
    era = era,
    geom = "point",
    group = "age",
    scale_amount = scale_amount,
    interactive = interactive,
    module = module,
    model = model,
    allow_multiple_models = TRUE
  )
  if (is.null(unit_label)) {
    unit_label <- unique(catch$unit)
    if (is.na(unit_label)) {
      cli::cli_alert_warning("No unit label found in the data. Please provide a unit label using the 'unit_label' argument.")
      unit_label <- ""
    }
  }
  # Create label for abundance units in legend
  catch_label <- label_magnitude(
    label = "catch",
    unit_label = unit_label,
    scale_amount = scale_amount,
    legend = TRUE
  )

  # Check for extracted data, if not return warning and empty plot
  if (nrow(catch) == 0) {
    cli::cli_alert_warning("No data found for catch at age. Please check the input data.")
    # Did you use a BAM model?
    cli::cli_abort("catch was not found in the data.")
  }
  if (!is.null(facet) && facet == "none") {
    data <- catch |>
      dplyr::group_by(year, age) |>
      dplyr::summarise(
        estimate = sum(estimate),
        estimate_lower = sum(estimate_lower),
        estimate_upper = sum(estimate_upper)
      )
    group <- NULL
    facet <- NULL
  } else {
    # Process data to recognize grouping and faceting variables
    processed_data <- process_data(
      dat = catch,
      group = "age",
      facet = facet
    )
    data <- processed_data[[1]]
    group <- processed_data[[2]]
    facet <- processed_data[[3]]
  }

  data <- data |>
    dplyr::mutate(age = as.numeric(age))

  # Plot data
  plot <- plot_aa(
    dat = data,
    facet = facet,
    label = catch_label,
    proportional = proportional
  ) +
    cohort_line(data)

  # export figure to rda if argument = T
  if (make_rda == TRUE) {
    # Obtain relevant key quantities for captions/alt text
    caa.start.year <- min(data$year)
    caa.end.year <- max(data$year)
    caa.age.min <- min(data$age)
    caa.age.max <- max(data$age)
    tot.catch.min <- min(data$estimate) |> round(digits = 3)
    tot.catch.max <- max(data$estimate) |> round(digits = 3)

    # calculate & export key quantities
    export_kqs(
      caa.start.year,
      caa.end.year,
      caa.age.min,
      caa.age.max,
      tot.catch.min,
      tot.catch.max,
      dir = figures_dir
    )

    # Add key quantities to captions/alt text
    insert_kqs(
      caa.start.year,
      caa.end.year,
      caa.age.min,
      caa.age.max,
      tot.catch.min,
      tot.catch.max,
      dir = figures_dir
    )

    create_rda(
      object = plot,
      # get name of function and remove "plot_" from it
      topic_label = gsub("plot_", "", utils::tail(as.character(sys.call()[[1]]), n = 1)),
      fig_or_table = "figure",
      dir = figures_dir,
      dat
    )
  }

  plot
}
