#' Plot natural mortality (M) at age
#'
#' @inheritParams plot_spawning_biomass
#'
#' @returns A plot showing natural mortality at age.
#'
#' @details The input is from an assessment model output file
#' translated to a standardized output (\link[stockplotr]{convert_output}).
#' There are options to return a `ggplot2` object or export an .rda object
#' containing associated caption and alternative text for the figure.
#'
#' Plotting and table functions remove `selected_model` and `selected_module`
#' from the global environment when they finish, including when they error.
#' Any existing global variables with these names are also removed.
#'
#' @seealso [convert_output()], [filter_data()], [process_data()], [plot_timeseries()], [export_kqs()], [insert_kqs()], [create_rda()]
#'
#' @export
#'
#' @examples
#' plot_natural_mortality(
#'   dat = stockplotr:::example_data,
#'   module = "Natural_Mortality",
#'   interactive = FALSE
#' )
plot_natural_mortality <- function(
  dat,
  group = NULL,
  facet = NULL,
  era = NULL,
  interactive = TRUE,
  module = NULL,
  model = "all",
  make_rda = FALSE,
  figures_dir = getwd(),
  ...
) {
  on.exit(clear_plot_selections(), add = TRUE)

  check_data(dat)

  # Extract natural mortality
  # if (is.null(group)) group <- "age"

  prepared_data <- filter_data(
    dat,
    label_name = "natural_mortality",
    era = era,
    group = group,
    facet = facet,
    geom = "line",
    interactive = interactive,
    module = module,
    model = model,
    allow_multiple_models = TRUE
  )

  # Set group back to NULL if it is age since this is an at age plot
  # if (group == "age") {
  #   prepared_data <- prepared_data |>
  #     dplyr::mutate(group_var = "1")
  #   group <- NULL
  # }

  # STOP if there are no ages -- indicating this is a single M and would not be plotted
  if (all(is.na(prepared_data$age))) cli::cli_abort("Natural mortality by age not found.")

  # Alert if group = "none"
  if (!is.null(group) && group == "none") {
    cli::cli_alert_warning("Setting group to 'none' is not functional for this plot. Setting group to NULL.")
    group <- NULL
  }
  # This process overrides grouping if it is inaccurate
  processing <- process_data(
    dat = prepared_data,
    group = "age",
    facet = c(group, facet)
  )

  processed_data <- processing[[1]]
  if (is.null(group)) {
    processed_data <- processed_data |>
      dplyr::mutate(group_var = "1") # set group var without anything since we are using group as age
  }

  if (!is.null(processing[[3]])) facet <- processing[[3]]
  # make sure group is the one input by user
  if (!is.null(group)) {
    group <- group
    processed_data <- processed_data |>
      dplyr::mutate(group_var = .data[[group]])
    # Remove grouping from facet bc included when run through process_data
    facet <- facet[grepl(group, facet)]
  }
  # Move first facet into group if group is NULL
  if (is.null(group) & length(facet) > 0) {
    group <- facet[1]
    facet <- facet[-1]
    processed_data <- processed_data |>
      dplyr::mutate(group_var = .data[[group]])
  }

  processed_data <- processed_data |>
    dplyr::mutate(age = as.numeric(age))

  plt <- plot_timeseries(
    dat = processed_data,
    x = "age",
    y = "estimate",
    geom = "line",
    xlab = "Age",
    ylab = "Natural Mortality",
    group = group,
    facet = facet
  )

  final <- plt + theme_noaa(discrete = TRUE)

  ### Make RDA ----
  if (make_rda) {
    # Obtain relevant key quantities for captions/alt text
    M.age.min <- min(processed_data$age)
    M.age.max <- max(processed_data$age)
    M.rate.min <- min(processed_data$estimate) |> round(digits = 3)
    M.rate.max <- max(processed_data$estimate) |> round(digits = 3)

    # calculate & export key quantities
    export_kqs(
      M.age.min,
      M.age.max,
      M.rate.min,
      M.rate.max,
      dir = figures_dir
    )

    # Add key quantities to captions/alt text
    insert_kqs(
      M.age.min,
      M.age.max,
      M.rate.min,
      M.rate.max,
      dir = figures_dir
    )

    create_rda(
      object = final,
      # get name of function and remove "plot_" from it
      topic_label = gsub("plot_", "", utils::tail(as.character(sys.call()[[1]]), n = 1)),
      fig_or_table = "figure",
      dat = dat,
      dir = figures_dir
    )
  }

  final
}
