#' Plot selectivity
#'
#' @inheritParams plot_spawning_biomass
#' @param unit_label units for length-based selectivity.
#'
#' Default: `r paste(deparse(formals(plot_selectivity)[["unit_label"]]), collapse = " ")`
#'
#' @returns A plot showing selectivity by age or length.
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
#' plot_selectivity(
#'   dat = stockplotr::example_data,
#'   interactive = TRUE,
#'   module = "AGE_SELEX",
#'   make_rda = FALSE
#' )
#' plot_selectivity(
#'   dat = stockplotr::example_data,
#'   module = "LEN_SELEX",
#'   unit_label = "cm",
#'   make_rda = FALSE
#' )
plot_selectivity <- function(
  dat,
  # type = "age",
  unit_label = NULL,
  group = NULL,
  facet = NULL,
  interactive = TRUE,
  module = NULL,
  model = "all",
  make_rda = FALSE,
  figures_dir = getwd(),
  ...
) {
  on.exit(clear_plot_selections(), add = TRUE)

  check_data(dat)

  # Extract selectivity
  prepared_data <- filter_data(
    dat = dat,
    label_name = "selectivity",
    geom = "line",
    era = NULL,
    group = group,
    facet = facet,
    interactive = interactive,
    module = module,
    model = model,
    allow_multiple_models = TRUE
  )

  if (is.null(unit_label)) {
    if (!any(grepl("length", prepared_data$label))) {
      unit_label <- "years"
    } else {
      unit_label <- unique(prepared_data$unit)
      if (is.na(unit_label) || is.null(unit_label)) cli::cli_alert_warning("No unit label found in the data. Please provide a unit label using the 'unit_label' argument.")
    }
  }

  # process data
  processed_data <- process_data(
    dat = prepared_data,
    group = "year",
    facet = c(group, facet)
  )

  if ("length_bins" %in% colnames(processed_data[[1]])) {
    prepared_data <- processed_data[[1]] |>
      dplyr::mutate(length_bins = as.numeric(length_bins))
    type <- "length"
  } else {
    prepared_data <- processed_data[[1]] |>
      dplyr::mutate(age = as.numeric(age))
    type <- "age"
  }

  groups <- processed_data[[2]]
  facets <- processed_data[[3]]

  if (any(facets == "age" | facets == "length_bins" | facets == "year")) {
    facets <- facets[!grepl("length_bins|age|year", facets)]
  }

  if (groups == "age" | groups == "length_bins" | groups == "year") {
    groups <- facets[1]
    facets <- facets[-1]
    prepared_data <- prepared_data |>
      dplyr::mutate(group_var = .data[[groups]])
    if (groups == "") {
      groups <- NULL
    }
  }

  # Check if there is >1 label
  if (length(unique(prepared_data$label)) > 1) {
    prepared_data <- prepared_data |>
      # always select the first label if TRUE
      dplyr::filter(label == unique(label)[1])
  }

  # Plot
  # TODO: left off here. Need to show fleets, models, other groupings
  final <- plot_timeseries(
    dat = prepared_data |> dplyr::filter(year == max(prepared_data$year, na.rm = TRUE)),
    x = ifelse(type == "length",
      "length_bins",
      "age"
    ),
    y = "estimate",
    geom = "line",
    xlab = ifelse(type == "length",
      glue::glue("Length ({unit_label})"),
      "Age"
    ),
    ylab = "Selectivity",
    group = groups,
    facet = facets,
    ...
  ) +
    theme_noaa()
  final


  # Make RDA
  if (make_rda) {
    # Obtain relevant key quantities for captions/alt text
    selectivity.type.cap <- ifelse(type == "length",
      "Length",
      "Age"
    )

    selectivity.type.low <- tolower(selectivity.type.cap)

    selectivity.x <- unit_label

    selectivity.start.year <- min(prepared_data$year)

    selectivity.end.year <- max(prepared_data$year)

    selectivity.x.min <- ifelse(type == "age",
      min(prepared_data$age),
      min(prepared_data$length_bins)
    ) |>
      as.numeric() |>
      round(digits = 3)

    selectivity.x.max <- ifelse(type == "age",
      max(prepared_data$age),
      max(prepared_data$length_bins)
    ) |>
      as.numeric() |>
      round(digits = 3)

    # calculate & export key quantities
    export_kqs(
      selectivity.type.cap,
      selectivity.type.low,
      selectivity.x.min,
      selectivity.x.max,
      selectivity.x,
      selectivity.start.year,
      selectivity.end.year,
      dir = figures_dir
    )

    # Add key quantities to captions/alt text
    insert_kqs(
      selectivity.type.cap,
      selectivity.type.low,
      selectivity.x.min,
      selectivity.x.max,
      selectivity.x,
      selectivity.start.year,
      selectivity.end.year,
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
