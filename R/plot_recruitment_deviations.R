#' Plot recruitment deviations
#'
#' @inheritParams plot_spawning_biomass
#'
#' @returns A plot showing recruitment deviations relative to one, over time.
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
#' @note
#' All plotting functions automatically recognize indexing variables and will
#' use them in groupings and/or facetting.
#'
#' @seealso [convert_output()], [plot_error()], [filter_data()],
#' [process_data()], [export_kqs()], [insert_kqs()], [create_rda()]
#'
#' @export
#'
#' @examples
#' plot_recruitment_deviations(
#'   dat = stockplotr::example_data,
#'   interactive = FALSE,
#'   size = 1.5
#' )
#' plot_recruitment_deviations(
#'   dat = stockplotr::example_data,
#'   era = "early",
#'   interactive = FALSE,
#'   shape = 2
#' )
plot_recruitment_deviations <- function(
  dat,
  module = NULL,
  model = "all",
  era = NULL,
  interactive = TRUE,
  make_rda = FALSE,
  figures_dir = getwd(),
  ...
) {
  on.exit(clear_plot_selections(), add = TRUE)

  check_data(dat)

  # Filter data
  prepared_data <- filter_data(
    dat = dat,
    label_name = "recruitment_deviations",
    module = module,
    model = model,
    era = era,
    interactive = interactive,
    geom = "point",
    group = NULL,
    allow_multiple_models = TRUE
  )
  # Process data
  processed_data <- process_data(
    dat = prepared_data,
    group = "none",
    facet = NULL
  )
  prepared_data <- processed_data[[1]]
  group <- processed_data[[2]]
  facet <- processed_data[[3]]

  if (nrow(prepared_data) == 0) {
    cli::cli_abort("No recruitment deviations found in data.")
  }

  # Create final plot
  final <- plot_error(
    prepared_data,
    geom = "point",
    facet = if (length(unique(prepared_data$model)) > 1) "model" else NULL,
    xlab = "Year",
    ylab = "Recruitment Deviations",
    # size = 2
    ...
  ) +
    # ggplot2::facet_wrap(~ model, scales = "free_y") +
    theme_noaa()

  # Make RDA
  if (make_rda) {
    if (!is.data.frame(dat)) {
      selected_dat <- dat[[1]]
    } else {
      selected_dat <- dat
    }

 # key quantities for all datasets (one or more models)
    models_shown <- prepared_data$model |> unique()
    model_count <- length(models_shown)
    multimodel <- ifelse(model_count > 1, TRUE, FALSE)

 # key quantities for multimodel datasets
    if (multimodel){
      model_limits <- prepared_data |>
        dplyr::group_by(model) |>
        dplyr::summarise(recruit.dev.start.year = as.integer(min(year)),
          recruit.dev.end.year = as.integer(max(year)),
          recruit.dev.min = round(min(estimate), digits = 3),
          recruit.dev.max = round(max(estimate), digits = 3))
      
      alt_text1 <- paste(
        cli::format_inline("Scatterplot showing annual deviations in recruitment. Points have error bars and the dashed horizontal line at 0 represents no deviation from what would be estimated by the stock-recruit relationship. Positive values represent an increase in recruitment that year while negative values represent a decrease. The x axis shows year, and the y axis shows the recruitment deviation on a natural log scale."),
        paste(glue::glue_data(model_limits, "Model {model} spans from {recruit.dev.start.year} to {recruit.dev.end.year}."), collapse = " "),
        paste(glue::glue_data(model_limits, "Model {model} recruitment spans from {recruit.dev.min} to {recruit.dev.max}."), collapse = " ")
      )
      
      model_names <- cli::cli_vec(
        models_shown,
        style = list("vec-sep2" = " and ", "vec-last" = ", and ")
      )
      
      caption1 <- cli::format_inline("Annual deviations (on natural log scale) in the number of newly recruited fish estimated by the {model_count} assessment model{?s} ({model_names}) for each year.")

      # alter insert_kqs() so it can insert the new alt text directly into a new column
      insert_kqs(
        multimodel = TRUE,
        plot_label = "recruitment_deviations",
        multi_caption = caption1,
        multi_alttext = alt_text1)
      
    } else {
    recruit.dev.start.year <- min(prepared_data$year)
    recruit.dev.end.year <- max(prepared_data$year)
    recruit.dev.min <- min(prepared_data$estimate) |> round(digits = 3)
    recruit.dev.max <- max(prepared_data$estimate) |> round(digits = 3)

    # calculate & export key quantities
    export_kqs(
      recruit.dev.start.year,
      recruit.dev.end.year,
      recruit.dev.min,
      recruit.dev.max,
      dir = figures_dir
    )

    # Add key quantities to captions/alt text
    insert_kqs(
      recruit.dev.start.year,
      recruit.dev.end.year,
      recruit.dev.min,
      recruit.dev.max,
      dir = figures_dir
    )
  }

    create_rda(
      object = final,
      # get name of function and remove "plot_" from it
      topic_label = gsub("plot_", "", utils::tail(as.character(sys.call()[[1]]), n = 1)),
      fig_or_table = "figure",
      dat = selected_dat,
      multimodel = multimodel,
      dir = figures_dir
    )
    }

  final
}
