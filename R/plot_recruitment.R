#' Plot Recruitment
#'
#' @inheritParams plot_spawning_biomass
#' @param unit_label String. Units for recruitment
#'
#' Default: `r paste(deparse(formals(plot_recruitment)[["unit_label"]]), collapse = " ")`
#'
#' @returns A plot showing recruitment over time.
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
#' plot_recruitment(
#'   dat = stockplotr::example_data,
#'   unit_label = "metric tons",
#'   scale_amount = 100,
#'   interactive = TRUE,
#'   module = "TIME_SERIES",
#'   make_rda = FALSE
#' )
#' plot_recruitment(
#'   dat = stockplotr::example_data,
#'   era = "fore",
#'   unit_label = "kg",
#'   module = "TIME_SERIES",
#'   make_rda = FALSE
#' )
plot_recruitment <- function(
  dat,
  unit_label = NULL,
  scale_amount = 1,
  era = NULL,
  group = NULL,
  facet = NULL,
  # relative = FALSE,
  interactive = TRUE,
  module = NULL,
  model = "all",
  make_rda = FALSE,
  figures_dir = getwd()
) {
  on.exit(clear_plot_selections(), add = TRUE)

  check_data(dat)

  # Extract recruitment
  prepared_data <- filter_data(
    dat = dat,
    label_name = "recruitment$",
    geom = "line",
    era = era,
    group = group,
    facet = facet,
    interactive = interactive,
    module = module,
    model = model,
    scale_amount = scale_amount,
    allow_multiple_models = TRUE
  )
  # process data
  processed_data <- process_data(
    dat = prepared_data,
    group = group,
    facet = facet
  )
  recruitment <- processed_data[[1]]
  group <- processed_data[[2]]
  facet <- processed_data[[3]]

  if (is.null(unit_label)) {
    unit_label <- unique(prepared_data$unit)
    if (is.na(unit_label) || is.null(unit_label)) cli::cli_alert_warning("No unit label found in the data. Please provide a unit label using the 'unit_label' argument.")
  }

  recruitment_label <- label_magnitude(
    label = "Recruitment",
    unit_label = unit_label,
    scale_amount = scale_amount,
    legend = FALSE
  )

  # Check if contains 'rec devs' and filter out
  if (any(grepl("recruitment_deviations", unique(recruitment$label)))) {
    if (length(unique(recruitment$label)) > 1) {
      recruitment <- dplyr::filter(recruitment, !grepl("recruitment_deviations", label))
    } else {
      cli::cli_abort("Recruitment not present in selected module. Please re-run and select a new module.")
    }
  }
  if (length(unique(recruitment$label)) > 1) {
    recruitment <- recruitment |>
      tidyr::pivot_wider(
        id_cols = c(year, model, group_var, estimate_lower, estimate_upper),
        names_from = label,
        values_from = estimate
      )
    # change geom when error available
    geom <- "point"
  } else {
    recruitment <- recruitment |>
      dplyr::rename(predicted_recruitment = estimate) |>
      dplyr::select(-c(label))
    # change geom when pred. R available
    geom <- "line"
  }


  # Plot
  final <- plot_timeseries(
    dat = recruitment,
    x = "year",
    y = "predicted_recruitment",
    geom = geom,
    xlab = "Year",
    ylab = recruitment_label,
    group = group,
    facet = facet # ,
    # ...
  ) +
    theme_noaa()

  if ("expected_recruitment" %in% names(recruitment)) {
    final <- final +
      ggplot2::geom_line(
        data = recruitment,
        ggplot2::aes(x = year, y = expected_recruitment),
        color = "red",
        linewidth = 1
      )
    caption_label <- "recruitment.comp"
  } else {
    caption_label <- "recruitment"
  }

  # Plot vertical lines if era is not filtering
  # if (is.null(era)) {
  #   # Find unique era
  #   eras <- unique(filter_data$era)
  #   if (length(eras) > 1) {
  #     year_vlines <- c()
  #     for (i in 2:length(eras)) {
  #       erax <- filter_data |>
  #         dplyr::filter(era == eras[i]) |>
  #         dplyr::pull(year) |>
  #         min(na.rm = TRUE)
  #       year_vlines <- c(year_vlines, erax)
  #     }
  #   }
  #   final <- final +
  #     ggplot2::geom_vline(
  #       xintercept = year_vlines,
  #       color = "#999999"
  #     )
  # }

  # Make RDA
  if (make_rda) {
    # key quantities for all datasets (one or more models)
    recruitment.units <- as.character(unit_label)
    models_shown <- prepared_data$model |> unique()
    model_count <- length(models_shown)
    multimodel <- ifelse(model_count > 1, TRUE, FALSE)

    rec_colname <- ifelse(caption_label == "recruitment",
      "predicted_recruitment",
      "expected_recruitment")
    
    # key quantities for multimodel datasets
    if (multimodel){
      model_limits <- recruitment |>
        dplyr::group_by(model) |>
        dplyr::summarise(recruitment.start.year = as.integer(min(year)),
          recruitment.end.year = as.integer(max(year)),
          recruitment.min = round(min(.data[[rec_colname]]), digits = 3),
          recruitment.max = round(max(.data[[rec_colname]]), digits = 3))
      
      model_colors <- ifelse(caption_label == "recruitment",
        colorjam::closestRcolor(unique(ggplot2::layer_data(final, i = 2)$colour)),
      # LEFT OFF HERE- need option for when caption label = recruitment.comp
        # Need test dataset to see how lines and colors appear for multiple models
        # (is this function set up for multiple models if recruitment.comp is true?)
      )
      
      "Scatter plot showing the assessment model-estimated recruitment in recruitment.units for each year with a red line showing the predicted recruitment in recruitment.units for each year."
      alt_text1 <- paste(
        cli::format_inline("Line graph showing the assessment model-estimated recruitment in {recruitment.units} for each year for {model_count} assessment model{?s}. The x axis shows years and the y axis shows recruitment in {recruitment.units}."),
        paste(glue::glue_data(model_limits, "Model {model} is shown in {model_colors} and spans from {recruitment.start.year} to {recruitment.end.year}."), collapse = " "),
        paste(glue::glue_data(model_limits, "Model {model} recruitment spans from {recruitment.min} to {recruitment.max} {recruitment.units}."), collapse = " ")
      )
      
      model_names <- cli::cli_vec(
        models_shown,
        style = list("vec-sep2" = " and ", "vec-last" = ", and ")
      )

      caption1 <- ifelse(caption_label == "recruitment",
        cli::format_inline("Estimated recruitment by the {model_count} assessment model{?s} ({model_names}) for each year in {recruitment.units}."),
        cli::format_inline("Predicted and expected recruitment by the {model_count} assessment model{?s} ({model_names}) for each year in {recruitment.units}.")
      
        # alter insert_kqs() so it can insert the new alt text directly into a new column
      insert_kqs(
        multimodel = TRUE,
        plot_label = caption_label,
        multi_caption = caption1,
        multi_alttext = alt_text1)

        # TODO: decide whether to add multiple models' key quantities into the csv (via export_kqs()). A con of doing so would be potential confusion or incompatibility with extract_sis_data(), which assumes the final model's data is in that csv. And adding multiple models' data will also require better metadata labelling of each model to ensure clear identification.
      
    } else {
      recruitment.start.year <- min(recruitment$year)
      recruitment.end.year <- max(recruitment$year)
      recruitment.min <- min(recruitment$predicted_recruitment) |> round(digits = 3)
      recruitment.max <- max(recruitment$predicted_recruitment) |> round(digits = 3)

      # Add key quantities to captions/alt text
    insert_kqs(
      recruitment.units,
      recruitment.start.year,
      recruitment.end.year,
      recruitment.min,
      recruitment.max,
      dir = figures_dir
    )
      
        # calculate & export key quantities
    export_kqs(
      recruitment.units,
      recruitment.start.year,
      recruitment.end.year,
      recruitment.min,
      recruitment.max,
      dir = figures_dir
    )
    }

    create_rda(
      object = final,
      # get name of function and remove "plot_" from it
      topic_label = gsub("plot_", "", utils::tail(as.character(sys.call()[[1]]), n = 1)),
      fig_or_table = "figure",
      dat = dat,
      multimodel = multimodel,
      dir = figures_dir
    )
  }

  final
}
