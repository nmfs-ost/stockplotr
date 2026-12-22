#' Plot Abundance at Age
#'
#' @param dat Data frame. A data frame returned from \link[stockplotr]{convert_output}
#' @param facet Character vector. Column name or names used for faceting.
#' Set facet = "none" to summarize the data in a single plot.
#'
#' Default: `r paste(deparse(formals(plot_abundance_at_age)[["facet"]]), collapse = " ")`
#'
#' Options: Including, but not limited to: "year", "area", "fleet", "sex", "none",
#' NULL
#'
#' @param unit_label String. Abundance units
#'
#' Default: `r paste(deparse(formals(plot_abundance_at_age)[["unit_label"]]), collapse = " ")`
#'
#' @param scale_amount Number. A number describing how much to scale down the abundance at
#' age. Please choose a value ranging from 1-1,000,000,000 (one billion) in orders
#' of magnitude (e.g., 1, 10, 100, 1000, etc.). For example, scale_amount = 100
#' would scale down a value from 500,000 --> 5,000 and would report abundance in
#' hundreds of fish (if "fish" was the unit_label). This scale will be reflected
#' in the legend label if proportional is set to FALSE.
#'
#' Default: `r paste(deparse(formals(plot_abundance_at_age)[["scale_amount"]]), collapse = " ")`
#'
#' @param proportional Logical. TRUE/FALSE; set size of points relative to z when TRUE, point
#' size are relative to one another while when set to FALSE, point size
#' is relative to z
#'
#' Default: `r paste(deparse(formals(plot_abundance_at_age)[["proportional"]]), collapse = " ")`
#'
#' @param module (Optional) A string indicating the module_name found in `dat$module_name`.
#' If selecting >1 module, place them in a vector like c("module1", "module2").
#'
#' Default: `r paste(deparse(formals(plot_abundance_at_age)[["module"]]), collapse = " ")`
#'
#' If the interactive and >1 module_name is found, user will select the
#' module_name in the console. @seealso [filter_data()]
#' @param model Character vector. (Optional) Model name found in `dat$model`.
#' If selecting >1 model, place them in a vector like c("model1", "model2").
#'
#' Default: `r paste(deparse(formals(plot_abundance_at_age)[["model"]]), collapse = " ")` (all models). Set to NULL for interactive selection when available.
#' @param interactive A logical value indicating if the environment is interactive.
#'
#' Default: `r paste(deparse(formals(plot_abundance_at_age)[["interactive"]]), collapse = " ")`
#' @param make_rda Logical. TRUE/FALSE; indicate whether to produce an .rda file containing
#' a list with the figure/table, caption, and alternative text (if figure). If TRUE,
#' the .rda will be exported to the folder indicated in the argument "rda_dir".
#'
#' Default: `r paste(deparse(formals(plot_abundance_at_age)[["make_rda"]]), collapse = " ")`
#'
#' @param figures_dir Path. Folder containing the generated .rda files
#' ("rda_files") that will be created if the argument `make_rda` = TRUE.
#'
#' Default: `r paste(deparse(formals(plot_abundance_at_age)[["figures_dir"]]), collapse = " ")`
#'
#' @returns A plot showing total abundance (or numbers) at age.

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
#' @seealso [convert_output()], [filter_data()], [process_data()], [plot_aa()], [export_kqs()], [insert_kqs()], [create_rda()]
#'
#' @export
#'
#' @examples
#' plot_abundance_at_age(
#'   dat = stockplotr::example_data,
#'   facet = "growth_pattern",
#'   unit_label = "fish",
#'   scale_amount = 1000,
#'   proportional = TRUE
#' )
#' plot_abundance_at_age(
#'   dat = stockplotr::example_data,
#'   facet = "none",
#'   proportional = FALSE
#' )
plot_abundance_at_age <- function(
  dat,
  facet = NULL,
  unit_label = NULL,
  scale_amount = 1,
  proportional = TRUE,
  module = NULL,
  model = "all",
  interactive = TRUE,
  make_rda = FALSE,
  figures_dir = getwd()
) {
  on.exit(clear_plot_selections(), add = TRUE)

  check_data(dat)

  # Filter data
  b <- filter_data(
    dat = dat,
    label_name = "abundance",
    geom = "point",
    group = "age",
    module = module,
    model = model,
    scale_amount = scale_amount,
    interactive = interactive,
    allow_multiple_models = TRUE
  )

  # Create label for abundance units in legend
  if (is.null(unit_label)) {
    unit_label <- unique(b$unit)
    if (grepl("number", unit_label)) unit_label <- "fish"
    if (is.na(unit_label)) {
      cli::cli_alert_warning("No unit label found in the data. Please provide a unit label using the 'unit_label' argument.")
      unit_label <- ""
    }
  }
  abundance_label <- label_magnitude(
    label = "Abundance",
    unit_label = unit_label,
    scale_amount = scale_amount
  )

  if (!is.null(facet) && facet == "none") {
    data <- b |>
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
      dat = b,
      group = "age",
      facet = facet
    )
    data <- processed_data[[1]]
    group <- processed_data[[2]]
    facet <- processed_data[[3]]
  }


  # Check for extracted data, if not return warning and empty plot
  if (nrow(b) == 0) {
    cli::cli_alert_warning("No data found for abundance at age. Please check the input data.")
    return(
      ggplot2::ggplot()
    )
  }

  data <- data |>
    dplyr::mutate(age = as.numeric(age))

  # Plot data
  plot <- plot_aa(
    dat = data,
    facet = facet,
    label = abundance_label,
    proportional = proportional
  ) +
    average_age_line(
      dat = data,
      facet = facet
    )
  # export figure to rda if argument = T
  if (make_rda == TRUE) {
    # Obtain relevant key quantities for captions/alt text
    pop.naa.start.year <- min(data$year)
    pop.naa.end.year <- max(data$year)
    pop.naa.age.min <- min(data$age)
    pop.naa.age.max <- max(data$age)
    pop.naa.fish.min <- min(data$estimate) |> round(digits = 3)
    pop.naa.fish.max <- max(data$estimate) |> round(digits = 3)

    # calculate & export key quantities
    export_kqs(
      pop.naa.start.year,
      pop.naa.end.year,
      pop.naa.age.min,
      pop.naa.age.max,
      pop.naa.fish.min,
      pop.naa.fish.max,
      dir = figures_dir
    )

    # Add key quantities to captions/alt text
    insert_kqs(
      pop.naa.start.year,
      pop.naa.end.year,
      pop.naa.age.min,
      pop.naa.age.max,
      pop.naa.fish.min,
      pop.naa.fish.max,
      dir = figures_dir
    )

    create_rda(
      object = plot,
      dir = figures_dir,
      # get name of function and remove "plot_" from it
      topic_label = gsub("plot_", "", utils::tail(as.character(sys.call()[[1]]), n = 1)),
      fig_or_table = "figure",
      dat
    )
  }

  plot
}
