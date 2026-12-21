#' Plot spawning potential ratio (SPR)
#'
#' @inheritParams plot_spawning_biomass
#' @param ref_line String or named vector. Reference point name (and value if
#' custom). When multiple models are being compared, a reference line for each
#' model will appear, if desired. The following options can be used to customize
#' the reference line:
#' 1. all lines are comparing same ref_line = "msy", ref_line = "target", ref_line = "unfished", etc
#' 2. custom input vector - ref_line = c("sable23_msy"=30, "sable25_msy"=40) -- user must indicate which model in label otherwise it will assign in order of dat
#' 3. input vector of labels - ref_line = c("msy", "target")
#'
#' Default: `r paste(deparse(formals(plot_spr)[["ref_line"]]), collapse = " ")`
#'
#' Options: (including, but not limited to) "target", "msy", and "unfished"
#' If the reference point is not found in the data, set ref_line = c("name" = value).
#'
#'
#' @param ylab String. Y-axis label to show.
#'
#' @returns A plot showing spawning potential ratio (SPR).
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
#' plot_spr(
#'   dat = stockplotr::example_data,
#'   group = NULL,
#'   interactive = FALSE,
#'   make_rda = FALSE,
#'   ylab = "SPR"
#' )
#' plot_spr(
#'   dat = stockplotr::example_data,
#'   facet = NULL,
#'   module = "DERIVED_QUANTITIES",
#'   interactive = FALSE,
#'   make_rda = FALSE,
#'   ylab = "(1-SPR)/(1-SPR_ref)"
#' )
plot_spr <- function(
  dat,
  geom = "line",
  group = NULL,
  facet = NULL,
  ref_line = "target",
  era = NULL,
  module = NULL,
  model = "all",
  interactive = TRUE,
  make_rda = FALSE,
  figures_dir = getwd(),
  ylab = NULL,
  ...
) {
  on.exit(clear_plot_selections(), add = TRUE)

  check_data(dat)

  # Filter data for spr
  prepared_data <- filter_data(
    dat = dat,
    label_name = "spr",
    geom = geom,
    era = era,
    group = group,
    facet = facet,
    module = module,
    model = model,
    scale_amount = 1,
    interactive = interactive,
    allow_multiple_models = TRUE
  ) |>
    # filter NA from year
    dplyr::filter(!is.na(year))

  if (nrow(prepared_data) == 0) {
    # We could potentially make this more informative if we know the model type
    # by reporting the common MODULE used by other packages (e.g., DERIVED_QUANTITIES
    # for SS3 models, or t.series for BAM models).
    cli::cli_alert(glue::glue("There is no data available to be plotted. Try selecting a different module."))
  }

  # Process data
  processed_data <- process_data(
    dat = prepared_data,
    group = group,
    facet = facet #
    # method = "sum"
  )
  prepared_data <- processed_data[[1]]
  group <- processed_data[2]
  facet <- processed_data[[3]]

  # Check if there is >1 label
  if (length(prepared_data$label) > 1) {
    prepared_data <- prepared_data |>
      # always select the first label if TRUE
      dplyr::filter(label == unique(label)[1])
  }

  # Override grouping variable when there is only NA's
  if (!is.null(group)) {
    if (group %notin% colnames(prepared_data)) group <- NULL
  }

  # inital base plot
  plt <- plot_timeseries(
    dat = prepared_data,
    y = "estimate",
    geom = geom,
    ylab = ylab,
    group = group,
    facet = facet,
    ...
  ) +
    ggplot2::geom_hline(
      yintercept = 1,
      color = "grey"
    ) +
    ggplot2::geom_hline(
      yintercept = 0,
      color = "grey"
    ) +
    add_reference_line(
      dat = dat,
      ref_line = ref_line,
      label = "spr",
      scale_amount = 1
    ) +
    theme_noaa()


  if (length(unique(prepared_data$group_var)) == 1) {
    plt <- plt + ggplot2::theme(legend.position = "none")
  }

  ### Make RDA ----
  if (make_rda) {
    # Obtain relevant key quantities for captions/alt text
    spr.start.year <- min(prepared_data$year)
    spr.end.year <- max(prepared_data$year)
    spr.min <- min(prepared_data$estimate) |> round(digits = 3)
    spr.max <- max(prepared_data$estimate) |> round(digits = 3)
    spr.ref.pt <- as.character(ref_line)

    # calculate & export key quantities
    export_kqs(
      spr.start.year,
      spr.end.year,
      spr.min,
      spr.ref.pt,
      dir = figures_dir
    )

    # Add key quantities to captions/alt text
    insert_kqs(
      spr.start.year,
      spr.end.year,
      spr.min,
      spr.max,
      spr.ref.pt,
      dir = figures_dir
    )

    create_rda(
      object = plt,
      # get name of function and remove "plot_" from it
      topic_label = gsub("plot_", "", utils::tail(as.character(sys.call()[[1]]), n = 1)),
      fig_or_table = "figure",
      dat = dat,
      dir = figures_dir,
      scale_amount = 1
    )
  }

  # Output final plot
  plt
}
