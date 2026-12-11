#' Plot fishing mortality timeseries
#'
#' @inheritParams plot_spawning_biomass
#'
#' @returns A plot showing fishing mortality over time.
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
#' @seealso [convert_output()], [filter_data()], [process_data()], [plot_timeseries()], [reference_line()], [export_kqs()], [insert_kqs()], [create_rda()]
#'
#' @export
#'
#' @examples
#' plot_fishing_mortality(
#'   dat = stockplotr:::example_data,
#'   ref_line = c("target" = 0.2),
#'   group = "fleet",
#'   interactive = FALSE,
#'   module = "TIME_SERIES"
#' )
#' plot_fishing_mortality(
#'   dat = stockplotr:::example_data,
#'   ref_line = c("target" = 0.2),
#'   group = "none",
#'   interactive = FALSE,
#'   module = "TIME_SERIES"
#' )
plot_fishing_mortality <- function(
  dat,
  geom = "line",
  group = NULL,
  facet = NULL,
  ref_line = "msy",
  era = NULL,
  module = NULL,
  model = "all",
  make_rda = FALSE,
  figures_dir = getwd(),
  interactive = TRUE,
  ...
) {
  on.exit(clear_plot_selections(), add = TRUE)

  check_data(dat)

  orig_group <- group
  orig_facet <- facet
  # Filter out data for fishing mortality
  prepared_data <- filter_data(
    dat = dat,
    label_name = "^fishing_mortality$",
    geom = geom,
    era = era,
    group = group,
    facet = facet,
    module = module,
    model = model,
    scale_amount = 1,
    interactive = interactive,
    allow_multiple_models = TRUE
  )
  # Process data
  processed_data <- process_data(
    dat = prepared_data,
    group = group,
    facet = facet
  )
  prepared_data <- processed_data[[1]]
  group <- processed_data[[2]]
  facet <- processed_data[[3]]

  # Create base plot
  plt <- plot_timeseries(
    dat = prepared_data,
    y = "estimate",
    geom = geom,
    ylab = "Fishing Mortality",
    group = group,
    facet = facet,
    ...
  )
  # Add reference line
  final <- plt +
    add_reference_line(
      dat = dat,
      ref_line = ref_line,
      label = "fishing_mortality"
    ) +
    theme_noaa()

  if (!is.data.frame(dat)) {
    if (!is.null(names(ref_line))) {
      if (any(
        grepl(
          glue::glue("^fishing_mortality_{ref_line}"),
          # TODO: make this check more efficient
          ifelse(is.data.frame(dat), dat[["label"]], sapply(dat, `[[`, "label"))
        )
      )) {
        final <- final + ggplot2::scale_color_discrete(breaks = names(dat))
      }
    }
  }

  ### Make RDA ----
  if (make_rda) {
    F.min <- calc_kqs(
      returned_kq = "F.min",
      prepared_data = prepared_data
    )
    F.max <- calc_kqs(
      returned_kq = "F.max",
      prepared_data = prepared_data
    )

    export_kqs(F.min, F.max, dir = figures_dir)
    insert_kqs(F.min, F.max, dir = figures_dir)

    F.ref.pt <- as.character(ref_line)
    F.start.year <- min(prepared_data$year)
    F.end.year <- max(prepared_data$year)

    F.terminal.year <- calc_kqs(
      returned_kq = "F.terminal.year",
      dat = dat,
      module = selected_module
    )

    F.target <- calc_kqs(
      returned_kq = "F.target",
      dat = dat
    )
    F.limit <- calc_kqs(
      returned_kq = "F.limit",
      dat = dat
    )
    F.terminal.est <- calc_kqs(
      returned_kq = "F.terminal.est",
      dat = dat,
      module = selected_module
    )
    F.terminal.min <- calc_kqs(
      returned_kq = "F.terminal.min",
      dat = dat,
      module = selected_module
    )
    F.terminal.max <- calc_kqs(
      returned_kq = "F.terminal.max",
      dat = dat,
      module = selected_module
    )
    F.MSY.terminal <- calc_kqs(
      returned_kq = "F.MSY.terminal",
      dat = dat
    )
    F.MSY.terminal.max <- calc_kqs(
      returned_kq = "F.MSY.terminal.max",
      dat = dat
    )
    F.MSY.terminal.min <- calc_kqs(
      returned_kq = "F.MSY.terminal.min",
      dat = dat
    )

    export_kqs(
      F.ref.pt,
      F.start.year,
      F.end.year,
      F.terminal.year,
      F.target,
      F.limit,
      F.terminal.est,
      F.terminal.min,
      F.terminal.max,
      F.MSY.terminal.max,
      F.MSY.terminal.min,
      F.MSY.terminal,
      dir = figures_dir
    )

    insert_kqs(
      F.ref.pt,
      F.start.year,
      F.end.year,
      F.terminal.year,
      F.target,
      F.limit,
      F.terminal.est,
      F.terminal.min,
      F.terminal.max,
      F.MSY.terminal.max,
      F.MSY.terminal.min,
      F.MSY.terminal,
      dir = figures_dir
    )

    create_rda(
      object = final,
      topic_label = "fishing_mortality", # ifelse(relative, "relative_fishing_mortality", "fishing_mortality"),
      fig_or_table = "figure",
      dat = dat,
      dir = figures_dir,
      ref_line = ifelse(!is.null(names(ref_line)), names(ref_line), ref_line),
      scale_amount = 1
    )
  }

  final
}
