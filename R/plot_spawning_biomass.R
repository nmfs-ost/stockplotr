#' Plot spawning biomass (SB)
#'
#' Plot spawning biomass with a reference line as a dashed line. The figure can
#' also be made relative to this reference line rather than in absolute units.
#'
#' @param dat Data frame or list. A tibble or named list of tibbles (input as `list()`)
#' returned from \link[stockplotr]{convert_output}.
#'
#' If inputting a list of tibbles, the first tibble's reference point defined
#' in `ref_line` is used to plot a reference line or calculate relative spawning biomass.
#' @param geom String. Geom used for the plot.
#'
#' Default: `r paste(deparse(formals(plot_spawning_biomass)[["geom"]]), collapse = " ")`.
#'
#' Options: "line", "point", or "area"
#' @param group String. Single column that groups the data.
#'
#' Set group = "none" to summarize data over all indexing values.
#'
#' Default: `r paste(deparse(formals(plot_spawning_biomass)[["group"]]), collapse = " ")`
#' Options: Including, but not limited to: "year", "area", "fleet", "sex", "none", NULL
#'
#' @param facet Character vector. Column name or names used for faceting.
#'
#' Default: `r paste(deparse(formals(plot_spawning_biomass)[["facet"]]), collapse = " ")`
#' @param era String. Era of data.
#'
#' Default: `r paste(deparse(formals(plot_spawning_biomass)[["era"]]), collapse = " ")`
#'
#' Options: "early", "time", "fore" (forecast), or NULL (all data)
#' @param ref_line String or named vector. Reference point name (and value if
#' custom). When multiple models are being compared, a reference line for each
#' model will appear, if desired. The following options can be used to customize
#' the reference line:
#' 1. all lines are comparing same ref_line = "msy", ref_line = "target", ref_line = "unfished", etc
#' 2. custom input vector - ref_line = c("sable23_msy"=30, "sable25_msy"=40) -- user must indicate which model in label otherwise it will assign in order of dat
#' 3. input vector of labels - ref_line = c("msy", "target")
#'
#' Default: `r paste(deparse(formals(plot_spawning_biomass)[["ref_line"]]), collapse = " ")`
#'
#' Options: (including, but not limited to) "target", "msy", and "unfished"
#' If the reference point is not found in the data, set ref_line = c("name" = value).
#' 
#' @param unit_label String. Spawning biomass unit as indicated from the data.
#' When setting a unit of pounds please use one of the following keywords:
#' "lbs", "pounds", "lb". For example "1000s of lbs" would still be recognized
#' as pounds. Do not set unit_label to the desired order of magnitude, rather the
#' unit label reflected in the data. Please refer to the argument `scale_amount`.
#'
#' Default: `r paste(deparse(formals(plot_spawning_biomass)[["unit_label"]]), collapse = " ")`
#' 
#' @param lbs `r lifecycle::badge('deprecated')` Logical. TRUE/FALSE; indicate whether to convert the y-axis values from
#' kilograms to pounds. The default units match the default in the
#' unit_label argument - 'mt'. -- Deprecate
#'
#' Default: `r paste(deparse(formals(plot_spawning_biomass)[["lbs"]]), collapse = " ")`
#' 
#' @param module Character vector. (Optional) Module name found in `dat$module_name`.
#' If selecting >1 module, place them in a vector like c("module1", "module2").
#'
#' Default: `r paste(deparse(formals(plot_spawning_biomass)[["module"]]), collapse = " ")`
#'
#' If the interactive and >1 module_name is found, user will select the
#' module_name in the console. @seealso [filter_data()]
#' 
#' @param model Character vector. (Optional) Model name found in `dat$model`.
#' If selecting >1 model, place them in a vector like c("model1", "model2").
#'
#' Default: `r paste(deparse(formals(plot_spawning_biomass)[["model"]]), collapse = " ")`
#' 
#' Options: "all" for all models, "NULL" for interactive selection when available.
#' 
#' @param scale_amount Number. A number to scale the y-axis values. If > 1, the
#'  magnitude of the scale amount will be added to the unit label
#'  (e.g. scale_amount = 1000 with a unit label of "1000s of lbs" will result
#'   in "thousands of 1000s of lbs")
#'
#' Default: `r paste(deparse(formals(plot_spawning_biomass)[["scale_amount"]]), collapse = " ")`
#' 
#' @param relative Logical. TRUE/FALSE; specify whether to set y-axis values relative to
#' the ref_line value.
#'
#' Default: `r paste(deparse(formals(plot_spawning_biomass)[["relative"]]), collapse = " ")`
#' 
#' @param make_rda Logical. TRUE/FALSE; indicate whether to save the object and
#' make an automated caption and alternative text in the form of an `rda` object. If TRUE,
#' the rda will be exported to the folder indicated in the argument "figures_dir".
#'
#' Default: `r paste(deparse(formals(plot_spawning_biomass)[["make_rda"]]), collapse = " ")`.
#' 
#' @param figures_dir Path. Path to the "figures" folder.
#'
#' Default: `r paste(deparse(formals(plot_spawning_biomass)[["figures_dir"]]), collapse = " ")`
#'
#' The folder is created within the path if it does not exist.
#' 
#' @param interactive Logical. TRUE/FALSE; indicate whether the environment is interactive.
#'
#' Default: `r paste(deparse(formals(plot_spawning_biomass)[["interactive"]]), collapse = " ")`
#' 
#' @param ... Arguments called from \link[ggplot2]{geom_line} or \link[ggplot2]{geom_point}
#'
#' @return A plot showing spawning biomass over time.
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
#' use them in groupings and/or facetting. @seealso [process_data()].
#'
#' @seealso [convert_output()], [plot_timeseries()], [calculate_reference_point()], [reference_line()], [filter_data()], [process_data()], [export_kqs()], [insert_kqs()], [create_rda()]
#'
#' @export
#'
#' @examples
#' plot_spawning_biomass(
#'   dat = stockplotr::example_data,
#'   geom = "line",
#'   ref_line = "msy",
#'   unit_label = "mt",
#'   scale_amount = 1000,
#'   interactive = FALSE,
#'   module = "TIME_SERIES",
#'   linewidth = 1.5
#' )
#' plot_spawning_biomass(
#'   dat = stockplotr::example_data,
#'   ref_line = c("target" = 10),
#'   interactive = FALSE,
#'   module = "TIME_SERIES"
#' )
#' \dontrun{
#' plot_spawning_biomass(
#'   dat = list("2023" = model1, "2025" = model2),
#'   ref_line = c("SBF30" = 1500, "SBF40" = 2300)
#' )
#' }
plot_spawning_biomass <- function(
  dat,
  geom = "line",
  group = NULL,
  facet = NULL,
  ref_line = "msy",
  unit_label = NULL,
  era = NULL,
  lbs = lifecycle::deprecated(),
  module = NULL,
  model = "all",
  scale_amount = 1,
  relative = FALSE,
  make_rda = FALSE,
  figures_dir = getwd(),
  interactive = TRUE,
  ...
) {
  on.exit(clear_plot_selections(), add = TRUE)

  check_data(dat)

  if (relative & scale_amount > 1) {
    cli::cli_alert_warning("Scale amount is not applicable when relative = TRUE. Resetting scale_amount to 1.")
    scale_amount <- 1
  }

  # Filter data for spawning biomass
  prepared_data <- filter_data(
    dat = dat,
    label_name = ifelse(relative, glue::glue("spawning_biomass_spawning_biomass_{ref_line}|spawning_biomass_ratio"), "^spawning_biomass$"),
    geom = geom,
    era = era,
    group = group,
    facet = facet,
    module = module,
    model = model,
    scale_amount = scale_amount,
    interactive = interactive,
    allow_multiple_models = TRUE
  )
  # extract unit if unit_label is null and set lbs to F by default
  lbs <- FALSE
  if (is.null(unit_label)) {
    unit_label <- unique(prepared_data$unit)
    if (is.na(unit_label) || is.null(unit_label)) cli::cli_alert_warning("No unit label found in the data. Please provide a unit label using the 'unit_label' argument.")
  } else {
    if (grepl("lbs|pounds|lb", unit_label, ignore.case = TRUE)) lbs <- TRUE
  }

  spawning_biomass_label <- ifelse(
    relative,
    yes = "Relative spawning biomass",
    no = {
      label_magnitude(
        label = "Spawning Biomass",
        unit_label = unit_label,
        scale_amount = scale_amount,
        legend = TRUE
      )
    }
  )

  if (relative) {
    if (nrow(prepared_data) == 0) {
      cli::cli_abort("No data found for relative biomass. Please check that your data contains a label for 'biomass_biomass_unfished'.")
      stop()
    }
  }

  # process the data for grouping
  processing <- process_data(
    dat = prepared_data,
    group = group,
    facet = facet,
    lbs = lbs
  )
  # variable <- processing[[1]]
  plot_data <- processing[[1]]
  group <- processing[[2]]
  if (!is.null(processing[[3]])) facet <- processing[[3]]

  # Override grouping variable when there is only NA's
  if (!is.null(group)) {
    if (group %notin% colnames(plot_data)) group <- NULL
  }

  plt <- plot_timeseries(
    dat = plot_data,
    y = "estimate",
    geom = geom,
    ylab = spawning_biomass_label,
    group = group,
    # add check in case facet is returned as character(0)
    facet = if (length(facet) > 0) facet else NULL,
    ...
  )
  # Add reference line
  if (relative) {
    # don't add any reference line here and just add theme for final plot
    final <- plt + theme_noaa()
  } else {
    final <- plt +
      add_reference_line(
        dat = dat |> dplyr::filter(model %in% selected_model),
        ref_line = ref_line,
        label = "spawning_biomass",
        lbs = lbs,
        scale_amount = scale_amount
      ) +
      theme_noaa()
  }

  if (!is.data.frame(dat)) {
    if (!is.null(names(ref_line))) {
      if (any(
        grepl(
          glue::glue("^spawning_biomass_{ref_line}"), # ifelse(is.null(names(ref_line)), x, names(ref_line))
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
    if (relative) {
      rel.ssb.min <- calc_kqs(
        returned_kq = "rel.ssb.min",
        final = final
      )


      rel.ssb.max <- calc_kqs(
        returned_kq = "rel.ssb.max",
        final = final
      )

      # calculate & export key quantities
      export_kqs(rel.ssb.min, rel.ssb.max, dir = figures_dir)

      # Add key quantities to captions/alt text
      insert_kqs(rel.ssb.min, rel.ssb.max, dir = figures_dir)
    } else {
      ssb.min <- min(plot_data$estimate) |> round(digits = 3)
      ssb.max <- max(plot_data$estimate) |> round(digits = 3)

      export_kqs(ssb.min, ssb.max, dir = figures_dir)
      insert_kqs(ssb.min, ssb.max, dir = figures_dir)
    }

    # Obtain relevant key quantities for captions/alt text
    ssb.ref.pt <- as.character(ref_line)
    ssb.units <- as.character(unit_label)
    ssb.start.year <- min(plot_data$year)
    ssb.end.year <- max(plot_data$year)

    # calculate & export key quantities
    export_kqs(
      ssb.ref.pt,
      ssb.units,
      ssb.start.year,
      ssb.end.year,
      dir = figures_dir
    )

    # Add key quantities to captions/alt text
    insert_kqs(
      ssb.ref.pt,
      ssb.units,
      ssb.start.year,
      ssb.end.year,
      dir = figures_dir
    )

    create_rda(
      object = final,
      topic_label = ifelse(relative, "relative_spawning_biomass", "spawning_biomass"),
      fig_or_table = "figure",
      dat = rp_dat,
      dir = figures_dir,
      ref_line = ifelse(!is.null(names(ref_line)), names(ref_line), ref_line),
      scale_amount = scale_amount
    )
  }

  # Output final plot
  final
}
