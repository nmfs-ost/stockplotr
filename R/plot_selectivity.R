#' Plot selectivity
#'
#' @inheritParams plot_spawning_biomass
#' 
#' @param geom String. Type of plot to generate. 
#' Options are "line", "heatmap", or "ridge".
#' Default: "line"
#' 
#' @param contours Numeric. Vector of contour level to plot on heatmap geom.
#' If NULL, no contour lines are plotted. Only valid when `geom="heatmap"`
#' 
#' Default: NULL
#' 
#' @param unit_label units for length-based selectivity.
#'
#' Default: NULL
#'
#' @returns A plot showing selectivity by age or length.
#'
#' @details The input is from an assessment model output file
#' translated to a standardized output (\link[stockplotr]{convert_output}).
#' There are options to return a `ggplot2` object or export an .rda object
#' containing associated caption and alternative text for the figure.
#' Consecutive calendar years with exactly matching estimates at every age or
#' length are plotted once per model and indexing combination. The `block`
#' column labels each run by its year or year range. Missing years or changes
#' in the available ages or lengths start a new block.
#' If any block assignments are supplied, the entire block column (including
#' missing values) is preserved without automatic blocking or year collapsing.
#' Line and ridge plots show separate legend entries for each fleet and block
#' when fleet is available. Entries are grouped by fleet and use the same color
#' for the same block across fleets and models.
#' Blocks are detected before calling [process_data()] with `group = "block"`
#' for automatic grouping and facet detection. Its grouping metadata is used,
#' but the locally blocked rows are retained to preserve distinct time blocks.
#' Heatmaps and ridge plots use wrapped facets for requested and detected
#' indexing variables and separate panels for multiple models. Ridge plots
#' display selectivity against age or length for each year.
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
#'   contours = c(0.1, 0.5, 0.99),
#'   make_rda = FALSE
#' )
plot_selectivity <- function(
  dat,
  # type = "age",
  geom="line",
  contours = NULL,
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
  check_data(dat)

  geom <- match.arg(geom, c("line", "heatmap", "ridge"))

  # Extract selectivity
  prepared_data <- filter_data(
    dat = dat,
    label_name = "selectivity",
    geom = geom,
    era = NULL,
    group = group,
    facet = facet,
    interactive = interactive,
    module = module,
    model = model,
    allow_multiple_models = TRUE
  )

  # Check if there is >1 label
  if (length(unique(prepared_data$label)) > 1) {
    prepared_data <- prepared_data |>
      # always select the first label if TRUE
      dplyr::filter(label == unique(label)[1])
  }

  # Calculate selectivity blocks based on consecutive years of identcal
  # selectivity-at-bin estimates across grouping variables (sex, fleet, growt, etc.)
  # Written with the help of Copilot.
  type <- if ("length_bins" %in% names(prepared_data) &&
    any(!is.na(prepared_data$length_bins))) "length" else "age"
  
  bin <- if (type == "length") "length_bins" else "age"
  
  block_indexes <- setdiff(
    unique(c(group, facet, check_grouping(prepared_data))),
    c("none", "year", "age", "length_bins", "block")
  )
  block_groups <- unique(c("label", "model", block_indexes))
  prepared_data <- prepared_data |>
    dplyr::mutate(
      year = as.numeric(year),
      dplyr::across(dplyr::all_of(bin), as.numeric),
      dplyr::across(dplyr::all_of(block_indexes), as.character)
    ) |>
    dplyr::filter(!is.na(year), !is.na(.data[[bin]])) |>
    dplyr::arrange(year, .data[[bin]])
  
  if (nrow(prepared_data) == 0) {
    cli::cli_abort("No selectivity estimates with non-missing years and {bin} were found.")
  }
 
  selectivity_years <- range(prepared_data$year)

  if (!"block" %in% names(prepared_data) || all(is.na(prepared_data$block))) {
    year_blocks <- prepared_data |>
      dplyr::summarise(
        curve = list(dplyr::pick(dplyr::all_of(c(bin, "estimate")))),
        .by = dplyr::all_of(c(block_groups, "year"))
      ) |>
      dplyr::group_by(dplyr::across(dplyr::all_of(block_groups))) |>
      dplyr::arrange(year, .by_group = TRUE) |>
      dplyr::mutate(
        block = dplyr::consecutive_id(curve),
        block = cumsum(
          block != dplyr::lag(block, default = 0L) |
            year != dplyr::lag(year, default = dplyr::first(year) - 1) + 1
        )
      ) |>
      dplyr::group_by(dplyr::across(dplyr::all_of(c(block_groups, "block")))) |>
      dplyr::mutate(
        block = if (min(year) == max(year)) {
          as.character(min(year))
        } else {
          paste(min(year), max(year), sep = "-")
        }
      ) |>
      dplyr::ungroup() |>
      dplyr::select(-curve)

    prepared_data <- prepared_data |>
      dplyr::select(-dplyr::any_of("block")) |>
      dplyr::left_join(year_blocks, by = c(block_groups, "year")) |>
      dplyr::group_by(dplyr::across(dplyr::all_of(c(block_groups, "block")))) |>
      dplyr::ungroup()
  }
  prepared_data <- prepared_data |>
    dplyr::mutate(
      block = as.character(block),
      group_var = block
    )
  
  
  processed_data <- process_data(
    dat = prepared_data,
    group = "block",
    facet = facet
  )
  # prepared_data <- processed_data[[1]]
  groups <- processed_data[[2]]
  facets <- setdiff(
    unique(c(group, facet, groups, processed_data[[3]])),
    c("none", "year", "age", "length_bins", "block")
  )
  if (geom %in% c("heatmap", "ridge") && dplyr::n_distinct(prepared_data$model) > 1L) {
    facets <- unique(c(facets, "model"))
  }

  # Detection may discard blocks internally; preserve their original grouping.
  if (dplyr::n_distinct(prepared_data$block) > 1L ||
    any(groups %in% c("year", "age", "length_bins"))) {
    groups <- "block"
  }
  prepared_data <- prepared_data |>
    dplyr::mutate(group_var = if (is.null(groups)) "1" else .data[[groups]])

  if (is.null(unit_label)) {
    if (!any(grepl("length", prepared_data$label))) {
      unit_label <- "years"
    } else {
      unit_label <- unique(prepared_data$unit)
      if (is.na(unit_label) || is.null(unit_label)) cli::cli_alert_warning("No unit label found in the data. Please provide a unit label using the 'unit_label' argument.")
    }
  }

  # Plot
  # TODO: left off here. Need to show fleets, models, other groupings
  if(geom=="line"){
    final <- plot_timeseries(
      dat = prepared_data, # |> dplyr::filter(year == max(prepared_data$year, na.rm = TRUE)),
      x = bin,
      y = "estimate",
      geom = "line",
      xlab = ifelse(type == "length",
        glue::glue("Length ({unit_label})"),
        "Age"
      ),
      ylab = "Selectivity",
      group = groups,
      facet = facets
      # ...
    ) |>
    add_grouped_legend() +
    theme_noaa()


  }else if(geom=="heatmap"){

    final <- plot_heatmap(
      dat = prepared_data,
      y = bin,
      x = "year",
      z = "estimate",
      xlab = "Year",
      ylab = ifelse(type == "length",
        glue::glue("Length ({unit_label})"),
        "Age"
      ),
      facet = facets,
      show_contour = FALSE,
      contours = contours,
      ...
    ) +
      ggplot2::guides(fill = ggplot2::guide_colorbar("Selectivity"), color="none") +
      ggplot2::coord_cartesian(expand=0)+
      theme_noaa()

  }else if(geom=="ridge"){

    final <- ggplot2::ggplot() +
      ggridges::geom_density_ridges(
        data = prepared_data,
        ggplot2::aes(
          x = .data[[bin]],
          y = as.factor(.data[["block"]]),
          height = estimate,
          fill=.data[["block"]],
          color=.data[["block"]]
        ),
        alpha=0.5,
        stat="identity"
      )

    final <- add_grouped_legend(final) +
      ggplot2::labs(
        x = ifelse(type == "length",
          glue::glue("Length ({unit_label})"),
          "Age"
        ),
        y = "Block"
      )+
      facet_wrap_indexed(facets, scales="free_y") +
      theme_noaa()

  }

  # Make RDA
  if (make_rda) {
    # Obtain relevant key quantities for captions/alt text
    selectivity.type.cap <- ifelse(type == "length",
      "Length",
      "Age"
    )

    selectivity.type.low <- tolower(selectivity.type.cap)

    selectivity.x <- unit_label

    selectivity.start.year <- min(selectivity_years)

    selectivity.end.year <- max(selectivity_years)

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

  if (exists("selected_module")) {
    rm(selected_module, envir = .GlobalEnv)
  }

  if (exists("selected_model")) {
    rm(selected_model, envir = .GlobalEnv)
  }

  final
}
