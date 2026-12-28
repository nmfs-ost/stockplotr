#############################
# Utility functions for plotting
#############################

#' Plot time series trends
#'
#' @param dat Data frame. Filtered data frame from standard output file(s) preformatted for
#'  the target label from \link[stockplotr]{filter_data}
#' @param x String. Column name of data used to plot on the x-axis
#'
#' Default: `r paste(deparse(formals(plot_timeseries)[["x"]]), collapse = " ")`
#' @param y String. Column name of data used to plot on the y-axis
#'
#' Default: `r paste(deparse(formals(plot_timeseries)[["y"]]), collapse = " ")`
#'
#' @param geom String. Type of geom to use for plotting found in ggplot2 (e.g. "point",
#' "line", etc.).
#'
#' Default: `r paste(deparse(formals(plot_timeseries)[["geom"]]), collapse = " ")`
#'
#' Options: "point" and "area"
#' @param xlab String. X-axis label
#'
#' Default: `r paste(deparse(formals(plot_timeseries)[["xlab"]]), collapse = " ")`
#' @param ylab String. Y-axis label. If NULL, it will be set to the name
#'  of `y`.
#'
#' Default: `r paste(deparse(formals(plot_timeseries)[["ylab"]]), collapse = " ")`
#' @param group String. Single column that groups the data.
#' Currently can only have one level of grouping.
#'
#' Default: `r paste(deparse(formals(plot_timeseries)[["group"]]), collapse = " ")`
#' Options: Including, but not limited to: "year", "area", "fleet", "sex", "none", NULL
#'
#' @param facet Character vector. Column name or names used for faceting
#' (e.g. "year", "area", etc.)
#'
#' Default: `r paste(deparse(formals(plot_timeseries)[["facet"]]), collapse = " ")`
#' @param ... Inherited arguments from internal functions from ggplot2::geom_xx
#'
#'
#' @returns Create a time series plot for a stock assessment report.
#' @details The user can create a line, point, or area plot, where the x-axis is
#' year and y can vary for any time series quantity. Currently, grouping is
#' restricted to one group where faceting can be any number of facets.
#'
#' @export
#'
#' @examples
#' # Total biomass over time, prepared as the plot_*() functions do
#' dat <- filter_data(
#'   dat = stockplotr::example_data,
#'   label_name = "^biomass$",
#'   geom = "line",
#'   module = "TIME_SERIES",
#'   interactive = FALSE
#' )
#' processed <- process_data(dat)
#' plot_timeseries(
#'   dat = processed[[1]],
#'   ylab = "Biomass (mt)",
#'   group = processed[[2]],
#'   facet = processed[[3]]
#' ) +
#'   theme_noaa()
plot_timeseries <- function(
  dat,
  x = "year",
  y = "estimate",
  geom = "line",
  xlab = "Year",
  ylab = NULL,
  group = NULL,
  facet = NULL,
  ...
) {
  # Start plot
  plot <- ggplot2::ggplot()

  # Add geom
  plot <- switch(geom,
    "point" = {
      plot +
        ggplot2::geom_point(
          data = dat,
          ggplot2::aes(
            .data[[x]],
            .data[[y]],
            color = model,
            shape = group_var
          ),
          ...
        )
    },
    "line" = {
      plot +
        # if (any(c("estimate_lower", "estimate_upper") %in% colnames(dat))){
        ggplot2::geom_ribbon(
          dat = dat |> dplyr::filter(!is.na(estimate_lower)),
          ggplot2::aes(
            x = .data[[x]],
            ymin = estimate_lower,
            ymax = estimate_upper,
            fill = {
              if (length(unique(.data[["model"]])) > 1) {
                if (length(unique(.data[["group_var"]])) == 1) {
                  model
                } else {
                  interaction(model, group_var)
                }
              } else {
                group_var
              }
            }
          ),
          alpha = 0.3 # ,
          # show.legend = ifelse(all(is.na(dat$estimate_lower)), FALSE, TRUE)
        ) +
        # }
        ggplot2::geom_line(
          data = dat,
          ggplot2::aes(
            x = .data[[x]],
            y = .data[[y]],
            color = {
              if (length(unique(.data[["model"]])) > 1) {
                interaction(model, group_var)
              } else if (length(unique(.data[["group_var"]])) > 1) {
                group_var
              } else {
                NULL # .data[[group]]
              }
            }
          ),
          # show.legend = FALSE, #ifelse(all(is.na(dat$estimate_lower)), TRUE, FALSE),
          ...
        )
    },
    "area" = {
      plot +
        ggplot2::geom_area(
          data = dat,
          ggplot2::aes(
            x = .data[[x]],
            y = .data[[y]],
            fill = interaction(model, group_var) # model
          ),
          position = "identity",
          alpha = 0.5,
          ...
        )
    }
  )

  # Add labels to axis and legend
  if (length(unique(dat$model)) > 1 & !is.null(group)) {
    labs <- plot + ggplot2::labs(
      x = xlab,
      y = ylab,
      color = "Model",
      linetype = cap_first_letter(group),
      fill = cap_first_letter(group),
      shape = cap_first_letter(group)
    ) +
      ggplot2::theme(legend.title = ggplot2::element_blank())
  } else {
    if (length(unique(dat$model)) > 1) {
      color_lab <- "Model"
    } else {
      if (!is.null(group)) {
        color_lab <- group
      } else {
        color_lab <- NULL
      }
    }
    # color_lab <- ifelse(length(unique(dat$model)) > 1, "Model", group)
    labs <- plot + ggplot2::labs(
      x = xlab,
      y = ylab,
      color = cap_first_letter(color_lab),
      linetype = cap_first_letter(group),
      fill = cap_first_letter(group),
      shape = cap_first_letter(group)
    )
  }

  # Remove linetype or point when there is no grouping
  if (is.null(group) & length(unique(dat$model)) == 1) {
    labs <- switch(geom,
      "line" = labs + ggplot2::guides(linetype = "none"),
      "point" = labs + ggplot2::guides(shape = "none"),
      # return plot if option beyond line and point for now
      labs
    )
  }

  # Calc axis breaks
  x_n_breaks <- axis_breaks(dat[[x]])
  breaks <- ggplot2::scale_x_continuous(
    breaks = x_n_breaks,
    guide = ggplot2::guide_axis(
      minor.ticks = TRUE
    )
  )

  exp_lims <- TRUE
  # min, max y axis value
  min_y <- min(dat[[y]], na.rm = TRUE)
  max_y <- max(dat[[y]], na.rm = TRUE)

  # if both min and max y values are negative, check if the distance to zero is greater than 50% of the span of the y-axis values. If so, set exp_lims to FALSE to avoid expanding the limits to include zero.
  if (min_y < 0 & max_y < 0) {
    span <- max_y - min_y
    dist_to_zero <- abs(max_y)
    perc_of_plot <- -(max_y - span)
    cli::cli_alert_info("Estimates are negative.")
    cli::cli_alert_info("If estimates were log-transformed, please update the y axis label for accuracy.")
    cli::cli_alert_info("Example: log({ylab})")
    if (perc_of_plot > 50) {
      exp_lims <- FALSE
    }
  }

  y_limits <- if (exp_lims) ggplot2::expand_limits(y = 0) else NULL

  # Put together final plot
  final <- labs + breaks + y_limits +
    ggplot2::scale_y_continuous(
      labels = scales::label_comma()
    )

  # Remove legend if no group is selected
  if (is.null(group) & is.data.frame(dat) & any("label" %in% unique(dat$model)) | length(unique(dat$model)) == 1) {
    final <- final + ggplot2::theme(legend.position = "none")
  }

  # Check if facet(s) are desired
  if (!is.null(facet) & length(facet) > 0) {
    final <- final + facet_wrap_indexed(facet, normalize = FALSE)
  }
  final
}

#------------------------------------------------------------------------------

#' Create plot with error
#'
#' @inheritParams plot_timeseries
#' @param geom String. Type of geom to use for plotting found in ggplot2 (e.g. "point",
#' "line", etc.).
#'
#' Default: `r paste(deparse(formals(plot_error)[["geom"]]), collapse = " ")`
#'
#' Options: "point" and "area"
#'
#' @param hline Logical. TRUE/FALSE; indicate whether to place a horizontal line at 1
#'
#' Default: `r paste(deparse(formals(plot_error)[["hline"]]), collapse = " ")`
#' @param ... Inherited arguments from internal functions from ggplot2::geom_xx
#'
#' @returns Create a plot with error for a stock assessment report.
#' @details The user can create a line, point, or area plot, where the x-axis is
#' year and y can vary for any time series quantity. Currently, grouping is
#' restricted to one group where faceting can be any number of facets.
#'
plot_error <- function(
  dat,
  x = "year",
  y = "estimate",
  geom = "point",
  group = NULL,
  facet = NULL,
  xlab = "Year",
  ylab = NULL,
  hline = TRUE,
  ...
) {
  plot <- plot_timeseries(
    dat = dat,
    x = x,
    y = y,
    geom = geom,
    xlab = xlab,
    ylab = ylab,
    group = group,
    facet = facet,
    colour = "black",
    ...
  ) +
    ggplot2::geom_segment(
      data = dat,
      ggplot2::aes(
        x = .data[[x]],
        y = .data[[y]],
        yend = estimate_upper
      ),
      color = "#5798fa",
      alpha = 0.5
    ) +
    ggplot2::geom_segment(
      data = dat,
      ggplot2::aes(
        x = .data[[x]],
        y = .data[[y]],
        yend = estimate_lower
      ),
      color = "#5798fa",
      alpha = 0.5
    )
  if (hline) {
    plot <- plot +
      ggplot2::geom_hline(
        yintercept = 0,
        linewidth = 1,
        linetype = "solid", # "dashed",
        colour = "#6e6e6e"
      )
  }
  plot
}

#------------------------------------------------------------------------------

#' Create "at-age" plot
#'
#' @inheritParams plot_timeseries
#' @param y String. Column name of data used to plot on the y-axis
#'
#' Default: `r paste(deparse(formals(plot_aa)[["y"]]), collapse = " ")`
#' @param z String. Column name of data used to control the size of the
#' bubbles
#'
#' Default: `r paste(deparse(formals(plot_aa)[["z"]]), collapse = " ")`
#' @param label String. Label for the size of the bubbles
#'
#' Default: `r paste(deparse(formals(plot_aa)[["label"]]), collapse = " ")`
#'
#' @param xlab String. X-axis label
#'
#' Default: `r paste(deparse(formals(plot_aa)[["xlab"]]), collapse = " ")`
#' @param ylab String. Y-axis label
#'
#' Default: `r paste(deparse(formals(plot_aa)[["ylab"]]), collapse = " ")`
#' @param facet Character vector. Column name or names used for faceting.
#' It is not recommended to include more than one facet due to the complexity
#' of the plot.
#'
#' Default: `r paste(deparse(formals(plot_aa)[["facet"]]), collapse = " ")`
#'
#' Options: Including, but not limited to: "sex", "area", "fleet"
#' @param proportional Logical. TRUE/FALSE; set size of points relative to z when TRUE, point
#' size are relative to one another while when set to FALSE, point size
#' is relative to z
#'
#' Default: `r paste(deparse(formals(plot_aa)[["proportional"]]), collapse = " ")`
#' @param ... Inherited arguments from internal functions from
#' \link[ggplot2]{geom_point}
#'
#' @returns Create a plot of abundance at age for a stock assessment report.
#' @export
#' @examples \dontrun{
#' plot_aa(dat)
#' }
plot_aa <- function(
  dat,
  x = "year",
  y = "age",
  z = "estimate",
  label = "Abundance",
  xlab = "Year",
  ylab = "Age",
  facet = NULL,
  proportional = TRUE,
  ...
) {
  # Make sure age is numeric
  dat <- dat |>
    dplyr::mutate(
      age = as.numeric(age),
      # zvar = .data[[z]],
      zvar = if (proportional) sqrt(.data[[z]]) else .data[[z]]
    )
  # Caclaulate x-axis breaks
  x_n_breaks <- axis_breaks(dat[[x]])
  # Calculate y-axis breaks
  y_n_breaks <- axis_breaks(dat[[y]])

  # Initialize gg plot
  plot <- ggplot2::ggplot() +
    # Add geom
    ggplot2::geom_point(
      data = dat,
      ggplot2::aes(
        x = .data[[x]],
        y = .data[[y]],
        size = zvar
      ),
      shape = 21,
      alpha = 0.3,
      color = "black",
      fill = "gray40"
      # ...
    ) +
    ggplot2::labs(
      x = xlab,
      y = ylab,
      size = label
    ) +
    ggplot2::scale_size(
      # range = c(0.2, 10),
      # name = label,
      labels = scales::label_comma()
    ) +
    # Add axis breaks
    ggplot2::scale_x_continuous(
      breaks = x_n_breaks,
      guide = ggplot2::guide_axis(minor.ticks = TRUE)
    ) +
    ggplot2::scale_y_continuous(
      breaks = y_n_breaks,
      guide = ggplot2::guide_axis(minor.ticks = TRUE)
      # limits = c(min(.data[[y]]), max(.data[[y]])),
      # expand = c(0, NA)
    ) +
    # ggplot2::coord_cartesian(expand = FALSE)
    # add noaa theme
    theme_noaa()

  if (proportional) {
    plot <- plot +
      # Remove legend since circles are calculated
      # proportionally to catch and not exactly catch
      ggplot2::theme(legend.position = "none")
  }

  # Facet plot if groups are present
  if (!is.null(facet)) {
    if (length(unique(dat$model)) > 1) facet <- c(facet, "model")
    if (length(facet) == 0) {
      cli::cli_abort("{.arg facet} must be NULL or contain at least one facet variable.")
    }
    facet <- gsub(" ", "_", facet)
    plot <- plot + facet_wrap_indexed(facet, normalize = FALSE)
  }
  plot
}

#' Create wrapped facets for indexing variables
#'
#' Facet labels combine each variable's title-cased name and value.
#'
#' @param facet Character vector of facet variables or expressions, or NULL for
#'   no facets.
#' @param scales String. Scale behavior passed to [ggplot2::facet_wrap()].
#'   Default: "fixed".
#' @param normalize Logical. If TRUE, replace spaces with underscores and
#'   remove duplicate facet entries. Default: TRUE.
#'
#' @returns A ggplot2 facet object, or NULL if `facet` is empty.
#' @noRd
facet_wrap_indexed <- function(facet, scales = "fixed", normalize = TRUE) {
  if (length(facet) == 0) return(NULL)

  if (normalize) facet <- unique(gsub(" ", "_", facet))
  facet_formula <- stats::reformulate(paste("~ ", paste(facet, collapse = " + ")))
  ggplot2::facet_wrap(facet_formula, scales = scales, labeller = function(labels) {
    names(labels) <- tools::toTitleCase(gsub("_", " ", names(labels)))
    lapply(names(labels), function(var) paste0(var, ": ", labels[[var]]))
  })
}

#' Create heatmap plot
#' 
#' @param dat Data frame. Filtered data frame from standard output file(s) preformatted for
#'  the target label from \link[stockplotr]{filter_data}
#' @param x String. Column name of data used to plot on the x-axis
#'
#' Default: "year"
#' @param y String. Column name of data used to plot on the y-axis
#'
#' Default: "age"
#' @param z String. Column name of data used to determine the fill color of the heatmap.
#'
#' Default: "estimate"
#' @param xlab String. X-axis label
#'
#' Default: "Year"
#' @param ylab String. Y-axis label. If NULL, it will be set to the name
#'  of `y`.
#'
#' Default: NULL
#' @param facet Character vector. Column name or names used for faceting
#' (e.g. "year", "area", etc.)
#'
#' Default: NULL
#' @param contours Numeric. Vector of contour levels to plot on the heatmap.
#' If NULL, no contour lines are plotted.
#'
#' Default: NULL
#' 
#' @param ... Inherited arguments from internal functions from ggplot2::geom_xx
#'
#'
#' @returns Create a heatmap plot for a stock assessment report.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' plot_heatmap(dat,
#'   x = "year",
#'   y = "ageg",
#'   z = "estimate",
#'   xlab = "Year",
#'   ylab = "Age",
#'   facet = "fleet",
#'   contours = c(0.1, 0.5, 0.99)
#' )
#' }
plot_heatmap <- function(
  dat,
  x = "year",
  y = "age",
  z = "estimate",
  xlab = "Year",
  ylab = "Age",
  facet = NULL,
  contours = NULL,
  ...
){

  # Caclaulate x-axis breaks
  x_n_breaks <- axis_breaks(dat[[x]])
  # Calculate y-axis breaks
  y_n_breaks <- axis_breaks(dat[[y]])

  plot <- ggplot2::ggplot()+
    ggplot2::geom_tile(
      data = dat,
      ggplot2::aes(
        x = .data[[x]],
        y = .data[[y]],
        color = .data[[z]],
        fill = .data[[z]],
      )
    ) +
    ggplot2::labs(
      x = xlab,
      y = ylab
    ) + 
    # Add axis breaks
    ggplot2::scale_x_continuous(
      breaks = x_n_breaks,
      guide = ggplot2::guide_axis(minor.ticks = TRUE)
    ) +
    ggplot2::scale_y_continuous(
      breaks = y_n_breaks,
      guide = ggplot2::guide_axis(minor.ticks = TRUE)
    ) +
    # ggplot2::coord_cartesian(expand = FALSE)
    # add noaa theme
    theme_noaa()

  if (length(facet) > 0) {
    if (length(unique(dat$model)) > 1) facet <- c(facet, "model")
    facet <- unique(gsub(" ", "_", facet))
  }

  if(!is.null(contours) && length(contours) > 0){
    contour_data <- dat |>
      dplyr::group_by(dplyr::across(dplyr::all_of(facet))) |>
      dplyr::mutate(.contour_group = dplyr::cur_group_id()) |>
      dplyr::ungroup()
    plot  <- plot + ggplot2::geom_contour(
      data = contour_data,
      ggplot2::aes(
        x = .data[[x]],
        y = .data[[y]],
        z = .data[[z]],
        group = .data[[".contour_group"]]
      ),
      # color=c("green", "orange", "red"), 
      breaks=contours
    )
  }

  plot + facet_wrap_indexed(facet)
}

#------------------------------------------------------------------------------

# Average age line
average_age_line <- function(
  dat,
  facet
) {
  # Calculate annual mean age
  grouping <- intersect(colnames(dat), facet)
  total_fish_per_year <- dat |>
    dplyr::mutate(age = as.numeric(as.character(age))) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(c("year", grouping)))) |>
    dplyr::summarise(total_fish = sum(estimate))
  annual_means <- dat |>
    dplyr::mutate(age = as.numeric(as.character(age))) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(c("age", "year", grouping)))) |>
    dplyr::summarise(years_per_year = sum(estimate)) |>
    # dplyr::filter(age != 0) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(c("year", grouping)))) |>
    dplyr::summarise(interm = sum(as.numeric(age) * as.numeric(years_per_year))) |>
    dplyr::full_join(total_fish_per_year) |>
    dplyr::mutate(avg = interm / total_fish)

  # Add average age line to plot
  list(
    ggplot2::geom_line(
      data = annual_means,
      ggplot2::aes(
        x = year,
        y = avg
      ),
      linewidth = 1,
      color = "red"
    )
  )
}

#------------------------------------------------------------------------------

# Cohort line
cohort_line <- function(
  dat,
  x = "year",
  y = "age",
  z = "estimate"
) {
  # Make sure all dimensions are numeric
  dat <- dat |>
    dplyr::mutate(
      age = as.numeric(age),
      year = as.numeric(year),
      estimate = as.numeric(estimate)
    )
  # Calculate the total estimate for each cohort
  cohort_estimates <- dat |>
    dplyr::mutate(cohort = as.numeric(.data[[x]]) - as.numeric(.data[[y]])) |>
    dplyr::group_by(cohort) |>
    dplyr::summarize(total_estimate = sum(.data[[z]], na.rm = TRUE))
  # Filter for top 5% of cohorts
  # Find the 95th percentile of total_estimate
  threshold <- quantile(cohort_estimates$total_estimate, 0.95)

  # Filter the original data to keep only the top 5% cohorts
  top_cohorts_data <- dat |>
    dplyr::mutate(cohort = as.numeric(.data[[x]]) - as.numeric(.data[[y]])) |>
    dplyr::filter(cohort %in% (cohort_estimates |>
      dplyr::filter(total_estimate >= threshold) |>
      dplyr::pull(cohort)))

  list(
    # Create line for only the top 5% of cohorts
    ggplot2::geom_line(
      data = top_cohorts_data,
      ggplot2::aes(
        x = .data[[x]],
        y = .data[[y]],
        group = cohort
      ),
      linewidth = 1,
      linetype = "solid",
      alpha = 0.8,
      color = "black"
      # color = "#747474"
    )
  )
}

#------------------------------------------------------------------------------

#' Preformatted reference line
#'
#' @inheritParams plot_spawning_biomass
#' @param label_name String. Name of the quantity that users want to
#' extract the reference point from
#' @param ref_line String. Reference point(s)
#' @param model_name String. Name of the model that will be present in the legend.
#' @param direction String. Direction of reference line (either 'h' for horizontal or 'v' for vertical)
#'
#' Options: Including, but not limited to: "msy", "unfished", "target"
#'
#' @returns A ggplot2 geom_hline object for a reference point that can be added
#' to a plot
#' @export
#'
#' @examples
#' \dontrun{
#' reference_line(dat, "biomass", "msy")
#' }
reference_line <- function(
  label_name,
  ref_line,
  scale_amount = 1,
  model_name = "1",
  direction = "h"
) {
  # Extract reference line values and labels
  ref_line_val <- ref_line[[1]]
  reference <- names(ref_line)

  switch(direction,
    "h" = {
      list(
        # Add geom for ref line
        ggplot2::geom_hline(
          data = data.frame(yintercept = ref_line_val, model = model_name, group_var = "1"),
          ggplot2::aes(
            yintercept = ref_line_val / scale_amount,
            color = interaction(model, group_var) # model
          ),
          linetype = "dashed",
          show.legend = FALSE
        ),
        # add line annotation
        ggplot2::annotate(
          geom = "text",
          # TODO: need to change this for general process
          x = -Inf,
          y = ref_line_val / scale_amount,
          label = glue::glue("{reference}"), # glue::glue("{stringr::str_replace_all(label_name, '_', '~')}[{reference}]"), # list(bquote(label_name[.(reference)])),
          parse = TRUE,
          hjust = -0.05, # slight offset so text doesn't hit border
          vjust = -0.5 # , #slightly above line
          # size = 5 # this is not foolproof
        )
      )
    },
    "v" = {
      list(
        # Add geom for ref line
        ggplot2::geom_vline(
          data = data.frame(yintercept = ref_line_val, model = model_name, group_var = "1"),
          ggplot2::aes(
            xintercept = ref_line_val / scale_amount,
            color = interaction(model, group_var) # model
          ),
          linetype = "dashed",
          show.legend = FALSE
        ),
        # add line annotation
        ggplot2::annotate(
          geom = "text",
          # TODO: need to change this for general process
          y = -Inf,
          x = ref_line_val / scale_amount,
          label = glue::glue("{reference}"), # glue::glue("{stringr::str_replace_all(label_name, '_', '~')}[{reference}]"), # list(bquote(label_name[.(reference)])),
          parse = TRUE,
          hjust = -0.05, # slight offset so text doesn't hit border
          vjust = -0.5 # , #slightly above line
          # size = 5 # this is not foolproof
        )
      )
    }
  )
}

#------------------------------------------------------------------------------

axis_breaks <- function(data_col) {
  # Get the range of the x-axis data (assuming it's a numeric vector)
  x_range <- range(data_col, na.rm = TRUE)

  # Calculate pretty breaks for the x-axis
  scales::breaks_pretty()(x_range)
}

#------------------------------------------------------------------------------

cap_first_letter <- function(s) {
  if (length(s) == 0 || is.na(s) || nchar(s) == 0) {
    return(s) # Handle empty, NA, or zero-length strings
  }
  first_letter <- toupper(substring(s, 1, 1))
  rest_of_string <- substring(s, 2)
  paste0(first_letter, rest_of_string)
}

#------------------------------------------------------------------------------

# calculate_uncertainty <- function() {

# }

#------------------------------------------------------------------------------

#' Filter data for input into aesthetics for ggplot2
#'
#' @inheritParams plot_spawning_biomass
#' @param geom String. Geom used for the plot. Options: "line", "point", or "area".
#' @param label_name String. Name of the label used to filter
#' the data.
#' @param model Character vector. Model names to retain, or "all" to retain
#' all models when multiple models are allowed. If NULL, selection is interactive
#' when possible and otherwise defaults to all models when allowed, or the first.
#'
#' Default: `r paste(deparse(formals(filter_data)[["model"]]), collapse = " ")`
#' @param allow_multiple_models Logical. Whether to allow multiple models.
#' When FALSE and `model` is NULL, one model is selected interactively or the
#' first is used in non-interactive mode.
#'
#' Default: `r paste(deparse(formals(filter_data)[["allow_multiple_models"]]), collapse = " ")`
#'
#' @returns a data frame that is preformatted for plotting with ggplot2.
#' @export
#'
#' @examples
#' \dontrun{
#' filter_data(dat, "biomass", "line", group = "fleet")
#' filter_data(
#'   dat,
#'   label = "biomass",
#'   geom = "line",
#'   module = "derived_quants",
#'   model = NULL,
#'   allow_multiple_models = FALSE # can only select one model to filter by
#' )
#' }
filter_data <- function(
  dat,
  label_name,
  module = NULL,
  model = NULL,
  era = NULL,
  geom,
  group = NULL,
  facet = NULL,
  scale_amount = 1,
  interactive = TRUE,
  allow_multiple_models = TRUE
) {
  # Filter by model before selecting a module.
  model_select <- filter_interactive(
    dat,
    column_name = "model",
    column_value = model,
    interactive = interactive,
    allow_multiple_selection = allow_multiple_models
  )
  dat <- model_select$plot_data
  selected_model <<- model_select$selected

  # TODO: add method to filter by units once added into the converter
  # Replace all spaces with underscore if not in proper format
  label_name <- gsub(" ", "_", tolower(label_name))

  model_label <- any(grepl("model", colnames(dat)))
  if (!model_label) {
    dat <- dat |> dplyr::mutate(model = "1")
  }

  plot_data <- dat |>
    # make sure all labels are lowercase and spaces are replaced with underscores
    dplyr::mutate(
      label = tolower(gsub(" ", "_", label))
    ) |>
    dplyr::filter(
      grepl(glue::glue("{label_name}"), label)
      # era == era
    ) |>
    dplyr::mutate(
      year = as.numeric(year),
      # calc uncertainty when se
      # TODO: calculate other sources of error to upper and lower (cv,)
      estimate_lower = dplyr::case_when(
        grepl("se", uncertainty_label) ~ estimate - ((1.96 * uncertainty)) / scale_amount,
        grepl("sd", tolower(uncertainty_label)) | grepl("std", tolower(uncertainty_label)) ~ (estimate - uncertainty) / scale_amount,
        grepl("cv", tolower(uncertainty_label)) ~ (estimate - (1.96 * (uncertainty * estimate))) / scale_amount,
        TRUE ~ NA
      ),
      estimate_upper = dplyr::case_when(
        grepl("se", uncertainty_label) ~ (estimate + (1.96 * uncertainty)) / scale_amount,
        grepl("sd", tolower(uncertainty_label)) | grepl("std", tolower(uncertainty_label)) ~ (estimate + uncertainty) / scale_amount,
        grepl("cv", tolower(uncertainty_label)) ~ (estimate + (1.96 * (uncertainty * estimate))) / scale_amount,
        TRUE ~ NA
      ),
      estimate = as.numeric(estimate) / scale_amount
    )
  # must rename era arg bc dplyr gets confused
  era_selection <- era
  if (!is.null(era)) {
    plot_data <- dplyr::filter(
      plot_data,
      grepl(era_selection, era)
    )
  }
  if (nrow(plot_data) < 1) cli::cli_abort("{label_name} not found.")
  if (is.null(group)) {
    if (!is.data.frame(dat) || (plot_data |> dplyr::distinct(model) |> nrow()) > 1) {
      plot_data <- plot_data |>
        dplyr::mutate(
          group_var = as.character(.data[["model"]])
        )
    } else {
      plot_data <- plot_data |>
        dplyr::mutate(
          group_var = switch(geom,
            "line" = "solid",
            "point" = "black",
            1
          )
        )
    }
  } else if (all(is.na(plot_data[[group]]))) {
    plot_data <- plot_data |>
      dplyr::mutate(
        group_var = switch(geom,
          "line" = "solid",
          "point" = "black",
          1
        )
      )
    # Set group to NULL if second condition is met
    group <- NULL
  } else {
    plot_data <- plot_data |>
      dplyr::mutate(
        group_var = .data[[group]]
      )
  }

  # Check if there are multiple module_names present
  module_select <- filter_interactive(
    plot_data,
    column_name = "module_name",
    column_value = module,
    interactive = interactive,
    allow_multiple_selection = TRUE
  )
  plot_data <- module_select$plot_data
  selected_module <<- module_select$selected

  # TODO: add lines to summarize final data for selected grouping and or facet
  if (geom == "area") {
    plot_data <- dplyr::mutate(
      plot_data,
      model = reorder(.data[["model"]], .data[["estimate"]], function(x) -max(x))
    )
  }

  plot_data
}

#------------------------------------------------------------------------------

# helper function to get the names of a list or name the elements of the list in number
get_id <- function(dat) {
  if (is.null(names(dat))) {
    # If the list is unnamed, return the sequence of its elements
    return(seq_along(dat))
  } else {
    # If the list is named, return its names
    return(names(dat))
  }
}

#------------------------------------------------------------------------------

#' Calculate reference value point
#'
#' @inheritParams plot_spawning_biomass dat lbs
#' @param lbs `r lifecycle::badge('deprecated')` Logical. Whether to convert values from kilograms to pounds.
#'
#' Default: `r paste(deparse(formals(calculate_reference_point)[["lbs"]]), collapse = " ")`
#'
#' @param reference_name String. Name of the reference point (e.g. "spawning biomass msy")
#'
#' @returns the value of the reference point name found in the dat file.
#' @export
#' @examples
#' # Spawning biomass at MSY ("spawning_biomass_msy" in the label column)
#' calculate_reference_point(
#'   dat = stockplotr::example_data,
#'   reference_name = "spawning biomass msy"
#' )
calculate_reference_point <- function(
  dat,
  reference_name,
  lbs = FALSE
) {
  # set reference name to lower case
  reference_name <- tolower(gsub(" ", "_", reference_name))
  # Remove values with year - want single point
  dat <- dat |>
    dplyr::mutate(label = tolower(label)) |>
    dplyr::filter(is.na(year)) |>
    dplyr::distinct()
  reference_rows <- grep(
    pattern = glue::glue("^{reference_name}$"),
    x = dat[["label"]]
  )
  if (length(reference_rows) == 0) {
    return(NULL)
  }
  # Check if the reference point exists in the data
  if (inherits(try(solve(as.numeric(dat[
    reference_rows,
    "estimate"
  ])), silent = TRUE), "try-error")) {
    ref_line_val <- NULL
  } else {
    ref_line_val <- as.numeric(dat[
      reference_rows,
      "estimate"
    ])
  }

  # Check if the reference value was found
  if (!is.null(ref_line_val) && length(ref_line_val) == 0) {
    cli::cli_alert_warning(
      "The resulting reference value of `{reference_name}` was not found.",
      wrap = TRUE
    )
    ref_line_val <- NULL
  } else if (length(ref_line_val) > 1) {
    cli::cli_alert_warning("More than one of the resulting reference value of `{reference_name}` was found. \n")
    options <- c()
    for (i in seq_along(unique(plot_data$module_name))) {
      # options <- paste0(options, " ", i, ") ", unique(plot_data$module_name)[i], "\n")
      options[i] <- paste0(" ", i, ") ", unique(plot_data$module_name)[i])
    }
    ref_line_val <- utils::menu(
      options,
      title = "Please select one:"
    )
    ref_line_val <- as.numeric(ref_line_val)
  }
  if (!is.null(ref_line_val)) {
    dplyr::if_else(
      lbs,
      ref_line_val * 2.20462,
      ref_line_val
    )
  } else {
    ref_line_val
  }
}

#------------------------------------------------------------------------------

# Set magnitude of label
label_magnitude <- function(
  label,
  unit_label = "mt",
  scale_amount = 1,
  legend = FALSE
) {
  magnitude <- floor(log10(scale_amount))
  if (magnitude == 0) {
    scale_unit <- ""
    unit_mag <- ""
  } else if (magnitude > 0 & magnitude < 10) {
    scale_unit <- c(
      "tens of ",
      "hundreds of ",
      "thousands of ",
      "tens of thousands of ",
      "hundreds of thousands of ",
      "millions of ",
      "tens of millions of ",
      "hundreds of millions of ",
      "billions of "
    )
    unit_mag <- paste(scale_unit[magnitude])
  } else {
    cli::cli_abort("Scale_amount is out of bounds. Please choose a value ranging from 1-1000000000 (one billion) in orders of magnitude (e.g., 1, 10, 100, 1000, etc.)", wrap = TRUE)
  }
  # Create label for abundance units in legend
  glue::glue("{label} {ifelse(legend, \"\n\", \"\")}({unit_mag}{unit_label})")
}

#------------------------------------------------------------------------------

# Check if grouped data in plot

check_grouping <- function(dat) {
  # Identify potential indexing variables
  index_variables <- c(
    "age", # not sure if want to add age here
    "fleet", "sex",
    "area", "growth_pattern", "month",
    "season", "platoon", "bio_pattern",
    "settlement", "morph", "block", "length_bins",
    "beg_mid"
  )
  # non.index_variables <- c(
  #   "estimate", "initial", "likelihood",
  #   "uncertainty", "uncertainty_label",
  #   "module_name", "label"
  # )
  # index_variables <- colnames(dat)[-grep(paste0(non.index_variables, collapse = "|"), colnames(dat))]
  # Create emppty vector
  dat_index <- c()
  # Cycle through indexing variables and identify ones that have more than 1 unique value
  for (i in index_variables) {
    indexed <- ifelse(length(unique(dat[[i]])) > 1, TRUE, FALSE)
    if (indexed) dat_index <- c(dat_index, i)
  }
  # Adding this to ensure year shows up even if only one year
  if ("year" %in% colnames(dat) & "year" %notin% dat_index) {
    dat_index <- c(dat_index, "year")
  }
  dat_index
}

#------------------------------------------------------------------------------

#' Plot observed vs. predicted data
#'
#' @inheritParams plot_timeseries
#' @param observed_label String. Label used to filter the observed data
#'
#' Default: `r paste(deparse(formals(plot_obsvpred)[["observed_label"]]), collapse = " ")`
#' @param predicted_label String. Label used to filter the predicted data
#' Default: `r paste(deparse(formals(plot_obsvpred)[["predicted_label"]]), collapse = " ")`
#'
#' @returns A plot of observed vs. predicted data for a stock assessment report.
#' @export
#'
#' @examples
#' # Observed (points) and predicted (line) index of one fleet
#' dat <- filter_data(
#'   dat = stockplotr::vermilion_snapper,
#'   label_name = "^index_(observed|predicted)$",
#'   geom = "line",
#'   group = "fleet",
#'   interactive = FALSE
#' )
#' processed <- process_data(dat, group = "fleet")
#' plot_obsvpred(
#'   dat = subset(processed[[1]], !is.na(estimate) & group_var == "rhb"),
#'   observed_label = "index_observed",
#'   predicted_label = "index_predicted",
#'   ylab = "Index",
#'   group = processed[[2]]
#' ) +
#'   theme_noaa()
plot_obsvpred <- function(
  dat,
  x = "year",
  y = "estimate",
  observed_label = "observed",
  predicted_label = "predicted",
  geom = "line",
  xlab = "Year",
  ylab = NULL,
  group = NULL,
  facet = NULL
) {
  # Start plot
  plot <- ggplot2::ggplot()
  # make into new geom?
  # more defaults and fxnality for ggplot

  # Add geom
  plot <- plot +
    ggplot2::geom_point(
      data = dat |> dplyr::filter(grepl(observed_label, label)),
      ggplot2::aes(
        .data[[x]],
        .data[[y]],
        color = group_var,
        shape = model
      )
      # shape = 16
      # ...
    ) +
    ggplot2::geom_line(
      data = dat |> dplyr::filter(grepl(predicted_label, label)),
      ggplot2::aes(
        x = .data[[x]],
        y = .data[[y]],
        color = group_var,
        linetype = model
      )
      # linetype = "solid"
    )

  # Add labels to axis and legend
  if (length(unique(dat$model)) > 1 & !is.null(group)) {
    labs <- plot + ggplot2::labs(
      x = xlab,
      y = ylab,
      # color = "Model",
      # linetype = cap_first_letter(group),
      # fill = cap_first_letter(group),
      shape = "Model"
    ) +
      ggplot2::theme(legend.title = ggplot2::element_blank())
  } else {
    labs <- plot + ggplot2::labs(
      x = xlab,
      y = ylab,
      color = if (length(unique(dat$model)) > 1) {
        glue::glue("Model.{cap_first_letter(group)}")
      } else {
        cap_first_letter(group)
      },
      shape = if (length(unique(dat$model)) > 1) {
        "Model"
      } else {
        ""
      },
      linetype = if (length(unique(dat$model)) > 1) {
        "Model"
      } else {
        ""
      }
    )
  }

  # Remove linetype or point when there is no grouping
  if (is.null(group)) {
    if (length(unique(dat$model)) == 1) {
      labs <- labs + ggplot2::guides(linetype = "none", shape = "none")
    } else {
      labs <- labs + ggplot2::guides(color = "none")
    }
  }

  # Calc axis breaks
  x_n_breaks <- axis_breaks(dat[[x]])
  breaks <- ggplot2::scale_x_continuous(
    breaks = x_n_breaks,
    guide = ggplot2::guide_axis(
      minor.ticks = TRUE
    )
  )

  exp_lims <- TRUE
  # min, max y axis value
  min_y <- min(dat$estimate, na.rm = TRUE)
  max_y <- max(dat$estimate, na.rm = TRUE)

  # if both min and max y values are negative, check if the distance to zero is greater than 50% of the span of the y-axis values. If so, set exp_lims to FALSE to avoid expanding the limits to include zero.
  if (min_y < 0 & max_y < 0) {
    span <- max_y - min_y
    dist_to_zero <- abs(max_y)
    perc_of_plot <- -(max_y - span)
    cli::cli_alert_info("Estimates are negative.")
    cli::cli_alert_info("If estimates were log-transformed, please update the y axis label for accuracy.")
    cli::cli_alert_info("Example: log({ylab})")
    if (perc_of_plot > 50) {
      exp_lims <- FALSE
    }
  }

  y_limits <- if (exp_lims) ggplot2::expand_limits(y = 0) else NULL


  # Put together final plot
  final <- labs + breaks + y_limits +
    ggplot2::scale_y_continuous(
      labels = scales::label_comma()
    )

  # Check if facet(s) are desired
  if (!is.null(facet) & length(facet) > 0) {
    facet <- paste("~", paste(facet, collapse = " + "))
    facet_formula <- stats::reformulate(facet)

    final <- final + ggplot2::facet_wrap(facet_formula,
      labeller = function(labels) {
        # Clean column names (e.g., "growth_pattern" -> "Growth Pattern")
        names(labels) <- tools::toTitleCase(gsub("_", " ", names(labels)))

        # Combine into "Variable: Value" format
        lapply(names(labels), function(var) paste0(var, ": ", labels[[var]]))
      }
    )
  }
  final
}

#------------------------------------------------------------------------------

add_reference_line <- function(
  dat,
  ref_line,
  label,
  lbs = FALSE,
  scale_amount = 1,
  plot_direction = "h"
) {
  # Add reference line
  # Conditions for ref line
  # 1. all are comparing same value = msy, target, unfished...
  # 2. custom input vector = c("sable23_msy"=30, "sable25_msy"=40) -- user must indicate which model in label otherwise it will assign in order of dat
  # 3. input vector of labels = c("msy", "target")
  # getting data set - an ifelse statement in the fxn wasn't working
  if ("model" %in% colnames(dat)) {
    model_names <- dat |>
      dplyr::distinct(model) |>
      dplyr::pull(model)
    n_models <- length(model_names)
  } else {
    n_models <- 1
  }

  ref_lines_list <- list()
  if (!is.null(ref_line)) {
    # Check if length of ref_line = dat -- replicate value if not
    # Need to check this
    # if (!is.data.frame(dat) & length(ref_line) != length(dat)) ref_line <- rep(ref_line, length(dat))

    if (n_models > 1 & length(ref_line) == 1) ref_line <- rep(ref_line, n_models)

    # Put into for loop and add lines sequentially to plt
    for (i in 1:length(ref_line)) {
      # find the reference point value
      if (is.null(names(ref_line[i]))) {
        ref_line_x <- calculate_reference_point(
          dat = if (n_models == 1) {
            dat
          } else {
            dat |> dplyr::filter(model == model_names[i])
          },
          reference_name = glue::glue("{label}_{ref_line[i]}"),
          lbs = lbs
        ) / scale_amount
        if (length(ref_line_x) == 0 || is.na(ref_line_x)) {
          cli::cli_alert_warning("{label}_{ref_line[i]} not found for {ifelse(is.data.frame(dat), 'data', names(dat[i]))}")
          next
        }
        ref_line_x <- stats::setNames(ref_line_x, ref_line[i])
      } else {
        ref_line_x <- ref_line[i] / scale_amount
      }

      if ("unfished" %in% names(ref_line_x)) {
        sel_dat <- dat |> dplyr::filter(model == model_names[i])
        plt_lab <- label
        # find the minimum x axis value from the plot
        min_year <- sel_dat |>
          dplyr::filter(grepl(plt_lab, label), year != 1) |>
          dplyr::pull(year) |>
          min(na.rm = TRUE) |>
          round(digits = 2)
        # add point to plot and add theme
        # plt2 <- plt2 +
        # TODO: set color for each point to match that of the line for the model
        ref_lines_list <- append(
          ref_lines_list,
          ggplot2::geom_point(
            data = sel_dat,
            ggplot2::aes(x = min_year - 1, y = ref_line_x, color = model)
          ) # should I keep -1 or set as first year?
        )
      } else {
        # add apply/purrr/or for loop for reference lines -- not just the first anymore
        # plt2 <- plt2 +
        ref_lines_list <- append(
          ref_lines_list,
          reference_line(
            # conditionally add label name
            label_name = ifelse(n_models == 1, label, model_names[i]), # "spawning_biomass",
            ref_line = ref_line_x,
            scale_amount = scale_amount,
            model_name = ifelse(n_models == 1, "1", model_names[i]),
            direction = plot_direction
          )
        )
      }
    } # close ref_line for loop
  } # close if ref_line NULL
  ref_lines_list
}

#' Filter plot data interactively
#'
#' Allows user to interactively select values from those available
#' to filter their data by.
#'
#' @param dat data.frame. A tibble or named list of tibbles (input as `list()`)
#' returned from \link[stockplotr]{convert_output}.
#'
#' @param column_name String. Name of the column to allow interactive filtering for.
#'
#' @param column_value Character vector. Values of the column to filter by. For
#' models, "all" retains all models when multiple selection is allowed. If NULL,
#' selection is interactive when possible, defaulting to all models when multiple
#' selection is allowed and the first value otherwise. In the interactive model
#' menu, selecting specific models overrides the preselected "all" option.
#'
#' Default: `r paste(deparse(formals(filter_interactive)[["column_value"]]), collapse = " ")`
#'
#' @param interactive Logical. indicate whether the environment is interactive.
#'
#' Default: `r paste(deparse(formals(filter_interactive)[["interactive"]]), collapse = " ")`
#'
#' @param allow_multiple_selection Logical. Whether to allow the selection of multiple inputs.
#'
#' Default: `r paste(deparse(formals(filter_interactive)[["allow_multiple_selection"]]), collapse = " ")`
#'
#' @return List. filtered data.frame (`plot_data`) and selected option(`selected`).
#'
#' @examples
#' \dontrun{
#' filter_interactive(
#'   dat = example_dat,
#'   column_name = "model",
#'   column_value = NULL,
#'   allow_multiple_selection = TRUE # allow selecting multiple models
#' )
#' }
filter_interactive <- function(
  dat,
  column_name,
  column_value = NULL,
  interactive = TRUE,
  allow_multiple_selection = TRUE
) {
  pretty_columns <- c("module_name" = "module", "model" = "model")

  default_all <- column_name == "model" && allow_multiple_selection

  plot_dat <- dat
  selected <- unique(dat[[column_name]])
  if (length(selected) > 1) {
    available_names <- unique(dat[[column_name]])
    if (!is.null(column_value)) {
      if ((length(column_value) > 1 || (column_name == "model" && "all" %in% column_value)) && !allow_multiple_selection) {
        cli::cli_alert_danger("Multiple {pretty_columns[column_name]}s provided, but only 1 allowed. Defaulting to first available {pretty_columns[column_name]} name: {available_names[1]}.")
        column_value <- available_names[1]
      }
      selected <- if (default_all && "all" %in% column_value) available_names else column_value
      plot_dat <- dat |> dplyr::filter(grepl(paste0(selected, collapse = "|"), .data[[column_name]]))
    } else {
      cli::cli_alert_warning("Multiple {pretty_columns[column_name]}s found in data. \n")

      options <- as.character(available_names)
      if (default_all) options <- c("all", options)

      if (interactive()) {
        if (interactive) {
          selection <- utils::select.list(
            options,
            preselect = if (default_all) "all" else NULL,
            multiple = allow_multiple_selection,
            title = glue::glue("Select one of the following {pretty_columns[column_name]} names")
          )
          question1 <- if (length(selection) == 0 || identical(selection, "")) {
            options[1]
          } else {
            selection
          }

          selected <- if (default_all && identical(question1, "all")) {
            available_names
          } else if (default_all) {
            intersect(available_names, setdiff(question1, "all"))
          } else {
            intersect(available_names, question1)
          }
          if (length(selected) < 1 || (length(selected) > 1 && !allow_multiple_selection)) {
            selected <- available_names[1]
          }
        } else {
          selected <- if (default_all) available_names else available_names[1]
          cli::cli_alert_info("Selection bypassed. Filtering by {paste(selected, collapse = ', ')}.")
        }
      } else {
        selected <- if (default_all) available_names else available_names[1]
        cli::cli_alert_info(glue::glue("Environment not interactive. Selecting {paste(selected, collapse = ', ')}."))
      }
      if (length(selected) > 0) {
        plot_dat <- dat |>
          dplyr::filter(
            grepl(paste0(selected, collapse = "|"), .data[[column_name]])
          )
      }
    }
  }
  list("plot_data" = plot_dat, "selected" = selected)
}

#------------------------------------------------------------------------------

#' Plot density distributions
#'
#' @param dat Data frame. Filtered data frame from standard output file(s) preformatted for
#'  the target label from \link[stockplotr]{filter_data}
#' @param x String. Column name of data used to plot on the x-axis
#'
#' Default: `r paste(deparse(formals(plot_density)[["x"]]), collapse = " ")`
#' @param y String. Column name of data used to plot on the y-axis
#'
#' Default: `r paste(deparse(formals(plot_density)[["y"]]), collapse = " ")`
#' @param xlab String. X-axis label
#'
#' Default: `r paste(deparse(formals(plot_density)[["xlab"]]), collapse = " ")`
#' @param ylab String. Y-axis label. If NULL, it will be set to the name
#'  of `y`.
#'
#' Default: `r paste(deparse(formals(plot_density)[["ylab"]]), collapse = " ")`
#' @param group String. Single column that groups the data.
#' Currently can only have one level of grouping.
#'
#' Options: Including, but not limited to: "year", "area", "fleet", "sex", "none", NULL
#'
#' @param facet Character vector. Column name or names used for faceting
#' (e.g. "year", "area", etc.)
#'
#' Default: `r paste(deparse(formals(plot_density)[["facet"]]), collapse = " ")`
#' @param n_length_bins Integer. Number of length bins for the density plot.
#' @param ... Inherited arguments from internal functions from ggplot2::geom_xx
#'
#'
#' @returns Create a time series plot for a stock assessment report.
#' @details The user can create a line, point, or area plot, where the x-axis is
#' year and y can vary for any time series quantity. Currently, grouping is
#' restricted to one group where faceting can be any number of facets.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' plot_density(dat,
#'   x = "year",
#'   y = "estimate",
#'   xlab = "Year",
#'   ylab = "Biomass",
#'   facet = "area",
#'   n_length_bins = 20
#' )
#' }
plot_density <- function(
  dat,
  x = "length_bins",
  y = "age",
  xlab = "Length bin",
  ylab = "Age",
  facet = NULL,
  n_length_bins,
  ...
) {
  # Start plot
  plot <- ggplot2::ggplot()

  # Add geom
  plot <- plot + 
    ggridges::geom_density_ridges(
       data = dat,
      ggplot2::aes(
        x = as.integer(.data[[x]]),
        y = as.integer(.data[[y]]),
        weight = .data[["estimate"]], 
        group = .data[[y]],
        color = .data[["model"]],
        fill = .data[["model"]]
      ),
      stat = "binline",
      bins = n_length_bins,
      scale = 1.5,
      alpha = 0.8,
      ...
    ) +
    ggplot2::coord_flip() 
    
  # Add labels to axis and legend
    final <- plot + ggplot2::labs(
      x = xlab,
      y = ylab,
      color = "Model",
      fill = "Model"
    )
    
  # Remove legend if no group is selected
  if (length(unique(dat$model)) == 1) {
    final <- final + ggplot2::theme(legend.position = "none")
  }

  # Check if facet(s) are desired
  if (!is.null(facet) & length(facet) > 0) {
    facet <- paste("~", paste(facet, collapse = " + "))
    facet_formula <- stats::reformulate(facet)

    final <- final + ggplot2::facet_wrap(facet_formula, labeller = function(labels) {
      # Clean column names (e.g., "growth_pattern" -> "Growth Pattern")
      names(labels) <- tools::toTitleCase(gsub("_", " ", names(labels)))

      # Combine into "Variable: Value" format
      lapply(names(labels), function(var) paste0(var, ": ", labels[[var]]))
    })
  }
  final
}

#' Create a ggplot Legend grouped by fleet
#' 
#' Formats a complex ggplot legend for cases of time-varying
#' aesthetic combinations involving fleets and time-blocs (currently
#' only `plot_selectivity`)
#' 
#' @param plot A ggplot object containing line, ribbon, or ridge layers with fleet and block aesthetics.
#' 
#' @return A ggplot object with a grouped legend for fleet and block combinations.
#' @seealso [plot_selectivity]
#' 
#' @export
#' 
#' @examples
#' \dontrun{
#'   plot <- plot_selectivity(example_data, geom="line")
#'   plot <- add_grouped_legend(plot)+theme_noaa()
#' }
#' 
add_grouped_legend <- function(plot) {
  if (!ggplot2::is_ggplot(plot)) {
    cli::cli_abort("{.arg plot} must be a ggplot object.")
  }
  layer_indexes <- which(vapply(plot$layers, function(layer) {
    inherits(layer$geom, c("GeomPath", "GeomRibbon", "GeomRidgeline"))
  }, logical(1)))
  if (length(layer_indexes) == 0L) {
    cli::cli_abort("{.arg plot} must contain a line, ribbon, or ridge layer.")
  }

  layer_data <- lapply(layer_indexes, function(i) {
    plot$layers[[i]]$layer_data(plot$data)
  })
  if (!all(vapply(layer_data, is.data.frame, logical(1)))) {
    cli::cli_abort("Line, ribbon, and ridge layers must have data frames.")
  }
  mapped_fill <- vapply(seq_along(layer_indexes), function(j) {
    layer <- plot$layers[[layer_indexes[j]]]
    nrow(layer_data[[j]]) > 0L &&
      "fill" %in% layer$geom$aesthetics() &&
      is.null(layer$aes_params$fill) &&
      (!is.null(layer$mapping$fill) ||
        (layer$inherit.aes && !is.null(plot$mapping$fill)))
  }, logical(1))
  for (j in seq_along(layer_indexes)) {
    if (nrow(layer_data[[j]]) == 0L) {
      plot$layers[[layer_indexes[j]]]$show.legend <- FALSE
    }
  }
  has_fleet <- any(vapply(layer_data, function(dat) {
    "fleet" %in% names(dat) && any(!is.na(dat$fleet))
  }, logical(1)))

  if (has_fleet) {
    if (!all(vapply(layer_data, function(dat) {
      all(c("fleet", "block") %in% names(dat))
    }, logical(1)))) {
      cli::cli_abort("Each line, ribbon, and ridge layer must contain {.field fleet} and {.field block}.")
    }
    layer_names <- unique(unlist(lapply(layer_data, names)))
    key_col <- utils::tail(make.unique(c(layer_names, "fleet_block_key")), 1)
    fleet_blocks <- dplyr::bind_rows(lapply(layer_data, function(dat) {
      dplyr::distinct(dat, fleet, block)
    })) |>
      dplyr::distinct(fleet, block) |>
      dplyr::mutate("{key_col}" := make.unique(as.character(glue::glue("{fleet}_{block}"))))

    block_levels <- sort(unique(fleet_blocks$block[!is.na(fleet_blocks$block)]))
    block_colors <- theme_noaa()$palette.colour.discrete(length(block_levels))
    colors <- ifelse(
      is.na(fleet_blocks$block),
      "grey50",
      block_colors[match(fleet_blocks$block, block_levels)]
    )
    color_values <- stats::setNames(colors, fleet_blocks[[key_col]])

    for (j in seq_along(layer_indexes)) {
      i <- layer_indexes[j]
      plot$layers[[i]]$data <- dplyr::left_join(layer_data[[j]], fleet_blocks, by = c("fleet", "block"))
      plot$layers[[i]]$mapping$colour <- ggplot2::aes(colour = .data[[key_col]])$colour
      if (mapped_fill[j]) {
        plot$layers[[i]]$mapping$fill <- ggplot2::aes(fill = .data[[key_col]])$fill
      }
      plot$layers[[i]]$mapping$group <- if ("model" %in% names(layer_data[[j]])) {
        ggplot2::aes(group = interaction(.data[["model"]], .data[[key_col]], drop = TRUE))$group
      } else {
        ggplot2::aes(group = .data[[key_col]])$group
      }
    }

    plot <- plot +
      ggplot2::scale_color_manual(
        values = color_values,
        breaks = fleet_blocks[[key_col]],
        labels = ifelse(is.na(fleet_blocks$block), "Missing block", fleet_blocks$block)
      ) +
      ggplot2::guides(
        color = legendry::guide_legend_group(
          key = legendry::key_group_lut(
            fleet_blocks[[key_col]],
            ifelse(is.na(fleet_blocks$fleet), "Missing fleet", fleet_blocks$fleet)
          ),
          title = "Block"
        )
      ) +
      ggplot2::theme(legend.position = "right")
    if (any(mapped_fill)) {
      plot <- plot +
        ggplot2::scale_fill_manual(
          values = color_values,
          breaks = fleet_blocks[[key_col]],
          labels = ifelse(is.na(fleet_blocks$block), "Missing block", fleet_blocks$block)
        ) +
        ggplot2::guides(
          fill = legendry::guide_legend_group(
            key = legendry::key_group_lut(
              fleet_blocks[[key_col]],
              ifelse(is.na(fleet_blocks$fleet), "Missing fleet", fleet_blocks$fleet)
            ),
            title = "Block"
          )
        )
    }
  } else {
    plot <- plot +
      ggplot2::guides(
        color = legendry::guide_legend_group(
          key = legendry::key_group_split(": "),
          title = "Block"
        )
      )
    if (any(mapped_fill)) {
      plot <- plot +
        ggplot2::guides(
          fill = legendry::guide_legend_group(
            key = legendry::key_group_split(": "),
            title = "Block"
          )
        )
    }
  }
  plot
}
# Removes `selected_model` and `selected_module` from the global environment if they exist
clear_plot_selections <- function() {
  names <- intersect(c("selected_model", "selected_module"), ls(.GlobalEnv, all.names = TRUE))
  rm(list = names, envir = .GlobalEnv)
  invisible(NULL)
}
