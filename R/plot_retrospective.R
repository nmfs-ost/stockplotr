#' Plot retrospective peels
#'
#' Plot a given quantity across multiple models with differing
#' end years, so as to plot retrospective peels.
#'
#' @inheritParams plot_spawning_biomass
#'
#' @param end_years Integer. vector of what year, relative to the maximum
#' year present in `dat`, should be treated as the final year for each
#' model. Should be <= 0.
#'
#' Default: `r paste(deparse(formals(plot_retrospective)[["end_years"]]), collapse = " ")`
#'
#' @param quantity String. Assessment quantity to plot (e.g., spawning biomass,
#' biomass, recruitment, etc.). Should correspond to an existing `plot_*` function.
#'
#' Default: `r paste(deparse(formals(plot_retrospective)[["quantity"]]), collapse = " ")`
#'
#' @param show_end_year_points Logical. Whether to add points at the terminal year
#' for each model peel.
#'
#' Default: `r paste(deparse(formals(plot_retrospective)[["show_end_year_points"]]), collapse = " ")`
#'
#' @param mohns_rho Numeric. Externally calculated value(s) of Mohn's rho. Should be
#' either a single value or of length `end_years-1`. Value of NULL disables
#' reporting Mohn's rho statistic on plot. If vector, names of vector entries should
#' match with model names.
#'
#' Default: `r paste(deparse(formals(plot_retrospective)[["mohns_rho"]]), collapse = " ")`
#'
#' @param group String. Single column that groups the data.
#'
#' Default: `r paste(deparse(formals(plot_retrospective)[["group"]]), collapse = " ")`
#'
#' @return A plot showing values of an assessment quantity across different
#' retrospective peels.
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
#' use them in groupings and/or facetting, but will prioritize the defined
#' group or facet by the function arguments. @seealso [process_data()].
#'
#' @seealso [convert_output()], [plot_timeseries()], [calculate_reference_point()], [reference_line()], [filter_data()], [process_data()], [export_kqs()], [insert_kqs()], [create_rda()]
#'
#' @export
#'
#' @examples
#' \dontrun{
#'  ssb_est <- ss3_simple |>
#'    dplyr::filter(
#'      grepl("spawning_biomass|recruitment_deviations|spr", label),
#'      !is.na(year),
#'      abs(estimate) > 1e-7
#'    )
#' 
#'  peel_and_randomize <- function(data, peel){
#'      data |> 
#'          dplyr::group_by(module_name, label) |>
#'          dplyr::filter(year <= max(year, na.rm=TRUE) - peel) |> 
#'          dplyr::mutate(
#'              estimate = dplyr::case_when(
#'                  year >= max(year, na.rm=TRUE)-3 ~ estimate*rnorm(1),
#'                  TRUE ~ estimate
#'              ),
#'              model=paste0("retro-", peel)
#'          )
#'  }
#'
#'  data <- list(
#'      retro_0 = ssb_est |> peel_and_randomize(0),
#'      retro_1 = ssb_est |> peel_and_randomize(1),
#'      retro_2 = ssb_est |> peel_and_randomize(2),
#'      retro_3 = ssb_est |> peel_and_randomize(3),
#'      retro_4 = ssb_est |> peel_and_randomize(4)
#'  )
#'
#'  retro_dat <- Reduce(dplyr::bind_rows, data)
#' 
#'  plot_retrospective(
#'    dat = retro_dat,
#'    end_years = 0:-4,
#'    quantity = "spawning_biomass",
#'    show_end_year_points = TRUE
#'  )
#'  plot_retrospective(
#'    dat = retro_dat,
#'    end_years = 0:-4,
#'    quantity = "spr",
#'    show_end_year_points = TRUE,
#'    interactive = FALSE,
#'    module = "derived_quants"
#'  )
#'  plot_retrospective(
#'    dat = retro_dat,
#'    end_years = 0:-4,
#'    quantity = "spr",
#'    show_end_year_points = TRUE,
#'    mohns_rho = c(0.023, 0.01, 1.25, 0.845, 0.068),
#'    interactive = FALSE,
#'    module = "derived_quants"
#'  )
#' }
plot_retrospective <- function(
  dat,
  end_years = NULL,
  quantity = "spawning_biomass",
  show_end_year_points = TRUE,
  mohns_rho = NULL,
  group = "model",
  make_rda = FALSE,
  figures_dir = getwd(),
  ...
) {
  on.exit(clear_plot_selections(), add = TRUE)

  # plot_biomass, plot_spawning_biomass, plot_fishing_mortality, plot_recruitment, plot_spr
  quantity <- match.arg(quantity, c("biomass", "spawning_biomass", "fishing_mortality", "recruitment", "spr"))

  func_name <- paste0("plot_", quantity)
  if (!(func_name %in% ls(getNamespace("stockplotr")))) {
    cli::cli_abort("`quantity` not valid. Should correspond to one of the available stockplotr plotting functions.")
  }

  n_models <- length(unique(dat$model))

  if (is.null(end_years)) end_years <- rep(0, n_models)
  if (length(end_years) != n_models && n_models > 1) {
    cli::cli_alert_info("Different number of end_years and available models.")
    end_years <- c(end_years, rep(0, n_models - length(end_years)))
  }

  # Convert end_years to negatives for math
  if (any(end_years > 0)) {
    end_years[which(end_years > 0)] <- end_years[which(end_years > 0)] * -1
  }


  if (n_models == 1) {
    cli::cli_alert_info("Only 1 model detected in `dat`. Function expects multiple models corresponding to unique retrospective peels.")
  }

  if (is.null(names(end_years))) {
    cli::cli_alert("`end_years` provided without names. names automatically applied.")
    names(end_years) <- dat$model |> unique()
  }

  if (!all(is.null(mohns_rho)) && length(mohns_rho) != n_models - 1) {
    cli::cli_alert_warning("Invalid number of mohn's rho values provided. Should be number of peels - 1. Mohn's rho values will not be reported.")
    mohns_rho <- NULL
  }

  if (!all(is.null(mohns_rho)) && is.null(names(mohns_rho))) {
    cli::cli_alert("`mohns_rho` values provided without names. names automatically applied.")
    names(mohns_rho) <- unique(dat$model)[-1]
  }

  retro_dat <- dat |>
    dplyr::filter(!is.na(year), !is.na(estimate)) |>
    dplyr::mutate(term_year = max(year)) |>
    dplyr::rowwise() |>
    dplyr::mutate(
      max_yr = term_year + end_years[which(model == names(end_years))],
      peel = abs(end_years[which(model == names(end_years))])
    ) |>
    dplyr::ungroup() |>
    dplyr::filter(year < max_yr - 1) |>
    dplyr::select(-term_year, -max_yr)


  func_pars <- list(
    dat = retro_dat,
    group = "peel",
    model = names(end_years), # turn this on to bypass interactive model selection and plot all available models
    make_rda = FALSE, # don't want to overwrite files from non-retro plots
    ...
  )

  plt <- do.call(func_name, func_pars)
  plot_data <- plt$layers[[2]]$data |>
    dplyr::rename(
      dplyr::any_of(c(estimate = "predicted_recruitment"))
    )

  if (show_end_year_points) {
    # get data from the "geom_line" elements and identfiy terminal year estimate
    term_dat <- plot_data |>
      dplyr::slice_max(order_by = year, n = 1, by = model)

    plt <- plt +
      ggplot2::geom_point(
        data = term_dat,
        ggplot2::aes(
          x = .data[["year"]],
          y = .data[["estimate"]],
          color = {
            if (length(unique(.data[["model"]])) > 1) {
              interaction(model, group_var)
            } else {
              group_var
            }
          }
        ),
        size = 3.5
      )
  }

  if (!all(is.null(mohns_rho))) {
    mohns_df <- data.frame(
      label = sprintf("%.3f", mohns_rho)
    )
    mohns_df$model <- names(mohns_rho)
    mohns_df$vjust <- 0.5 + seq_along(mohns_rho - 1) * 1.5
    mohns_df$label <- paste0(mohns_df$model, " Mohns Rho:\t", mohns_df$label)

    plt <- plt + ggplot2::geom_text(
      data = mohns_df,
      ggplot2::aes(
        x = Inf,
        y = Inf,
        label = label,
        vjust = vjust
      ),
      # family = "mono",
      size = 6,
      hjust = 1.1
    )
  }

  plt <- plt +
    ggplot2::scale_color_discrete(labels = unique(retro_dat$model)) +
    ggplot2::scale_fill_discrete(labels = unique(retro_dat$model)) +
    ggplot2::guides(
      color = ggplot2::guide_legend("Peel"),
      fill = ggplot2::guide_legend("Peel")
    )


  if (make_rda) {
    create_rda(
      object = plt,
      topic_label = glue::glue("retrospective_{quantity}"),
      fig_or_table = "figure",
      dat = NULL,
      dir = figures_dir,
      ref_line = ifelse(!is.null(names(ref_line)), names(ref_line), ref_line),
      scale_amount = scale_amount
    )

    cli::cli_alert_danger("No captions, alt-text, or key quantities were stored at this time.")
  }

  plt
}

#' Plot retrospective recruitment deviations
#'
#' Plot estimate recruitment deviations by cohort across retrospective
#' model peels.
#'
#' @inheritParams plot_spawning_biomass
#' @param model Character vector. Model names to include in the plot. If NULL, model selection follows the interactive setting.
#'
#' Default: `r paste(deparse(formals(plot_retrospective_recruitment)[["model"]]), collapse = " ")`
#'
#'
#' @param end_years Integer. Vector of what year, relative to the maximum
#' year present in `dat`, should be treated as the final year for each
#' model. This is equivalent to the number of years of data peeled away for
#' each model.
#'
#' Default: `r paste(deparse(formals(plot_retrospective_recruitment)[["end_years"]]), collapse = " ")`
#' 
#' @param cohort_years Integer. Vector of cohort years (year in which recruitment
#' occurred), to plot. May include forecast years. May be of different length than
#' `end_years`.
#' 
#' Default: `r paste(deparse(formals(plot_retrospective_recruitment)[["cohort_years"]]), collapse = " ")` (most recent `length(end_years)` cohorts)
#'
#' @param relative Logical. TRUE/FALSE; Whether to plot traditional squid plot, 
#' or to plot recruitment deviations relative to the value for which the most 
#' data is available. This creates a "funnel" plot.
#' 
#' Default: `r paste(deparse(formals(plot_retrospective_recruitment)[["relative"]]), collapse = " ")`
#'
#' @param group String. Single column that groups the data.
#'
#' Default: `r paste(deparse(formals(plot_retrospective_recruitment)[["group"]]), collapse = " ")`
#'
#' @return A plot showing estimates of recruitment for each cohort.
#'
#' @details The input is from an assessment model output file
#' translated to a standardized output (\link[stockplotr]{convert_output}).
#' There are options to return a `ggplot2` object or export an .rda object
#' containing associated caption and alternative text for the figure.
#'
#' @note
#' All plotting functions automatically recognize indexing variables and will
#' use them in groupings and/or facetting, but will prioritize the defined
#' group or facet by the function arguments. @seealso [process_data()].
#'
#' @seealso [convert_output()], [plot_timeseries()], [calculate_reference_point()], [reference_line()], [filter_data()], [process_data()], [export_kqs()], [insert_kqs()], [create_rda()], [plot_retrospective()]
#'
#' @export
#'
#' @examples
#' \dontrun{
#'
#'  ssb_est <- ss3_simple |>
#'    dplyr::filter(
#'      grepl("spawning_biomass|recruitment_deviations|spr", label),
#'      !is.na(year),
#'      abs(estimate) > 1e-7
#'    )
#' 
#'  peel_and_randomize <- function(data, peel){
#'      data |> 
#'          dplyr::group_by(module_name, label) |>
#'          dplyr::filter(year <= max(year, na.rm=TRUE) - peel) |> 
#'          dplyr::mutate(
#'              estimate = dplyr::case_when(
#'                  year >= max(year, na.rm=TRUE)-3 ~ estimate*rnorm(1),
#'                  TRUE ~ estimate
#'              ),
#'              model=paste0("retro-", peel)
#'          )
#'  }
#'
#'  data <- list(
#'      retro_0 = ssb_est |> peel_and_randomize(0),
#'      retro_1 = ssb_est |> peel_and_randomize(1),
#'      retro_2 = ssb_est |> peel_and_randomize(2),
#'      retro_3 = ssb_est |> peel_and_randomize(3),
#'      retro_4 = ssb_est |> peel_and_randomize(4)
#'  )
#'
#'  retro_dat <- Reduce(dplyr::bind_rows, data)
#'
#'  plot_retrospective_recruitment(
#'    dat = retro_dat,
#'    end_years = 0:-4, # four years of retrospective peels
#'    cohort_years = 2015:2020, # plot these 4 cohorts
#'    relative = FALSE,
#'    interactive = FALSE,
#'    module = "recruit"
#'  )
#' }
plot_retrospective_recruitment <- function(
  dat,
  end_years = NULL,
  cohort_years = NULL,
  relative = FALSE,
  era=NULL,
  module=NULL,
  model=NULL,
  group = "model",
  interactive=TRUE,
  make_rda = FALSE,
  figures_dir = getwd(),
  ...
) {

  check_data(dat)

  n_models <- length(unique(dat$model))

  if (is.null(end_years)) end_years <- rep(0, n_models)
  if (length(end_years) != n_models && n_models > 1) {
    cli::cli_alert_info("Different number of end_years ({length(end_years)}) and available models ({n_models}).")
    if(length(end_years) < n_models) {
      cli::cli_alert_info("Padding `end_years` with zeros to match number of models.")
      end_years <- c(end_years, rep(0, n_models - length(end_years)))
    }else{
      cli::cli_alert_info("Truncating `end_years` to match number of models.")
      end_years <- end_years[1:n_models]
    }
  }

  # Convert end_years to negatives for math
  if (any(end_years > 0)) {
    end_years[which(end_years > 0)] <- end_years[which(end_years > 0)] * -1
  }


  if (n_models == 1) {
    cli::cli_abort("Only 1 model detected in `dat`. Function expects multiple models corresponding to unique retrospective peels.")
  }

  if (is.null(names(end_years))) {
    cli::cli_alert("`end_years` provided without names. Names will be automatically extracted and applied.")
    names(end_years) <- dat$model |> unique()
  }

  prepared_data <- filter_data(
    dat,
    label_name="recruitment_deviations",
    module = module,
    model = names(end_years),
    interactive = interactive,
    geom = "line",
    group = group,
    allow_multiple_models = TRUE
  )

  if(is.null(cohort_years)){
    cohort_years <- (max(prepared_data$year)-n_models):max(prepared_data$year)
  }

  squid_dat <- prepared_data |>
    dplyr::distinct() |>
    dplyr::filter(year %in% cohort_years) |>
    # dplyr::select(estimate, year, model, era) |>
    dplyr::mutate(max_year = max(year)) |>
    split(~year) |>
    purrr::imap(function(df, index){
      df |>
        dplyr::mutate(cohort_age = max_year - year - dplyr::row_number() + 1) |>
        dplyr::filter(cohort_age >= 0)
    }) |>
    purrr::list_rbind()

  # Convert from squid to funnel plot
  if(relative){
    squid_dat <- squid_dat |>
      dplyr::group_by(year) |>
      dplyr::mutate(
        estimate = estimate-estimate[cohort_age==max(cohort_age)],
        estimate_lower = estimate_lower-estimate_lower[cohort_age==max(cohort_age)],
        estimate_upper = estimate_upper-estimate_upper[cohort_age==max(cohort_age)]
      )
  }

  squid_dat <- squid_dat |>
    dplyr::ungroup() |>
    dplyr::group_by(year) |>
    dplyr::mutate(
      # if relative=TRUE, place labels at the youngest cohort age; otherwise, place them at the oldest cohort age.
      cohort_label = ifelse(
        cohort_age == (if (relative) min(cohort_age) else max(cohort_age)) & !duplicated(cohort_age), 
        as.character(year), 
        ""
      )
    ) |>
    dplyr::ungroup() |>
    dplyr::mutate(
      cohort_year=factor(year),
      cohort_age=factor(cohort_age, levels=0:max(squid_dat$cohort_age))
    )

  plt <- ggplot2::ggplot(squid_dat)+
    ggdist::geom_lineribbon(
      ggplot2::aes(
        x=cohort_age, 
        y=estimate, ymin=estimate_lower, ymax=estimate_upper, 
        color=cohort_year, group=cohort_year, fill=cohort_year
      ), 
      linewidth=0.75, alpha=0.3
    )+
    ggplot2::geom_point(
      ggplot2::aes(x=cohort_age, y=estimate, color=cohort_year), 
      size=2
    )+ 
    ggplot2::geom_hline(yintercept=0.0, linetype="solid", color="gray")+
    ggrepel::geom_text_repel(
      ggplot2::aes(x=cohort_age, y=estimate, label=cohort_label, color=cohort_year),
      nudge_x=ifelse(squid_dat$cohort_label == "", 0, if (relative) -0.25 else 0.25),
      direction="y", hjust=if (relative) 1 else 0, point.padding=0.25, box.padding=0.3,
      max.overlaps=Inf, show.legend=FALSE, seed=1
    )+
    ggplot2::scale_x_discrete(expand=ggplot2::expansion(add=if (relative) c(1.5, 0.6) else c(0.6, 1.5)))+
    ggplot2::scale_y_continuous(
      limits=c(
        min(-1,min(squid_dat$estimate*1.5)), 
        max(1, max(squid_dat$estimate*1.5))
      )
    )+
    ggplot2::guides(
      color=ggplot2::guide_legend("Cohort Year"),
      fill=ggplot2::guide_legend("Cohort Year")
    )+
    ggplot2::labs(x="Cohort Age", y="Recruitment Deviation")+
    theme_noaa()

    if (make_rda) {
      create_rda(
        object = plt,
        topic_label = glue::glue("squid_retrospective_{quantity}"),
        fig_or_table = "figure",
        dat = NULL,
        dir = figures_dir,
        ref_line = ifelse(!is.null(names(ref_line)), names(ref_line), ref_line),
        scale_amount = scale_amount
      )

      cli::cli_alert_danger("No captions, alt text, or key quantities were stored at this time.")
    }

    if (exists("selected_module")) {
      rm(selected_module, envir = .GlobalEnv)
    }

    if (exists("selected_model")) {
      rm(selected_model, envir = .GlobalEnv)
    }

    plt

}
