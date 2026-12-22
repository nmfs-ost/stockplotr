#' Export all figures and tables
#'
#' Export all figures and tables to Rda files within one function.
#' This primary purpose of this function is to quickly export all
#' available figures and tables. We recommend running individual
#' plotting functions for greater customization of figures and tables.
#'
#' @inheritParams plot_spawning_biomass
#' @param interactive Logical. TRUE/FALSE; whether to prompt for interactive selections.
#'
#' Default: `r paste(deparse(formals(save_all_plots)[["interactive"]]), collapse = " ")`
#'
#' @param figures_tables_dir Path. Directory where the rda files are saved,
#' in "figures" and "tables" folders that are created if needed.
#'
#' Default: `r paste(deparse(formals(save_all_plots)[["figures_tables_dir"]]), collapse = " ")`
#'
#' @param plot_recruitment_options List. List object of parameter values to pass
#' directly to the `plot_recruitment` function. All default parameters for the
#' `plot_recruitment` function, except for `dat`, can be overridden with this list
#' object.
#'
#' Default: `r paste(deparse(formals(save_all_plots)[["plot_recruitment_options"]]), collapse = " ")`
#'
#' @param plot_natural_mortality_options List. List object of parameter values to pass
#' directly to the `plot_natural_mortality_options` function. All default parameters for the
#' `plot_natural_mortality_options` function, except for `dat`, can be overridden with this list
#' object.
#'
#' Default: `r paste(deparse(formals(save_all_plots)[["plot_natural_mortality_options"]]), collapse = " ")`
#'
#' @param table_total_catch_options List. List object of parameter values to pass
#' directly to the `table_total_catch_options` function. All default parameters for the
#' `table_total_catch_options` function, except for `dat`, can be overridden with this list
#' object.
#'
#' Default: `r paste(deparse(formals(save_all_plots)[["table_total_catch_options"]]), collapse = " ")`
#'
#' ... Additional list objects of parameter values to pass directly to corresponding
#' plot or table functions. Parameter names should follow the naming convention
#' `{function_name}_options`. All default parameters, except for `dat`, of this function
#' can be overridden with this list object. See example.
#'
#' @returns Rda files for each figure/table.
#'
#' @seealso [convert_output()], [create_rda()]
#'
#' @details The input is from an assessment model output file
#' translated to a standardized output (\link[stockplotr]{convert_output}).
#' 
#' Plotting and table functions remove `selected_model` and `selected_module`
#' from the global environment when they finish, including when they error.
#' Any existing global variables with these names are also removed.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' save_all_plots(
#'   dat = example_data,
#'   plot_spawning_biomass_options = list(
#'     ref_line = "unfished"
#'   ),
#'   plot_abundance_at_age_options = list(
#'     scale_amount = 1,
#'     proportional = FALSE
#'   )
#' )
#' }

#' \dontrun{
#' save_all_plots(
#'    dat = example_data,
#'    figures_tables_dir = fs::path("outputs/figures"),
#'    plot_recruitment_options = list(
#'      module = "TIME_SERIES",
#'      unit_label = "mt"
#'    ),
#'    plot_spawning_biomass_options = list(
#'      ref_line = "unfished"     # customize reference line for spawning biomass plot
#'    ),
#'    plot_abundance_at_age_options = list(
#'      scale_amount = 1,         # custom scale for abundance-at-age plot
#'      proportional = FALSE      # don't proportionalize abundance-at-age
#'    ),
#'    plot_spr_options = list(
#'      ylab = "Fishing Intensity (1-SPR)/(1-SPR_ref)" # custom Y label for SPR plot
#'    ),
#'    plot_fishing_mortality_options = list(
#'      facet = "fleet",    # facet fishing mortality plot by "fleet"
#'      group = "fleet"     # group fishing mortality plot by "fleet"
#'    )
#' )
#' }
save_all_plots <- function(
  dat,
  interactive = FALSE,
  figures_tables_dir = getwd(),
  # These three functions require having default parameters because of
  # no standard default modules
  plot_recruitment_options = list(module = "TIME_SERIES"),
  plot_natural_mortality_options = list(module = "Natural_Mortality"),
  table_total_catch_options = list(module = "TIME_SERIES"),
  # All other functions can be modified with appropriate *_options
  # parameter lists.
  ...
) {
  check_data(dat)

  all_params <- as.list(environment(), all = TRUE)
  make_rda <- TRUE

  cli::cli_h1("Starting export of figures and tables")

  # These arguments are used by every plot and table
  default_args <- list(
    dat = dat,
    interactive = interactive,
    make_rda = TRUE,
    figures_dir = figures_tables_dir
  )

  # all_R_files <- list.files(
  #     file.path(here::here(), "R"),
  # )
  # plottab_function_files <- all_R_files[grepl("plot_|table_", all_R_files)]
  # # Remove table_afsc_tier function for now
  # plottab_function_files <- plottab_function_files[!grepl("afsc", plottab_function_files)]
  helper_functions <- c("plot_timeseries", "plot_aa", "plot_obsvpred", "plot_error", "plot_retrospective", "table_afsc_tier", "plot_composition", "clear_plot_selections")

  # plottab_functions <- sub("\\.[^\\.]*$", "", plottab_function_files)
  all_functions <- ls(getNamespace("stockplotr"))
  all_plottab_functions <- all_functions[grepl("plot_|table_", all_functions)]
  plottab_functions <- all_plottab_functions[!(grepl(paste0(helper_functions, collapse = "|"), all_plottab_functions))]

  for (i in seq_along(plottab_functions)) {
    func_name <- plottab_functions[i]
    func_specific_args <- all_params[paste0(func_name, "_options")][[1]]

    func_pars <- default_args
    if (!is.null(func_specific_args)) {
      func_pars <- c(default_args, func_specific_args)
    }

    # switch from "figures_dir" to "tables_dir" dynamically
    if (grepl("table", func_name)) {
      names(func_pars)[which(names(func_pars) == "figures_dir")] <- "tables_dir"
    }

    cli::cli_alert_info("Exporting: {func_name} figure")
    tryCatch(
      {
        suppressMessages(
          do.call(func_name, func_pars) # Execute plotting/table function
        )
      },
      error = function(e) {
        cli::cli_alert_danger("Failed to execute: {func_name}.")
        cli::cli_alert("Tip: check that your arguments are correct.")
        for (a in seq_along(func_specific_args)) {
          arg_name <- names(func_specific_args)[a]
          arg_value <- as.character(func_specific_args[a])
          cli::cli_li("{arg_name} = {arg_value}")
        }
        # The message only: printing the condition prints the whole call, data included
        cli::cli_alert_danger("{conditionMessage(e)}")
      }
    )
  }
}
