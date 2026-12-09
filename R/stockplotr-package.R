#' @details
#' Plotting and table functions remove `selected_model` and `selected_module`
#' from the global environment when they finish, including when they error.
#' Any existing global variables with these names are also removed.
#'
#' @keywords internal
"_PACKAGE"

## usethis namespace: start
#' @importFrom lifecycle deprecated
#' @importFrom rlang .data
## usethis namespace: end
NULL

## quiets concerns of R CMD check re: the .'s that appear in pipelines
globvar <- c(
  "Label", "age", "alt_text", "area", "as_chunk", "caption", "comma", "dat", "end_year",
  "estimate", "estimate_lower", "estimate_upper", "estimate_y", "expected", "fleet",
  "growth_pattern", "label", "max_est", "max_est_yr", "module_name", "predicted",
  "figures_tables_dir", "recruitment", "sex", "spawning_biomass", "topic_label", "total_catch",
  "type", "uncertainty", "uncertainty_label", "val", "where", "year",
  ":=", "Year", "avg", "estimate_orig", "interm", "season", "tables_dir", "time", "total_fish",
  "years_per_year", ".data", "cohort", "era", "expected_recruitment", "group_var", "model",
  "plot_data", "quantile", "rda_dir", "reorder", "total_estimate", "zvar", "filter_data",
  "Component", "age_bins", "alt_label", "final_df", "init", "keyword", "len_bins",
  "like", "match_key", "morph", "nsim", "output", "output_order", "parm_stdev", "seas",
  "sexes", "subseas", "unique_count", "value", "yr", "fleet_names", "across",
  "everything", "fleet_name", "name", "value_new", "y", ".", "x",
  "Fleet", "length_bins", "month", "na.omit", "rp_dat", "selected_module", "Variable", "new_value", "Value", "rda", "Catch", "matches", "Category", "Unit",
  # Rceattle conout terms
  "n", "observation", "selectivity_block", "log_sd", "fleet_code",
  "q_block", "species", "indices_observed", "indices_predicted",
  "catch_h", "catch", "catch_predicted", "age0_length1", "sample_size",
  "dim_info", "label_init", "unit_label",
  "age_a", "age_transition_index", "age_transition_name", "length.at.age", "max_yr",
  "pairs", "ref_line", "scale_amount", "selected_model", "slice_label", "term_year",
  "variable", "vjust"
)
if (getRversion() >= "2.15.1") utils::globalVariables(globvar)
