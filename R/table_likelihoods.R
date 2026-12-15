#' Plot likelihood components as a horizontal bar chart
#' 
#' Plot likelihood components as a horizontal bar chart.
#' 
#' @details The `example_data` dataset is not currently compatible.
#'
#' @inheritParams table_landings
#' 
#' @param group String, how to group likelihood components. If
#' "fleet", subheader rows for each fleet will be created in the table.
#' 
#' Default: NULL (no grouping)
#' 
#' Default: FALSE
#' 
#' @param summarise_fleets Logical, whether to aggregate fleet specific 
#' likelihood components into an additional "total" likelihood entry. 
#' 
#' Default: FALSE
#' 
#' @param remove_zeros Logical, whether to remove likelihood components that
#' are 0. This simplifies tables by removing likelihood components that
#' are not contributing to the likelihood.
#' 
#' Default: TRUE
#' 
#' 
#' @return A table showing the value of likelihood components, optionally
#' across fleets.
#' 
#' @export 
#' 
#' @examples
#' \dontrun{
#' 
#' # `example_data` not presently compatible
#' 
#' table_likelihoods(
#'   ss3_simple
#' )
#' table_likelihoods(
#'   ss3_simple,
#'   by_fleet = TRUE
#' )
#' table_likelihoods(
#'   ss3_simple,
#'   by_fleet = TRUE,
#'   summarise_fleets = TRUE,
#' )
#' }
table_likelihoods <- function(
  dat,
  summarise_fleets = FALSE,
  remove_zeros = FALSE,
  interactive = TRUE,
  group = NULL,
  module = NULL,
  model = "all",
  digits = 2,
  make_rda = FALSE,
  tables_dir = getwd()
){

  if(!is.null(group)) 
    group <- match.arg(group, c("none", "model", "fleet"), several.ok = FALSE)
  
  by_fleet <- "fleet" %in% group
  group_by <- unique(c("model", group))

  bam_throw_away <- c("w\\.", "^w_", "*_weight", "lk_total", "lk_unwgt_data", "gradient_max")

  # This is specifically for FIMS which stores likelihood data without
  # a specific likelihood module.
  if("likelihoods" %notin% unique(dat$module_name)){
      dat <- dat |> dplyr::mutate(
          module_name = dplyr::case_when(
              !is.na(likelihood) ~ "likelihood",
              TRUE ~ module_name
          )
      )
  }

  prepared_data <- filter_data(
    dat = dat,
    label_name = "",
    geom="line",
    era=NULL,
    group=group,
    model=model,
    module="like",
    scale_amount=1,
    interactive=interactive,
    allow_multiple_models = TRUE
  ) |> dplyr::filter(
    !grepl("laplace_obj_fun", label), # get ride of SS3 lapalce objective function component
    !grepl(paste(bam_throw_away, collapse="|"), label) # get rid of weird BAM components
  ) |>
    dplyr::select(label, fleet, likelihood, model) |>
    dplyr::mutate(
      fleet = dplyr::case_when(
        is.na(fleet) ~ "Other Components",
        TRUE ~ fleet
      )
    )

  model_total_likelihood_data <- prepared_data |> 
    agg_likelihood(group_by = "model") |>
    dplyr::mutate(
        fleet=NA_character_,
        label = "total"
    )

  component_total_likelihood_data <- prepared_data |> 
    agg_likelihood(group_by = c("label", group_by))
    
  fleet_total_likelihood_data <- prepared_data |> 
    agg_likelihood(group_by = group_by) |>
    dplyr::mutate(
      label="total",
    )

  likelihood_data <- dplyr::bind_rows(
    model_total_likelihood_data,
    if(!by_fleet) component_total_likelihood_data else data.frame(),
    if(by_fleet && summarise_fleets) fleet_total_likelihood_data else data.frame(),
    if(by_fleet) prepared_data else data.frame(),
  ) |>
    dplyr::mutate(
      fleet = factor(fleet, levels=c("total", unique(prepared_data$fleet))),
      label = stringr::str_to_sentence(label),
      likelihood = round(likelihood, digits)
    ) 

  if(remove_zeros)
      likelihood_data <- likelihood_data |> dplyr::filter(likelihood != 0)

  if(length(unique(likelihood_data$model)) > 1) {
    cli::cli_alert_info("Multiple models found.")
    table_data <- likelihood_data |>
      tidyr::pivot_wider(
        names_from = model,
        values_from = likelihood
      )
  }else{
    table_data <- likelihood_data |>
      dplyr::select(label, fleet, likelihood)
  }
  
  final <- table_data |>
    # this arrangement is a hack to show total likelihoods at top of table always
    dplyr::arrange(desc(is.na(fleet)), fleet) |>
    gt::gt(
      rowname_col = c("fleet", "label"),
      # groupname_col = "fleet",
      rownames_to_stub = FALSE,
      row_group_as_column = TRUE,
      omit_na_group = TRUE
    ) |>
    gt::tab_stubhead(label = c("Fleet", "Component")) |>
    gt::tab_stub_indent(rows = gt::everything()) |>
    gt::tab_spanner(label="Model", columns = gt::everything()) |>
    gt::fmt_number() |>
    gt::sub_missing(missing_text = "--") |>
    gt::cols_align_decimal() |>
    gt::cols_align(align ="left", columns = "label") |>
    gt::tab_style(
      style = list(
        gt::cell_borders(
          sides = c("top", "bottom"),
          color = "#dddddd",
          weight = gt::px(3)
        )
      ),
      locations = gt::cells_body(
        columns = gt::everything(),
        rows = 1
      )
    ) |>
    gt::tab_style(
      locations = gt::cells_stub(rows=1),
      style = list(
        gt::cell_borders(sides = c("top", "bottom"), color = "#dddddd", weight = gt::px(3))
      )
    ) |>
    gt::tab_style(
      locations = gt::cells_stub(),
      style = list(
        gt::cell_text(v_align="top")
      )
    ) |>
    gt::tab_options(
      stub.font.weight = "bold"
    ) |>
    gt::text_transform(
      locations = gt::cells_row_groups(),
      fn = function(x) {
        ifelse(x=="Other", "Other Components", paste0("Fleet: ", x))
      }
    ) |>
    theme_table()

   # export figure to rda if argument = T
  if (make_rda == TRUE) {
    # Obtain relevant key quantities for captions/alt text
    n.likelihood.models <- length(unique(total_likelihood_data$model))
    likelihoods.extra.info <- ""
    if(by_fleet)
      likelihoods.extra.info <- "Likelihood components are broken down and grouped by fleet."

    # calculate & export key quantities
    export_kqs(n.likelihood.models, likelihoods.extra.info, dir = tables_dir)

    # Add key quantities to captions/alt text
    insert_kqs(n.likelihood.models, likelihoods.extra.info, dir = tables_dir)

    print(gsub("table_", "", utils::tail(as.character(sys.call()[[1]]), n = 1)))
    create_rda(
      object = final,
      # get name of function and remove "table_" from it
      topic_label = gsub("table_", "", utils::tail(as.character(sys.call()[[1]]), n = 1)),
      fig_or_table = "table",
      dat = dat,
      dir = tables_dir,
      table_df = table_data
    )
  }
  
  final

}

table_likelihoods(
  yellrock_sens_models,
  group = "fleet",
  summarise_fleets = TRUE,
  remove_zeros = TRUE
)

# table_likelihoods(
#   yellrock_sens_models, 
#   remove_zeros=TRUE, 
#   by_fleet=TRUE, 
#   summarise_fleets=TRUE,
#   make_rda=TRUE
# )

agg_likelihood <- function(data, group_by){
  data |>
    dplyr::summarise(
      likelihood = sum(likelihood, na.rm=TRUE),
      .by = group_by
    )
}
