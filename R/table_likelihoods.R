#' Plot likelihood components as a horizontal bar chart
#' 
#' Plot likelihood components as a horizontal bar chart.
#' 
#' @details The `example_data` dataset is not currently compatible.
#'
#' @inheritParams table_landings
#' 
#' @param by_fleet Logical, whether to break likelihood components into
#' fleet specific groupings. Fleet names become subheader groups in table.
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
  by_fleet = FALSE,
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

  if(by_fleet){
    cli::cli_alert_info("Plotting likelihood components by fleet.")
    facet <- "fleet"
    group_by <- c("model", "fleet")
  }else{
    group_by <- c("model")
  }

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
  )

    
  if(!by_fleet){
    fleetagg_likelihood <- prepared_data |>
      dplyr::group_by(label, model) |>
      dplyr::summarise(likelihood=sum(likelihood)) |>
      dplyr::ungroup() |>
      dplyr::mutate(
        fleet = NA_character_
      )
  }else{
    fleetagg_likelihood <- prepared_data |>
      dplyr::group_by(label, fleet, model) |>
      dplyr::summarise(likelihood=sum(likelihood)) |>
      dplyr::ungroup() |>
      dplyr::mutate(
        fleet = dplyr::case_when(is.na(fleet) ~ "Other", TRUE ~ fleet)
      )
  }

  total_likelihood_data <- fleetagg_likelihood |> 
    dplyr::group_by(dplyr::across(dplyr::all_of(group_by))) |>
    dplyr::summarise(
        likelihood = sum(likelihood, na.rm=TRUE)
    ) |>
    dplyr::mutate(
      label="total",
    ) |>
    dplyr::bind_rows(fleetagg_likelihood) |>
    # This ensures that likelihood components that are not directly
    # attributed to a fleet get a human readable name ("None")
    dplyr::mutate(
      likelihood = round(likelihood, digits = digits)
    )

   if(by_fleet && summarise_fleets){
      total_likelihood_data <- total_likelihood_data |> 
          dplyr::group_by(model) |>
          dplyr::summarise(
              fleet=NA_character_,
              label = "Total",
              likelihood = sum(likelihood)
          ) |> dplyr::bind_rows(total_likelihood_data) |>
          dplyr::mutate(
              fleet = factor(fleet, levels=c(unique(total_likelihood_data$fleet)))
          )
    }

  if(remove_zeros)
      total_likelihood_data <- total_likelihood_data |> dplyr::filter(likelihood != 0)

  if(length(unique(total_likelihood_data$model)) > 1) {
    cli::cli_alert_info("Multiple models found.")
    table_data <- total_likelihood_data |>
      tidyr::pivot_wider(
        names_from = model,
        values_from = likelihood
      )
  }else{
    table_data <- total_likelihood_data |>
      dplyr::select(label, fleet, likelihood)
  }
  
  final <- table_data |>
    dplyr::mutate(label = stringr::str_to_sentence(label)) |>
    # dplyr::rename(Component=label) |>
    gt::gt(
      rowname_col = "label",
      groupname_col = "fleet",
      omit_na_group = TRUE,
    ) |>
    gt::tab_stubhead(label = "Component") |>
    gt::tab_stub_indent(rows=dplyr::everything()) |>
    gt::sub_missing(missing_text = "--") |>
    gt::tab_options(
      row_group.font.weight = "bold"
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
