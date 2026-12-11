table_likelihoods <- function(
  dat,
  interactive = TRUE,
  group = NULL,
  module = NULL,
  model = NULL,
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

  # Add check if there is any data
  if (nrow(prepared_data) == 0) {
    cli::cli_abort("No likelihood data found.")
  }

  fleetagg_likelihood <- prepared_data |>
        dplyr::group_by(label, model) |>
        dplyr::summarise(likelihood=sum(likelihood)) |>
        dplyr::ungroup()

  total_likelihood_data <- fleetagg_likelihood |> 
    dplyr::group_by(model) |>
    dplyr::summarise(
        likelihood = sum(likelihood, na.rm=TRUE)
    ) |>
    dplyr::mutate(
      label="total",
    ) |>
    dplyr::bind_rows(fleetagg_likelihood)  |>
    dplyr::mutate(
      label = stringr::str_to_sentence(label),
      likelihood = round(likelihood, digits = digits)
    )

  if(length(unique(total_likelihood_data$model)) > 1) {
    cli::cli_alert_info("Multiple models found.")
    table_data <- total_likelihood_data |>
      tidyr::pivot_wider(
        names_from = label,
        values_from = likelihood
      )
  }else{
    table_data <- total_likelihood_data |>
      dplyr::select(label, likelihood)
  }
  
  final <- table_data |>
    dplyr::rename(Model=model) |>
    gt::gt() |>
    theme_table()
  final

}
