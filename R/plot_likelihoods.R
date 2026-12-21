#' Plot likelihood components as a horizontal bar chart
#' 
#' Plot likelihood components as a horizontal bar chart.
#' 
#' @details The `example_data` dataset is not currently compatible.
#'
#' @inheritParams plot_spawning_biomass
#' @param model Character vector. Model names to include in the plot. If NULL, model selection follows the interactive setting.
#'
#' Default: `r paste(deparse(formals(plot_likelihoods)[["model"]]), collapse = " ")`
#'
#' 
#' @param by_fleet Logical, whether to plot fleet specific likelihood
#' components or not
#' 
#' Default: `r paste(deparse(formals(plot_likelihoods)[["by_fleet"]]), collapse = " ")`
#' 
#' @param summarise_fleets Logical, whether to aggregate fleet specific 
#' likelihood components into an additional "total" likelihood when plotting
#' fleet specific likelihoods. Only applied when `by_fleet=TRUE`.
#' 
#' Default: `r paste(deparse(formals(plot_likelihoods)[["summarise_fleets"]]), collapse = " ")`
#' 
#' @param remove_zeros Logical, whether to remove likelihood components that
#' are 0. This simplifies the plots by removing likelihood components that
#' are not contributing to the likelihood.
#' 
#' Default: `r paste(deparse(formals(plot_likelihoods)[["remove_zeros"]]), collapse = " ")`
#' 
#' @param show_values Logical, whether to display the likelihood values on the bars.
#'
#' Default: `r paste(deparse(formals(plot_likelihoods)[["show_values"]]), collapse = " ")`
#' 
#' @return A plot showing the value of likelihood components, optionally
#' across fleets.
#' 
#' @export 
#' 
#' @examples
#' \dontrun{
#' 
#' # `example_data` not presently compatible
#' dat <- convert_output(r4ss::SSgetoutput(dir = "path/to/model"))
#' 
#' plot_likelihoods(
#'   dat,
#' )
#' plot_likelihoods(
#'   dat,
#'   by_fleet = TRUE,
#'   show_values = TRUE
#' )
#' plot_likelihoods(
#'   dat,
#'   by_fleet = TRUE,
#'   summarise_fleets = TRUE,
#' )
#' }
plot_likelihoods <- function(
    dat,
    by_fleet=FALSE,
    summarise_fleets=FALSE,
    remove_zeros = TRUE,
    show_values = FALSE,
    group=NULL,
    facet=NULL,
    model=NULL,
    interactive = TRUE,
    make_rda = FALSE,
    figures_dir = getwd(),
    ...
){
    check_data(dat)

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
        geom="bar",
        era=NULL,
        group=group,
        facet=facet,
        model=model,
        module="like",
        scale_amount=1,
        interactive=TRUE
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
          fleet = "None"
        )
    }else{
      fleetagg_likelihood <- prepared_data |>
        dplyr::group_by(label, fleet, model) |>
        dplyr::summarise(likelihood=sum(likelihood)) |>
        dplyr::ungroup()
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
        fleet = dplyr::case_when(
          is.na(fleet) ~ "None",
          TRUE ~ fleet
        )
      )

    # get all of the columns back
    total_likelihood_data[setdiff(tolower(names(prepared_data)), tolower(names(total_likelihood_data)))] <- NA
    # prepared_data <- total_likelihood_data

    processing <- process_data(
        dat = total_likelihood_data,
        value_column = "likelihood",
        group = NULL,
        facet = facet
    )

    plot_data <- processing[[1]] |> dplyr::filter(!is.na(likelihood))
    if(remove_zeros)
      plot_data <- plot_data |> dplyr::filter(likelihood != 0)

    if(by_fleet && summarise_fleets){
        plot_data <- plot_data |> 
            dplyr::group_by(model, group_var, label) |>
            dplyr::summarise(
                fleet="Total",
                likelihood = sum(likelihood)
            ) |> dplyr::bind_rows(plot_data) |>
            dplyr::mutate(
                fleet = factor(fleet, levels=c("Total", unique(dat$fleet)))
            )
    }
    
    group <- processing[[2]]
    # if (!is.null(processing[[3]])) facet <- processing[[3]]

    plt <- ggplot2::ggplot(plot_data)+
        ggplot2::geom_col(
            ggplot2::aes(
                y=label, 
                x=likelihood, 
                fill=if(length(unique(model))>1){
                    .data[["model"]]
                }else{
                    .data[["label"]]
                }
            ),
            position="dodge", stat="identity"
        )+
        ggplot2::geom_vline(xintercept=0, linetype="dashed")+
        ggplot2::scale_x_continuous(
            limits= ~ c(-max(abs(.x))*1.2, max(abs(.x))*1.2),
            expand = ggplot2::expansion(mult = 0.15),
            labels = scales::label_wrap(width = 15)
        )+
        ggplot2::guides()+
        ggplot2::labs(
            y="Likelihood Component", 
            x="Likelihood Contribution",
            fill = if(length(unique(plot_data$model))>1){
                    "Model"
                }else{
                    "Component"
                }
        )+
        theme_noaa()

    if(show_values){

        plt <- plt + ggplot2::geom_text(
            ggplot2::aes(
                y=label,
                x=(60*sign(likelihood))+(likelihood),
                label=prettyNum(round(likelihood, 2), big.mark=","),
                hjust = ifelse(likelihood < 0, 1, 0)
            )
        )

    }

    # Check if facet(s) are desired
    if (!is.null(facet) & length(facet) > 0) {
        facet <- paste("~", paste(facet, collapse = " + "))
        facet_formula <- stats::reformulate(facet)

        plt <- plt + ggplot2::facet_wrap(facet_formula, labeller = function(labels) {
            # Clean column names (e.g., "growth_pattern" -> "Growth Pattern")
            names(labels) <- tools::toTitleCase(gsub("_", " ", names(labels)))

            # Combine into "Variable: Value" format
            lapply(names(labels), function(var) paste0(var, ": ", labels[[var]]))
        })
    }

    plt
}
