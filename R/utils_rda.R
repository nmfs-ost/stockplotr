# @@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
# RDA utility functions
# @@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@

#' Calculate key quantities
#'
#' @param returned_kq String. Key quantity to be returned.
#' @param prepared_data Data frame. The prepared_data object.
#' @param dat Data frame. The original data object.
#' @param final ggplot2 object. The final figure.
#' @param relative Logical. TRUE/FALSE; specify whether to set y-axis values relative to the ref_line value.
#' @param module Character vector. Module name found in `dat$module_name`.
#' @param ... Additional arguments to be passed to the function.
#'
#' @return The value of the specified key quantity.
#'
#' @examples \dontrun{
#' calc_kqs(
#'   returned_kq = "F.min",
#'   dat = dat
#' )
#' }
calc_kqs <- function(returned_kq,
                     prepared_data = NULL,
                     dat = NULL,
                     final = NULL,
                     relative = NULL,
                     module = NULL,
                     ...) {
  # plot_stock_recruitment()-----
  if (returned_kq == "sr.age.min") {
    return(
      dat |>
        dplyr::filter(!is.na(year) & !is.na(age)) |>
        dplyr::slice(which.min(age)) |>
        dplyr::select(age) |>
        as.numeric()
    )
  }

  # plot_spawning_biomass()-----
  if (returned_kq %in% c("rel.ssb.min", "rel.ssb.max")) {
    rel.ssb <- final[["layers"]][[2]][["data"]] |>
      as.data.frame() |>
      dplyr::pull(estimate)
    rel.ssb.min <- rel.ssb |>
      min() |>
      round(digits = 3)
    rel.ssb.max <- rel.ssb |>
      max() |>
      round(digits = 3)
    return(ifelse(returned_kq == "rel.ssb.max", rel.ssb.max, rel.ssb.min))
  }

  # plot_biomass()-----
  if (returned_kq %in% c("rel.B.min", "rel.B.max")) {
    rel.B <- final[["layers"]][[2]][["data"]] |>
      as.data.frame() |>
      dplyr::pull(estimate)
    rel.B.min <- rel.B |>
      min() |>
      round(digits = 3)
    rel.B.max <- rel.B |>
      max() |>
      round(digits = 3)
    return(ifelse(returned_kq == "rel.B.min", rel.B.min, rel.B.max))
  }

  if (returned_kq == "B.min") {
    return(min(prepared_data$estimate) |> round(digits = 3))
  }

  if (returned_kq == "B.max") {
    return(max(prepared_data$estimate) |> round(digits = 3))
  }

  if (returned_kq == "B.start.year") {
    return(min(prepared_data$year) |> round(digits = 3))
  }

  if (returned_kq == "B.end.year") {
    return(max(prepared_data$year) |> round(digits = 3))
  }

  if (returned_kq %in% c("B.terminal.min", "B.terminal.max", "B.terminal.year", "B.terminal.est")) {
    B.terminal.df <- filter_data(
      dat = dat,
      label_name = ifelse(relative, "biomass_biomass_unfished|biomass_ratio", "^biomass$"),
      geom = "line",
      group = NULL,
      facet = NULL,
      era = "time",
      module = selected_module,
      scale_amount = 1,
      interactive = FALSE
    ) |>
      dplyr::filter(year == max(year, na.rm = T))

    B.terminal.year <- B.terminal.df |>
      dplyr::pull(year) |>
      unique()

    B.terminal.est <- B.terminal.df |>
      dplyr::pull(estimate) |>
      unique() |>
      round(digits = 3)

    if (length(B.terminal.est) > 1) {
      B.terminal.est <- B.terminal.df |>
        dplyr::filter(is.na(age)) |>
        dplyr::pull(estimate) |>
        unique() |>
        round(digits = 3)

      if (length(B.terminal.est) > 0) {
        B.terminal.est <- NA
        B.terminal.uncert <- NA
      } else {
        B.terminal.uncert <- B.terminal.df |>
          dplyr::filter(is.na(age)) |>
          dplyr::select(uncertainty) |>
          as.numeric()
      }
      if (length(B.terminal.est) == 0) {
        B.terminal.est <- NA
      }
    } else {
      B.terminal.uncert <- B.terminal.df |>
        dplyr::select(uncertainty) |>
        as.numeric()
    }

    if (is.na(B.terminal.uncert)) {
      B.terminal.uncert <- NA
      B.terminal.min <- NA
      B.terminal.max <- NA
    } else {
      B.terminal.min <- round((B.terminal.est - B.terminal.uncert), digits = 3)
      B.terminal.max <- round((B.terminal.est + B.terminal.uncert), digits = 3)
    }

    if (returned_kq == "B.terminal.min") {
      return(B.terminal.min)
    } else if (returned_kq == "B.terminal.max") {
      return(B.terminal.max)
    } else if (returned_kq == "B.terminal.est") {
      return(B.terminal.est)
    } else if (returned_kq == "B.terminal.year") {
      return(B.terminal.year)
    }
  }

  if (returned_kq == "sb_msy") {
    return(
      dat |>
        dplyr::filter(label == "spawning_biomass_msy") |>
        dplyr::select(estimate) |>
        as.numeric() |>
        round(digits = 3)
    )
  }

  if (returned_kq == "b_sb_msy") {
    return(
      dat |>
        dplyr::filter(label == "biomass_msy_spawning_biomass_msy") |>
        dplyr::select(estimate) |>
        as.numeric() |>
        round(digits = 3)
    )
  }

  if (returned_kq == "B.msy") {
    if ("spawning_biomass_msy" %in% dat$label) {
      sb_msy <- dat |>
        dplyr::filter(label == "spawning_biomass_msy") |>
        dplyr::select(estimate) |>
        as.numeric()
      b_sb_msy <- dat |>
        dplyr::filter(label == "biomass_msy_spawning_biomass_msy") |>
        dplyr::select(estimate) |>
        as.numeric()
      B.msy <- round(sb_msy * b_sb_msy, digits = 3)
      return(B.msy)
    } else if ("bmsy" %in% dat$label) {
      return(
        dat |>
          dplyr::filter(label == "bmsy") |>
          dplyr::select(estimate) |>
          as.numeric() |>
          round(digits = 3)
      )
    }
  }

  if (returned_kq %in% c("B.msy.min", "B.msy.max")) {
    B.msy <- dat |>
      dplyr::filter(label == "bmsy") |>
      dplyr::select(estimate) |>
      as.numeric()
    B.msy_uncert <- dat |>
      dplyr::filter(label == "bmsy") |>
      dplyr::select(uncertainty) |>
      as.numeric()
    B.msy.min <- round((B.msy - B.msy_uncert), digits = 3)
    B.msy.max <- round((B.msy + B.msy_uncert), digits = 3)
    return(ifelse(returned_kq == "B.msy.min", B.msy.min, B.msy.max))
  }

  # plot_fishing_mortality()-----
  if (returned_kq %in% c("F.max", "F.min")) {
    F.df <- prepared_data$estimate |>
      na.omit()
    F.max <- F.df |>
      max() |>
      round(digits = 3)
    F.min <- F.df |>
      min() |>
      round(digits = 3)
    return(ifelse(returned_kq == "F.max", F.max, F.min))
  }

  if (returned_kq == "F.target") {
    F.target <- dat |>
      dplyr::filter(grepl("f_target", label) | grepl("f_msy", label) | (grepl("fishing_mortality_msy", label) & is.na(year))) |>
      dplyr::pull(estimate) |>
      round(digits = 3)
    if (length(F.target > 1)) {
      F.target <- NA
    }
    return(F.target)
  }

  if (returned_kq == "F.limit") {
    if ("log_flimit" %in% unique(dat$label)) {
      return(
        dat |>
          dplyr::filter(label == "log_flimit", module_name == "estimated_params") |>
          dplyr::pull(estimate) |>
          exp() |>
          round(digits = 3)
      )
    } else {
      return(NA)
    }
  }

  if (returned_kq %in% c("F.terminal.min", "F.terminal.max", "F.terminal.year", "F.terminal.est")) {
    F.terminal.df <- filter_data(
      dat = dat,
      label_name = "^fishing_mortality$",
      geom = "line",
      group = NULL,
      facet = NULL,
      era = NULL,
      module = selected_module,
      scale_amount = 1,
      interactive = FALSE
    ) |>
      dplyr::filter(year == max(year, na.rm = T)) |>
      unique()

    F.terminal.year <- F.terminal.df |>
      dplyr::pull(year) |>
      unique()

    if (length(unique(F.terminal.df$fleet)) > 1) {
      F.terminal.est <- NA
      F.terminal.uncert <- NA
      F.terminal.min <- NA
      F.terminal.max <- NA
    } else {
      F.terminal.est <- F.terminal.df |>
        dplyr::pull(estimate) |>
        unique() |>
        as.numeric() |>
        round(digits = 3)
      F.terminal.uncert <- F.terminal.df |>
        dplyr::select(uncertainty) |>
        as.numeric()

      F.terminal.min <- round((F.terminal.est - F.terminal.uncert), digits = 3)
      F.terminal.max <- round((F.terminal.est + F.terminal.uncert), digits = 3)
      F.terminal.est <- round(F.terminal.est, digits = 3)
    }

    if (returned_kq == "F.terminal.min") {
      return(F.terminal.min)
    } else if (returned_kq == "F.terminal.max") {
      return(F.terminal.max)
    } else if (returned_kq == "F.terminal.est") {
      return(F.terminal.est)
    } else if (returned_kq == "F.terminal.year") {
      return(F.terminal.year)
    }
  }

  if (returned_kq %in% c("F.MSY.terminal", "F.MSY.terminal.min", "F.MSY.terminal.max")) {
    if (!"f_msy" %in% unique(dat$label)) {
      F.msy.est <- NA
      F.msy.terminal.min <- NA
      F.msy.terminal.max <- NA
    } else {
      F.msy.terminal.df <- dat |>
        dplyr::filter(label == "f_msy")

      F.msy.est <- F.msy.terminal.df |>
        dplyr::pull(estimate) |>
        as.numeric()

      F.msy.uncert <- F.msy.terminal.df |>
        dplyr::pull(uncertainty) |>
        as.numeric()

      F.msy.terminal.min <- round((F.msy.est - F.msy.uncert), digits = 3)
      F.msy.terminal.max <- round((F.msy.est + F.msy.uncert), digits = 3)
      F.msy.est <- round(F.msy.est, digits = 3)
    }
    if (returned_kq == "F.MSY.terminal") {
      return(F.msy.est)
    } else if (returned_kq == "F.MSY.terminal.min") {
      return(F.msy.terminal.min)
    } else if (returned_kq == "F.MSY.terminal.max") {
      return(F.msy.terminal.max)
    }
  }
  rm(selected_module)
}

#' Substitute key quantities' values into template
#'
#' @param df Data frame. Dataframe created by importing "key_quantity_template.csv" or
#' "key_quantities.csv", empty or partially-filled templates with key
#' quantity names and other associated information
#' @param ... Key quantity objects whose values will be added to the output
#' dataframe
#'
#' @returns Dataframe based on key quantities template that contains
#' newly-added values of key quantities indicated via ellipsis.
#' @details The returned dataframe is input for [fill_in_kqs()].
#' @seealso [export_kqs()], [insert_kqs()]
#'
#' @examples
#' \dontrun{
#' fill_in_kqs(
#'   df = data,
#'   F.min,
#'   F.max
#' )
#' }
fill_in_kqs <- function(df, ...) {
  arg_names <- sapply(substitute(list(...))[-1], deparse)
  arg_values <- list(...)

  lookup_df <- tibble::tibble(
    key_quantity = arg_names,
    value_new = purrr::map_chr(arg_values, as.character)
  )

  # TODO: Add message when certain values aren't overwritten (already present)
  df <- df |>
    dplyr::mutate(across(everything(), as.character)) |>
    dplyr::left_join(lookup_df, by = "key_quantity") |>
    dplyr::mutate(value = dplyr::if_else(
      (is.na(value) | value == "" & !is.na(value_new)),
      value_new,
      value
    )) |>
    dplyr::select(-value_new)
}

#' Export updated key quantities template
#'
#' @param ... Key quantities whose values should be added to the
#' exported "key_quantities.csv"
#'
#' @param dir String directory to write "key_quantities.csv" to.
#'
#' DEFAULT: `r paste(deparse(formals(export_kqs)[["dir"]]), collapse = " ")`
#'
#' @returns Exports a file based on key quantities template, with values
#' added next to the names of the key quantities specified as ellipsis
#' arguments. File is saved as "key_quantities.csv" to the specified directory.
#' @seealso [fill_in_kqs()], [insert_kqs()]
#'
#' @examples \dontrun{
#' export_kqs(
#'   F.min,
#'   F.max,
#' )
#'
#' export_kqs(
#'   F.min,
#'   F.max,
#'   dir = fs::path(getwd(), "plots")
#' )
#' }
export_kqs <- function(..., dir = getwd()) {
  # Open new or existing key quantities csv
  if (file.exists(fs::path(dir, "key_quantities.csv"))) {
    cli::cli_alert_info("Key quantities text file (key_quantities.csv) exists. Newly calculated key quantities will be added to it.", wrap = TRUE)
    kqs <- utils::read.csv(file.path(dir, "key_quantities.csv"))
  } else {
    if (!dir.exists(dir)) {
      dir.create(dir)
    }

    kqs <- utils::read.csv(
      system.file("resources", "key_quantity_template.csv", package = "stockplotr")
    )
  }

  # kqs (e.g., landings.end.year) are the ellipsis args
  kqs_filled <- fill_in_kqs(
    kqs,
    ...
  )

  utils::write.csv(
    x = kqs_filled,
    file = fs::path(dir, "key_quantities.csv"),
    row.names = FALSE
  )
}

#' Insert key quantities into the captions and alternative text file
#'
#' @param ... Key quantities whose values should be added to the
#' exported "captions_alt_text.csv"
#'
#' @param dir String directory to write "captions_alt_text.csv" to.
#'
#' DEFAULT: `r paste(deparse(formals(insert_kqs)[["dir"]]), collapse = " ")`
#'
#' @returns Exports a file ("captions_alt_text.csv") containing captions
#' and alternative text for figures and tables, with key quantities inserted
#' into the "captions_alt_text_template.csv" template's placeholders.
#' @seealso [fill_in_kqs()], [export_kqs()]
#'
#' @examples \dontrun{
#' insert_kqs(
#'   F.min,
#'   F.max
#' )
#' }
insert_kqs <- function(..., dir = getwd()) {
  if (file.exists(fs::path(dir, "captions_alt_text.csv"))) {
    cli::cli_alert_info("Captions/alternative text file (captions_alt_text.csv) exists. Newly calculated key quantities will be added to it.", wrap = TRUE)
    caps_alttext <- utils::read.csv(fs::path(dir, "captions_alt_text.csv"))
  } else {
    if (!dir.exists(dir)) {
      dir.create(dir)
    }

    caps_alttext <- utils::read.csv(
      system.file("resources", "captions_alt_text_template.csv", package = "stockplotr")
    )
  }

  create_patterns <- function(...) {
    # Capture the names from the ellipsis
    arg_names <- sapply(rlang::enexprs(...), as.character)

    # Get the actual values
    vals <- as.character(list(...))

    # 1. Escape literal dots (e.g., "B.min" -> "B\\.min")
    # This ensures the dot is treated as a period, not a "match-anything" wildcard.
    escaped_names <- stringr::str_replace_all(arg_names, "\\.", "\\\\.")

    # 2. Wrap in lookarounds to enforce "whole word" logic for dots/alphanumerics
    # 2. Refined Lookarounds:
    # (?<![a-zA-Z0-9.]) -> PRECEDER: Not a letter, digit, or dot.
    # (?!([a-zA-Z0-9])) -> FOLLOWER: Not a letter or digit.
    # We REMOVED the dot from the follower check so "caa.age.max." matches.
    patterns <- paste0("(?<![a-zA-Z0-9.])", escaped_names, "(?![a-zA-Z0-9])")

    # Combine into a named character vector
    stats::setNames(vals, patterns)
    # # Get the actual values
    # vals <- list(...)
    #
    # # Combine them into a named character vector
    # stats::setNames(as.character(vals), arg_names)
  }

  # insert new kqs into alt text/caps csv, where applicable
  patterns_replacements <- create_patterns(...) |>
    # If a value = NA, then make it "NA" to avoid errors
    tidyr::replace_na("NA")

  # replace values in caption column
  caps_alttext$caption <- stringr::str_replace_all(
    caps_alttext$caption,
    patterns_replacements
  )

  # replace values in alt text column
  caps_alttext$alt_text <- stringr::str_replace_all(
    caps_alttext$alt_text,
    patterns_replacements
  )

  # export df with updated captions and alt text to csv
  utils::write.csv(
    x = caps_alttext,
    file = fs::path(dir, "captions_alt_text.csv"),
    row.names = FALSE
  )

  # message explaining the extracted and inserted key quantities
  replaced_vals <- patterns_replacements |>
    as.data.frame() |>
    tibble::rownames_to_column() |>
    dplyr::rename(
      "name" = 1,
      "key_quantity" = 2
    ) |>
    # remove the added regex characters
    dplyr::mutate(
      name = stringr::str_remove_all(name, "^\\(\\?\\<!\\[a-zA-Z0-9\\.\\]\\)|\\(\\?\\!\\[a-zA-Z0-9\\]\\)$"),
      name = stringr::str_replace_all(name, "\\\\\\.", ".")
    )

  cli::cli_h3("The following key quantities were extracted and inserted into 'captions_alt_text.csv' and 'key_quantities.csv':")
  for (i in 1:dim(replaced_vals)[1]) {
    cli::cli_li(paste0(
      replaced_vals[i, 1],
      ": ",
      replaced_vals[i, 2]
    ))
  }
}


#' Create the rda package for a plot or table
#'
#' @param object Object. Table or plot object
#' @param topic_label String. Name of the object
#' @param fig_or_table String. Indicates whether the object is a "table" or "figure"
#'
#' Options: "figure" or "table"
#'
#' @param dat Data frame. Data which will fill in captions and
#' alternative text for the object
#' @param dir Path. Directory to where the rda will be saved
#'
#' Default: `r paste(deparse(formals(create_rda)[["dir"]]), collapse = " ")`
#'
#' @param ref_line String. Reference line value
#'
#' Default: `r paste(deparse(formals(create_rda)[["ref_line"]]), collapse = " ")`
#'
#' Options: Including, but not limited to: "msy", "target", "unfished"
#'
#' @param scale_amount Number. A number describing how much to scale down the quantities
#' shown on the y axis. For example, scale_amount = 100 would scale down a value
#' from 500,000 --> 5,000. This scale will be reflected in the y axis label.
#'
#' Default: `r paste(deparse(formals(create_rda)[["scale_amount"]]), collapse = " ")`
#'
#' @param table_df Data frame. The data frame that the table will be made into for purposes
#' of exporting a latex formatted table.
#'
#' @returns An rda package for a plot or table object. Requires an
#' object from the R environment such as a ggplot or flextable object.
#' @seealso [export_rda()], [extract_caps_alttext()]
#' @export
#'
#' @examples \dontrun{
#' create_rda(
#'   object = my_plot,
#'   topic_label = "my_plot",
#'   fig_or_table = "figure",
#'   dat = my_data,
#'   dir = "path/to/save"
#' )
#' }
create_rda <- function(
  object, # REQUIRED: table or plot object to export
  topic_label, # REQUIRED
  fig_or_table, # REQUIRED
  dat, # REQUIRED: only one dat file to base captions and alt text from
  dir = getwd(),
  ref_line = "msy",
  scale_amount = 1,
  table_df = NULL
) {
  # extract this plot's caption and alt text
  caps_alttext <- extract_caps_alttext(
    topic_label = topic_label,
    fig_or_table = fig_or_table,
    dir = dir
  )

  if (fig_or_table == "table") {
    latex_table <- create_latex_table(
      data = table_df,
      caption = caps_alttext[1],
      label = "landings_latex"
    )
  }

  export_rda(
    object = object,
    caps_alttext = caps_alttext,
    figures_tables_dir = dir,
    topic_label = topic_label,
    fig_or_table = fig_or_table,
    latex_table = latex_table
  )
}

#------------------------------------------------------------------------------

#' Extract captions and alternative texts
#'
#' Extract a figure or table's caption and alternative text for usage when
#' generating a figure or table. Typically used before stockplotr::export_rda().
#'
#' @param topic_label String. Figure or table label. These
#' labels are found in the "label" column of the "captions_alt_text.csv" file
#' and are used to link the figure or table with its caption/alt text.
#'
#' Default: `r paste(deparse(formals(extract_caps_alttext)[["topic_label"]]), collapse = " ")`
#'
#' @param fig_or_table String. Indicates whether the plot is a figure or table.
#'
#' Default: `r paste(deparse(formals(extract_caps_alttext)[["fig_or_table"]]), collapse = " ")`
#'
#' @param dir Path. The directory containing the "captions_alt_text.csv" file.
#'
#' Default: `r paste(deparse(formals(extract_caps_alttext)[["dir"]]), collapse = " ")`
#'
#' @returns A figure's caption and alternative text, in a list, or a table's caption.
#' @seealso [export_rda()], [create_rda()]
#' @export
#'
#' @examples
#' \dontrun{
#' extract_caps_alttext(
#'   topic_label = "biomass",
#'   fig_or_table = "figure",
#'   dir = here::here()
#' )
#'
#' extract_caps_alttext(
#'   topic_label = "biomass_abundance_catch",
#'   fig_or_table = "table",
#'   dir = getwd()
#' )
#' }
extract_caps_alttext <- function(topic_label = NULL,
                                 fig_or_table = NULL,
                                 dir = getwd()) {
  # import csv with captions and alt text
  captions_alttext_df <- utils::read.csv(
    fs::path(dir, "captions_alt_text.csv")
  )

  # extract plot or table's caption and alt text
  caption <- captions_alttext_df |>
    dplyr::filter(
      label == topic_label,
      type == fig_or_table
    ) |>
    dplyr::select(caption) |>
    as.character()

  if (fig_or_table == "figure") {
    alt_text <- captions_alttext_df |>
      dplyr::filter(
        label == topic_label,
        type == "figure"
      ) |>
      dplyr::select(alt_text) |>
      as.character()

    caps_alttext_list <- list(
      caption,
      alt_text
    )
  } else {
    caps_alttext_list <- list(caption)
  }

  return(caps_alttext_list)
}

#------------------------------------------------------------------------------

#' Export a figure or table to rda
#'
#' Export a figure/table, and its caption and alternative text, to an rda object.
#' Typically used after stockplotr::extract_caps_alttext().
#'
#' @param object Object. The final figure (ggplot) or table (flextable) object.
#'
#' Default: `r paste(deparse(formals(export_rda)[["object"]]), collapse = " ")`
#'
#' @param caps_alttext Data frame or list. The object containing a figure's caption and alternative
#' text, in a list, or a table's caption, likely generated with
#' stockplotr::extract_caps_alttext().
#'
#' Default: `r paste(deparse(formals(export_rda)[["caps_alttext"]]), collapse = " ")`
#'
#' @param figures_tables_dir Path. If the user has already created folders containing
#' figures and tables ("figures" and "tables"), figures_tables_dir represents
#' the location of these folders. Otherwise, these two folders will be created
#' automatically, then used to store the exported rda files.
#'
#' Default: `r paste(deparse(formals(export_rda)[["figures_tables_dir"]]), collapse = " ")`
#'
#' @param topic_label String. Figure or table label. These
#' labels are found in the "label" column of the "captions_alt_text.csv" file
#' and are used to link the figure or table with its caption/alt text.
#'
#' Default: `r paste(deparse(formals(export_rda)[["topic_label"]]), collapse = " ")`
#'
#' @param fig_or_table String. Indicates whether the plot is a figure or table.
#'
#' Default: `r paste(deparse(formals(export_rda)[["fig_or_table"]]), collapse = " ")`
#'
#' Options: "figure", "table"
#'
#' @param latex_table Table object. The object containing a LaTeX-based table.
#'
#' Default: `r paste(deparse(formals(export_rda)[["latex_table"]]), collapse = " ")`
#'
#' @returns An rda file with a figure's ggplot, caption, and alternative text, or
#' a table's gt-based table, caption, and LaTeX-based table.
#' @seealso [create_rda()], [extract_caps_alttext()]
#'
#' @export
#'
#' @examples
#' \dontrun{
#' export_rda(
#'   final = final_table_object,
#'   caps_alttext = caps_alttext_object,
#'   figures_tables_dir = here::here(),
#'   topic_label = "biomass_abundance_catch",
#'   fig_or_table = "table",
#'   latex_table = "latex_table"
#' )
#'
#' export_rda(
#'   final = final_figure_object,
#'   caps_alttext = another_caps_alttext_object,
#'   figures_tables_dir = "my_figures_tables_dir",
#'   topic_label = "landings",
#'   fig_or_table = "figure"
#' )
#' }
export_rda <- function(object = NULL,
                       caps_alttext = NULL,
                       figures_tables_dir = NULL,
                       topic_label = NULL,
                       fig_or_table = NULL,
                       latex_table = NULL) {
  # make rda for figures
  if (fig_or_table == "figure") {
    rda <- list(
      "figure" = object,
      "caption" = caps_alttext[[1]],
      "alt_text" = caps_alttext[[2]]
    )
    rda_loc <- "figures"

    # check if a figures folder already exists; if not, make one
    if (!dir.exists(fs::path(figures_tables_dir, rda_loc))) {
      dir.create(fs::path(figures_tables_dir, rda_loc))
      cli::cli_alert_success("New {rda_loc} folder created in {fs::path(figures_tables_dir)}.")
    }

    # make rda for tables
  } else if (fig_or_table == "table") {
    rda <- list(
      "table" = object,
      "caption" = caps_alttext[[1]],
      "latex_table" = latex_table
    )
    rda_loc <- "tables"
    # check if a tables folder already exists; if not, make one
    if (!dir.exists(fs::path(figures_tables_dir, rda_loc))) {
      dir.create(fs::path(figures_tables_dir, rda_loc))
      cli::cli_alert_success("New {rda_loc} folder created in {fs::path(figures_tables_dir)}.")
    }
  }
  output_file_name <- paste0(topic_label, "_", fig_or_table, ".rda")

  # check if rda is already present. If so, check it should be overwritten
  if (file.exists(fs::path(
    figures_tables_dir,
    rda_loc,
    output_file_name
  ))) {
    question1 <- readline(
      paste0(
        "The ",
        output_file_name,
        " already exists within ",
        fs::path(figures_tables_dir, rda_loc),
        ". Would you like to overwrite this file? (Y/N)"
      )
    )

    if (regexpr(question1, "y", ignore.case = TRUE) == 1) {
      # export rda
      save(rda,
        file = fs::path(
          figures_tables_dir,
          rda_loc,
          output_file_name
        )
      )
      cli::cli_alert_success("{output_file_name} was regenerated and overwrote the previous version.",
        wrap = TRUE
      )
    } else {
      cli::cli_alert_warning("{output_file_name} was not regenerated.")
    }
  } else {
    cli::cli_alert_info("{output_file_name} will be newly created.")

    # export rda
    save(rda,
      file = fs::path(
        figures_tables_dir,
        rda_loc,
        output_file_name
      )
    )

    cli::cli_alert_success("{output_file_name} was exported.")
  }
  
  lifecycle::deprecate_warn(
    when = "0.17.0",
    what = I("Automatic captions_alt_text.csv export"),
    details = "Exporting the captions_alt_text.csv file is deprecated because `asar` now reads captions and alt text directly from .rda files (following Quarto v1.9 and the deprecation of `asar::add_alttext()`). This csv duplicates data already stored in the .rda files and will be removed in a future release."
  )
}


# values within dat$year that are excluded from multiple plotting datasets
year_exclusions <- c("S/Rcurve", "Init", "Virg")
