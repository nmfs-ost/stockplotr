#' Gather captions and alternative text from `stockplotr` figure and table rda files
#'
#' @inheritParams extract_sis_data
#'
#' @return A csv with existing rda plot names, captions, and alternative text exported to the `figures_tables_dir`.
#'
#' @examples
#' \dontrun{
#' save_all_plots(example_data)
#' 
#' gather_rda_text(
#'   figures_tables_dir = getwd()
#' )
#' }
gather_rda_text <- function(
    figures_tables_dir = getwd()
    ){
  
  figures_rda_files <- list.files(
    file.path(figures_tables_dir, "figures"),
    pattern = "\\.rda$", 
    recursive = TRUE,
    full.names = TRUE)
  
  tables_rda_files <- list.files(
    file.path(figures_tables_dir, "tables"),
    pattern = "\\.rda$",
    recursive = TRUE,
    full.names = TRUE)
  
  rda_files <- c(figures_rda_files, tables_rda_files)
  
  captions_alttext_df <- data.frame(
    file = character(),
    caption = character(),
    alt_text = character(),
    stringsAsFactors = FALSE
  )
  
  # Loop through each .rda file
  for (file in 1:length(rda_files)) {
    load(rda_files[file])
    plot_name <- gsub(".rda", "", basename(rda_files[file]))
    ifelse(length(rda$caption) > 0, caption <- rda$caption, caption <- NA)
    ifelse(length(rda$alt_text) > 0 && rda_files[file] %in% figures_rda_files, alt_text <- rda$alt_text, alt_text <- NA)

    row <- data.frame(
      file = plot_name,
      caption = caption,
      alt_text = alt_text,
      stringsAsFactors = FALSE
    )

    captions_alttext_df <- rbind(captions_alttext_df, row)
    cli::cli_alert_success("Processed {plot_name}")
  }
  
    utils::write.csv(captions_alttext_df, 
            file.path(figures_tables_dir,
                      "all_captions_alttext.csv"),
            row.names = FALSE)
  
}
