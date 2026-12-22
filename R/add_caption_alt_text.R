#' Add caption and alt text to the captions_alt_text.csv file
#'
#' Adds a new row to an existing captions_alt_text.csv file with a label, type,
#' caption, and alt_text for a figure or table not present in stockplotr.
#'
#' @inheritParams create_rda
#'
#' @param topic_label String. Figure/table label. For automated matching in
#' asar-based report, it must match the label in your plot's chunk options, MINUS
#' the "fig-" or "tab-". For example, the label "custom_table1" would match up
#' properly with the "tbl-custom_table1" code chunk label.
#'
#' @param caption String. Figure/table caption.
#'
#' @param alt_text String. Figure alternative text. Unnecessary for text-based tables.
#'
#' Default: `r paste(deparse(formals(add_caption_alt_text)[["alt_text"]]), collapse = " ")`
#'
#' @param dir Path. Path to the existing captions_alt_text.csv file that will be
#' updated with the new caption and alt text.
#'
#' Default: `r paste(deparse(formals(add_caption_alt_text)[["dir"]]), collapse = " ")`
#'
#' @export
#' 
#' @details
#' `r lifecycle::badge("deprecated")` Automatic export of `captions_alt_text.csv`
#' is being deprecated and will be removed in a future release. Add captions and alt text
#' directly to your `asar` figures and tables docs' code chunks instead. Inspect
#' captions and alt text in .rda files with `stockplotr::gather_rda_text()`.
#' 
#'
#' @examples \dontrun{
#' add_caption_alt_text(
#'   topic_label = "my_topic",
#'   fig_or_table = "figure",
#'   caption = "My example figure caption.",
#'   alt_text = "My example figure alt text.",
#'   dir = file.path(getwd(), "captions_alt_text.csv")
#' )
#' }
add_caption_alt_text <- function(topic_label,
                                 fig_or_table,
                                 caption,
                                 alt_text = "",
                                 dir = file.path(getwd(), "captions_alt_text.csv")) {
  
  lifecycle::deprecate_warn(
    when = "0.17.0",
    what = I("Automatic captions_alt_text.csv export"),
    details = "Exporting the captions_alt_text.csv file is deprecated because `asar` now reads captions and alt text directly from .rda files (following Quarto v1.9 and the deprecation of `asar::add_alttext()`). This csv duplicates data already stored in the .rda files and will be removed in a future release. Add captions and alt text directly to your `asar` figures and tables docs' code chunks instead. Inspect captions and alt text in .rda files with `stockplotr::gather_rda_text()`."
  )
  
  captions_alt_text <- utils::read.csv(dir)

  if (fig_or_table == tolower("figure") & alt_text == "") {
    cli::cli_alert_warning("No alt text provided for figure {topic_label}.")
    cli::cli_alert_warning("Figure alt text is necessary to pass asar report accessibility checks.")
    cli::cli_alert_info("Learn how to write descriptive alt text with the asar 'Increasing Report Accessibility' vignette: {.url https://nmfs-ost.github.io/asar/articles/accessibility_guide.html#alternative-text}.")
  }

  new_row <- data.frame(
    label = topic_label,
    type = fig_or_table,
    caption = caption,
    alt_text = alt_text
  )

  captions_alt_text <- rbind(captions_alt_text, new_row)

  utils::write.csv(
    captions_alt_text,
    file = dir,
    row.names = FALSE
  )
}
