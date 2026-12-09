# AFSC Tier Table
table_afsc_tier <- function() {
  ..stockplotr_selection_scope.. <- TRUE
  on.exit(clear_plot_selections(), add = TRUE)

  # REMINDERS: add in code that
  # -adds make_rda and tables_dir as arguments
  # -defines topic_label, fig_or_table; and
  # -makes an rda if make_rda = TRUE
  # (see table_index.R for reference)
  # for the rda-related fxns to work, the final table has to be called tab

  # identify output
  fig_or_table <- "table"

  # run write_captions.R if its output doesn't exist
  # if (!file.exists(
  #   fs::path(getwd(), "captions_alt_text.csv")
  # )
  # ) {
  #   stockplotr::write_captions(
  #     dat = dat,
  #     dir = tables_dir,
  #     year = NULL
  #   )
  # }
  level <- c(
    "Level 1: Normal",
    "Level 2: Substantially Increased Concerns",
    "Level 3: Major Concern",
    "Level 4: Extreme COncern"
  )
  ass_considerations <- c(
    "Typical to moderately increased uncertainty/minor unresolved issues in assessment.",
    "Substantially increased assessment uncertainty/ unresolved issues.",
    "Major problems with the stock assessment; very poor fits to data; high level of uncertainty; strong retrospective bias.",
    "Severe problems with the stock assessment; severe retrospective bias. Assessment considered unreliable."
  )
  popdy_considerations <- c(
    "Stock trends are typical for the stock; recent recruitment is within normal range.",
    "Stock trends are unusual; abundance increasing or decreasing faster than has been seen recently, or recruitment pattern is atypical.",
    "Stock trends are highly unusual; very rapid changes in stock abundance, or highly atypical recruitment patterns.",
    "Stock trends are unprecedented; More rapid changes in stock abundance than have ever been seen previously, or a very long stretch o poor recruitment compared to previous patterns."
  )
  eco_considerations <- c(
    "No apparent environmental/ecosystem concerns",
    "Some indicators showing adverse signals relevant to the stock but the pattern is not consistent across all indicators.",
    "Multiple indicators showing consistent adverse signals a) across the same trophic level as the stock, and/or b) up or down trophic levels (i.e., predators and prey of the stock)",
    "Extreme anomalies in multiple ecosystem indicators that are highly likely to impact the stock; Potential for cascading effects on other ecosystem components"
  )
  fish_performance <- c(
    "No apparent fishery/resourceuse performance and/or behavior concerns",
    "Some indicators showing adverse signals but the pattern is not consistent across all indicators",
    "Multiple indicators showing consistent adverse signals a) across different sectors, and/or b) different gear types",
    "Extreme anomaliesin multiple performance indicators that are highly likely to impact the stock"
  )
  tier_df <- data.frame(level, ass_considerations, popdy_considerations, eco_considerations, fish_performance)
  flextable::flextable(tier_df) |>
    flextable::set_header_labels(
      level = "",
      ass_considerations = "Assessment-related considerations",
      popdy_considerations = "Population dynamics considerations",
      eco_considerations = "Environmental/ecosystems considerations",
      fish_performance = "Fishery Performance"
    ) |>
    flextable::italic(part = "header") |>
    flextable::bold(part = "header") |>
    flextable::hline(i = c(1, 2, 3))
}
