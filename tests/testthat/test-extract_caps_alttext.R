test_that("extract_caps_alttext works for figures", {
  topic_label <- "biomass"
  fig_or_table <- "figure"
  multimodel <- FALSE
  B.min <- 100
  B.max <- 200

  # add KQs to caps/alt text csv
  insert_kqs(B.min, B.max)

 # extract this plot's caption and alt text
  captions_alttext_df <- utils::read.csv(
    fs::path(getwd(), "captions_alt_text.csv")
  )

  # extract plot or table's caption and alt text
  caption <- captions_alttext_df |>
    dplyr::filter(
      label == topic_label,
      type == fig_or_table
    ) |>
    dplyr::select(caption) |>
    as.character()

    alt_text <- captions_alttext_df |>
      dplyr::filter(
        label == topic_label,
        type == "figure"
      ) |>
      dplyr::pull(ifelse(multimodel,
        alt_text_multimodel,
        alt_text)) |>
      as.character()

    caps_alttext <- list(caption, alt_text)


  # expect that the caps_alttext is a list with two objects (caption, alt text)
  expect_true(length(caps_alttext) == 2)

  # expect the first 4 words of the caption
  expect_true("Biomass (B) time series." == stringr::word(caps_alttext[[1]], 1, 4))

  # expect the first 3 words of the alt text
  expect_true("Line graph showing" == stringr::word(caps_alttext[[2]], 1, 3))

  # erase temporary testing files
  file.remove(fs::path(getwd(), "captions_alt_text.csv"))
})

test_that("extract_caps_alttext works for tables", {
  topic_label <- "biomass_abundance_catch"
  fig_or_table <- "table"

  biomass_abundance_catch.biomass.units <- "mt"
  biomass_abundance_catch.abundance.units <- "hundreds of fish"
  biomass_abundance_catch.catch.units <- "kg"

  # add KQs to caps/alt text csv
  insert_kqs(
    biomass_abundance_catch.biomass.units,
    biomass_abundance_catch.abundance.units,
    biomass_abundance_catch.catch.units
  )

 # extract this plot's caption and alt text
  captions_alttext_df <- utils::read.csv(
    fs::path(getwd(), "captions_alt_text.csv")
  )

  # extract plot or table's caption and alt text
  caption <- captions_alttext_df |>
    dplyr::filter(
      label == topic_label,
      type == fig_or_table
    ) |>
    dplyr::select(caption) |>
    as.character()

    caps_alttext <- list(caption)

  # expect that the caps_alttext is a list with one object (caption)
  expect_true(length(caps_alttext) == 1)

  # expect the first 4 words of the caption
  expect_true("Historical biomass (mt), abundance" == stringr::word(caps_alttext, 1, 4))

  # erase temporary testing files
  file.remove(fs::path(getwd(), "captions_alt_text.csv"))
})
