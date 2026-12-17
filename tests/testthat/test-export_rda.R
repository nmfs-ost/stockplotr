test_that("export_rda works for figures", {
  topic_label <- "biomass"
  fig_or_table <- "figure"
  multimodel <- FALSE

  B.min <- 100
  B.max <- 200

  custom_dir <- fs::path(getwd(), "tests-export_rda")

  # add KQs to caps/alt text csv
  insert_kqs(B.min, B.max, dir = custom_dir)

  # extract this plot's caption and alt text
  captions_alttext_df <- utils::read.csv(
    fs::path(custom_dir, "captions_alt_text.csv")
  )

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

  # make a simple plot
  # library(ggplot2)
  final <- ggplot2::ggplot(Orange, ggplot2::aes(circumference, age)) +
    ggplot2::geom_point()

  # export rda
  export_rda(
    object = final,
    caps_alttext = caps_alttext,
    figures_tables_dir = custom_dir,
    topic_label = topic_label,
    fig_or_table = fig_or_table
  )

  # expect that both figures dir and the biomass_figure.rda file exist
  expect_true(dir.exists(fs::path(custom_dir, "figures")))
  expect_true(file.exists(fs::path(
    custom_dir, "figures", "biomass_figure.rda"
  )))

  # erase temporary testing files
  file.remove(fs::path(custom_dir, "captions_alt_text.csv"))
  # file.remove(fs::path(getwd(), "key_quantities.csv")) # file is not made in this test
  unlink(fs::path(custom_dir, "figures"), recursive = T)
})

test_that("export_rda works for tables", {
  topic_label <- "biomass_abundance_catch"
  fig_or_table <- "table"
  multimodel <- FALSE

  B.min <- 100
  B.max <- 200

  custom_dir <- fs::path(getwd(), "tests-export_rda")

  # add KQs to caps/alt text csv
  insert_kqs(B.min, B.max, dir = custom_dir)

   # extract this plot's caption and alt text
  captions_alttext_df <- utils::read.csv(
    fs::path(custom_dir, "captions_alt_text.csv")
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

  # make a simple table
  final <- flextable::flextable(data = data.frame(
    x = c(1, 2, 3),
    y = c(4, 5, 6)
  ))

  # export rda
  export_rda(
    object = final,
    caps_alttext = caps_alttext,
    figures_tables_dir = custom_dir,
    topic_label = topic_label,
    fig_or_table = fig_or_table
  )

  # expect that both tables dir and the biomass_abundance_catch_table.rda file exist
  expect_true(dir.exists(fs::path(custom_dir, "tables")))
  expect_true(file.exists(fs::path(custom_dir, "tables", "biomass_abundance_catch_table.rda")))

  # erase temporary testing files
  file.remove(fs::path(custom_dir, "captions_alt_text.csv"))
  # file.remove(fs::path(getwd(), "key_quantities.csv")) # file is not made in this test ?
  unlink(fs::path(custom_dir, "tables"), recursive = T)
})


test_that("export_rda to custom directory location", {
  topic_label <- "biomass"
  fig_or_table <- "figure"
  multimodel <- FALSE

  B.min <- 100
  B.max <- 200

  custom_dir <- fs::path(getwd(), "tests-export_rda")

  # add KQs to caps/alt text csv
  insert_kqs(B.min, B.max, dir = custom_dir)

  # extract this plot's caption and alt text
  captions_alttext_df <- utils::read.csv(
    fs::path(custom_dir, "captions_alt_text.csv")
  )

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

  # make a simple plot
  # library(ggplot2)
  final <- ggplot2::ggplot(Orange, ggplot2::aes(circumference, age)) +
    ggplot2::geom_point()

  # export rda
  export_rda(
    object = final,
    caps_alttext = caps_alttext,
    figures_tables_dir = custom_dir,
    topic_label = topic_label,
    fig_or_table = fig_or_table
  )

  # expect that both figures dir and the biomass_figure.rda file exist
  expect_true(dir.exists(fs::path(custom_dir, "figures")))
  expect_true(file.exists(fs::path(
    custom_dir, "figures", "biomass_figure.rda"
  )))

  # erase temporary testing files
  file.remove(fs::path(custom_dir, "captions_alt_text.csv"))
  # file.remove(fs::path(getwd(), "key_quantities.csv")) # file is not made in this test
  unlink(fs::path(custom_dir, "figures"), recursive = T)
})
