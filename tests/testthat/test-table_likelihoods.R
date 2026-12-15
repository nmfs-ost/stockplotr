packaged_likelihood_cases <- function() {
  list(
    ss3_simple = stockplotr::ss3_simple,
    cod = stockplotr::cod,
    vermilion_snapper = stockplotr::vermilion_snapper
  )
}

likelihood_source_for_table <- function(dat) {
  bam_throw_away <- c(
    "w\\.", "^w_", "*_weight", "lk_total", "lk_unwgt_data", "gradient_max"
  )

  if ("likelihoods" %notin% unique(dat$module_name)) {
    dat <- dat |>
      dplyr::mutate(
        module_name = dplyr::case_when(
          !is.na(likelihood) ~ "likelihood",
          TRUE ~ module_name
        )
      )
  }

  dat |>
    dplyr::filter(
      grepl("like", module_name),
      !grepl("laplace_obj_fun", label),
      !grepl(paste(bam_throw_away, collapse = "|"), label)
    )
}

table_likelihood_data <- function(tbl) {
  as.data.frame(tbl[["_data"]])
}

normalized_likelihood_source <- function(dat) {
  likelihood_source_for_table(dat) |>
    dplyr::mutate(
      label = tolower(gsub(" ", "_", label)),
      fleet = dplyr::coalesce(fleet, "Other Components")
    )
}

test_that("table_likelihoods creates fleet-aggregated tables for packaged models", {
  for (nm in names(packaged_likelihood_cases())) {
    dat <- packaged_likelihood_cases()[[nm]]
    tbl <- table_likelihoods(
      dat,
      interactive = FALSE
    )
    table_data <- table_likelihood_data(tbl)
    source <- likelihood_source_for_table(dat)

    expect_s3_class(tbl, "gt_tbl")
    expect_equal(table_data$label[1], "Total")
    expect_true(all(is.na(table_data$fleet)))
    expect_gt(nrow(table_data), 1)

    model_total <- table_data$likelihood[table_data$label == "Total"]
    expected_total <- round(sum(source$likelihood, na.rm = TRUE), 2)
    expect_equal(model_total, expected_total, tolerance = 0.011)

    expected_components <- normalized_likelihood_source(dat) |>
      dplyr::group_by(label) |>
      dplyr::summarise(likelihood = round(sum(likelihood, na.rm = TRUE), 2), .groups = "drop") |>
      dplyr::mutate(
        label = stringr::str_to_sentence(label),
        fleet = NA_character_
      ) |>
      dplyr::arrange(label)
    actual_components <- table_data[
      table_data$label != "Total",
      c("label", "fleet", "likelihood"),
      drop = FALSE
    ] |>
      dplyr::arrange(label)

    expect_equal(
      actual_components$label,
      expected_components$label
    )
    expect_equal(
      actual_components$likelihood,
      expected_components$likelihood,
      tolerance = 0.011
    )
  }
})

test_that("table_likelihoods creates fleet-specific component tables", {
  for (nm in names(packaged_likelihood_cases())) {
    dat <- packaged_likelihood_cases()[[nm]]
    tbl <- table_likelihoods(
      dat,
      group = "fleet",
      interactive = FALSE
    )
    table_data <- table_likelihood_data(tbl)

    expect_s3_class(tbl, "gt_tbl")
    expect_equal(table_data$label[1], "Total")
    expect_true(is.na(table_data$fleet[1]))

    component_data <- table_data[table_data$label != "Total", , drop = FALSE]
    component_fleets <- unique(as.character(component_data$fleet))
    component_fleets <- component_fleets[!is.na(component_fleets)]
    expect_gt(length(component_fleets), 0)

    source_fleets <- unique(as.character(dat$fleet[
      grepl("like", dat$module_name)
    ]))
    source_fleets <- source_fleets[!is.na(source_fleets)]
    if (length(source_fleets) > 0) {
      expect_true(all(source_fleets %in% component_fleets))
    }

    expected_components <- normalized_likelihood_source(dat) |>
      dplyr::group_by(label, fleet) |>
      dplyr::summarise(likelihood = round(sum(likelihood, na.rm = TRUE), 2), .groups = "drop") |>
      dplyr::mutate(label = stringr::str_to_sentence(label)) |>
      dplyr::arrange(fleet, label)
    actual_components <- component_data |>
      dplyr::mutate(fleet = as.character(fleet)) |>
      dplyr::arrange(fleet, label)

    expect_equal(
      as.data.frame(actual_components[, c("fleet", "label"), drop = FALSE]),
      as.data.frame(expected_components[, c("fleet", "label"), drop = FALSE])
    )
    expect_equal(
      actual_components$likelihood,
      expected_components$likelihood,
      tolerance = 0.011
    )
  }
})

test_that("table_likelihoods summarizes fleet totals by packaged model", {
  for (nm in names(packaged_likelihood_cases())) {
    dat <- packaged_likelihood_cases()[[nm]]
    tbl <- table_likelihoods(
      dat,
      group = "fleet",
      summarise_fleets = TRUE,
      interactive = FALSE
    )
    table_data <- table_likelihood_data(tbl)
    source <- likelihood_source_for_table(dat)

    expect_s3_class(tbl, "gt_tbl")
    fleet_totals <- table_data[
      table_data$label == "Total" & !is.na(table_data$fleet),
      ,
      drop = FALSE
    ]
    expect_gt(nrow(fleet_totals), 0)

    model_grand_total <- table_data[
      table_data$label == "Total" & is.na(table_data$fleet),
      "likelihood",
      drop = TRUE
    ]
    expect_equal(
      model_grand_total,
      round(sum(source$likelihood, na.rm = TRUE), 2),
      tolerance = 0.011
    )

    source$fleet <- dplyr::coalesce(source$fleet, "Other Components")
    expected_fleet_totals <- source |>
      dplyr::group_by(fleet) |>
      dplyr::summarise(
        likelihood = round(sum(likelihood, na.rm = TRUE), 2),
        .groups = "drop"
      )

    for (i in seq_len(nrow(expected_fleet_totals))) {
      actual <- fleet_totals$likelihood[
        fleet_totals$fleet == expected_fleet_totals$fleet[i]
      ]
      expect_length(actual, 1)
      expect_equal(
        actual,
        expected_fleet_totals$likelihood[i],
        tolerance = 0.011
      )
    }
  }
})
