test_that("plot_selectivity generates plots without errors", {
  # expect error-free plot with minimal arguments
  expect_no_error(
    plot_selectivity(
      stockplotr::example_data,
      interactive = FALSE
    )
  )

  # expect error-free plot with many arguments
  expect_no_error(
    plot_selectivity(
      stockplotr::example_data |>
        dplyr::filter(year == 2020),
      group = NULL,
      facet = NULL,
      interactive = FALSE,
      module = "AGE_SELEX",
      make_rda = FALSE,
      figures_dir = getwd()
    )
  )

  expect_no_error(
    plot_selectivity(
      stockplotr::example_data |>
        dplyr::filter(year == 2008),
      unit_label = "mm",
      group = NULL,
      facet = NULL,
      interactive = FALSE,
      module = "LEN_SELEX",
      make_rda = FALSE,
      figures_dir = getwd()
    )
  )

  # expect ggplot object is returned
  expect_s3_class(
    plot_selectivity(
      stockplotr::example_data,
      interactive = FALSE
    ),
    "gg"
  )
})

test_that("selectivity blocks compare complete curves within each model and fleet", {
  dat <- tidyr::expand_grid(
    year = 2000:2004,
    age = 0:2,
    fleet = c("A", "B"),
    model = c("first", "second")
  ) |>
    dplyr::mutate(
      label = "selectivity_age",
      module_name = "AGE_SELEX",
      unit = "years",
      uncertainty = NA_real_,
      uncertainty_label = NA_character_,
      estimate = dplyr::if_else(
        year == 2002 & age == 1 & fleet == "A" & model == "first",
        0.5 + 1e-12,
        age / 2
      )
    ) |>
    dplyr::arrange(dplyr::desc(age), dplyr::desc(year))

  plot <- plot_selectivity(
    dat,
    facet = "fleet",
    model = c("first", "second"),
    interactive = FALSE
  )
  curves <- plot$layers[[2]]$data
  changed <- curves |>
    dplyr::filter(model == "first", fleet == "A")

  expect_equal(unique(changed$block), c("2000-2001", "2002", "2003-2004"))
  expect_equal(
    changed |> dplyr::distinct(year, block),
    tibble::tibble(
      year = c(2000, 2002, 2003),
      block = c("2000-2001", "2002", "2003-2004")
    )
  )
  expect_equal(nrow(changed), 9L)
  expect_equal(changed$group_var, changed$block)
  unchanged <- curves |>
    dplyr::filter(model != "first" | fleet != "A")
  expect_equal(unique(unchanged$block), "2000-2004")
  expect_equal(nrow(unchanged), 9L)
  expect_setequal(unchanged$year, 2000)
  columns <- c("model", "fleet", "year", "age", "estimate")
  expect_equal(
    curves |>
      dplyr::select(dplyr::all_of(columns)) |>
      dplyr::arrange(model, fleet, year, age),
    dat |>
      dplyr::filter(year == 2000 | (model == "first" & fleet == "A" & year %in% c(2002, 2003))) |>
      dplyr::select(dplyr::all_of(columns)) |>
      dplyr::arrange(model, fleet, year, age)
  )
  expect_no_error(ggplot2::ggplot_build(plot))
})

test_that("length blocks split at changed bin coverage and intervening curves", {
  dat <- tidyr::expand_grid(
    year = c(2000:2002, 2004:2006),
    length_bins = c(10, 20, 30)
  ) |>
    dplyr::filter(!(year == 2002 & length_bins == 30)) |>
    dplyr::mutate(
      model = "first",
      label = "selectivity_length",
      module_name = "LEN_SELEX",
      unit = "cm",
      uncertainty = NA_real_,
      uncertainty_label = NA_character_,
      estimate = dplyr::case_when(
        length_bins == 10 ~ NA_real_,
        year == 2006 & length_bins == 20 ~ 1,
        year == 2006 & length_bins == 30 ~ 0.5,
        TRUE ~ length_bins / 20 - 0.5
      )
    ) |>
    dplyr::arrange(dplyr::desc(length_bins), dplyr::desc(year))

  plot <- plot_selectivity(dat, interactive = FALSE)
  curves <- plot$layers[[2]]$data

  expect_equal(
    unique(curves$block),
    c("2000-2001", "2002", "2004-2005", "2006")
  )
  expect_equal(as.integer(table(curves$block)), c(3L, 2L, 3L, 3L))
  expect_equal(
    curves |> dplyr::distinct(year, block),
    tibble::tibble(
      year = c(2000, 2002, 2004, 2006),
      block = c("2000-2001", "2002", "2004-2005", "2006")
    )
  )
  expect_equal(
    curves$estimate[curves$block == "2006"],
    c(NA_real_, 1, 0.5)
  )
  expect_equal(as.character(plot$labels$x), "Length (cm)")

  heatmap <- plot_selectivity(dat, geom = "heatmap", interactive = FALSE)
  expect_equal(
    heatmap$layers[[1]]$data |>
      dplyr::filter(year %in% curves$year) |>
      dplyr::select(year, length_bins, estimate, block),
    curves |> dplyr::select(year, length_bins, estimate, block)
  )
  built_heatmap <- ggplot2::ggplot_build(heatmap)
  expect_setequal(built_heatmap$data[[1]]$y, c(10, 20, 30))
  expect_length(heatmap$layers, 1L)
  expect_equal(as.character(heatmap$labels$y), "Length (cm)")
  expect_no_error(ggplot2::ggplotGrob(heatmap))
})

test_that("selectivity metadata detection preserves multiple indexing facets", {
  dat <- tidyr::expand_grid(
    year = c(2000, 2001, NA_real_),
    fleet = c("A", "B"),
    sex = c("female", "male"),
    area = 1:2
  ) |>
    dplyr::mutate(
      age = "1",
      length_bins = NA_character_,
      model = "first",
      label = "selectivity_age",
      module_name = "AGE_SELEX",
      unit = "years",
      uncertainty = NA_real_,
      uncertainty_label = NA_character_,
      estimate = 1,
      block = NA_character_,
      initial = year
    )

  plot <- plot_selectivity(
    dat,
    group = "fleet",
    facet = c("sex", "area"),
    interactive = FALSE
  )
  curves <- plot$layers[[2]]$data
  layout <- ggplot2::ggplot_build(plot)$layout$layout

  expect_equal(unique(curves$block), "2000-2001")
  expect_equal(nrow(curves), 8L)
  expect_setequal(curves$year, 2000)
  expect_equal(curves$group_var, curves$sex)
  expect_setequal(names(plot$facet$params$facets), c("fleet", "sex", "area"))
  expect_equal(nrow(layout), 8L)
})

test_that("matching curves across missing years share a block", {
  dat <- tidyr::expand_grid(
    year = c(2000, 2002),
    age = 0:1,
    fleet = c("A", "B")
  ) |>
    dplyr::mutate(
      model = "first",
      label = "selectivity_age",
      module_name = "AGE_SELEX",
      uncertainty = NA_real_,
      uncertainty_label = NA_character_,
      estimate = 1
    )

  plot <- plot_selectivity(dat, interactive = FALSE)
  curves <- plot$layers[[2]]$data
  layout <- ggplot2::ggplot_build(plot)$layout$layout

  expect_equal(unique(curves$block), "2000, 2002")
  expect_equal(nrow(curves), 4L)
  expect_setequal(curves$year, 2000)
  expect_setequal(layout$fleet, c("A", "B"))
})

test_that("available-year runs do not merge across a different observed curve", {
  dat <- tidyr::expand_grid(year = c(2000, 2002, 2004, 2005), age = 0:1) |>
    dplyr::mutate(
      model = "first",
      label = "selectivity_age",
      module_name = "AGE_SELEX",
      uncertainty = NA_real_,
      uncertainty_label = NA_character_,
      estimate = dplyr::if_else(year == 2004 & age == 1, 0.75, age / 2)
    )
  line <- plot_selectivity(dat, interactive = FALSE)
  curves <- line$layers[[2]]$data
  expect_equal(
    curves |> dplyr::distinct(year, block),
    tibble::tibble(year = c(2000, 2004, 2005), block = c("2000, 2002", "2004", "2005"))
  )

  heatmap <- plot_selectivity(dat, geom = "heatmap", interactive = FALSE)
  heatmap_data <- heatmap$layers[[1]]$data
  expect_equal(nrow(heatmap_data), nrow(dat))
  expect_equal(unique(heatmap_data$block[heatmap_data$year == 2002]), "2000, 2002")
})

test_that("example fleets combine identical initial and later curves", {
  plot <- plot_selectivity(stockplotr::example_data, module = "AGE_SELEX", interactive = FALSE)
  curves <- plot$layers[[2]]$data |>
    dplyr::filter(fleet %in% c("3", "4"))

  expect_equal(
    curves |> dplyr::distinct(fleet, year, block) |> dplyr::arrange(fleet),
    tibble::tibble(
      fleet = c("3", "4"),
      year = c(1873, 1873),
      block = c("1873, 1876-2034", "1873, 1876-2034")
    )
  )
  expect_equal(as.integer(table(curves$fleet)), c(82L, 82L))
  expect_no_error(ggplot2::ggplot_build(plot))
})

test_that("a single selectivity block supports no detected grouping", {
  dat <- tibble::tibble(
    year = 2000:2001,
    age = 1,
    model = "first",
    label = "selectivity_age",
    module_name = "AGE_SELEX",
    uncertainty = NA_real_,
    uncertainty_label = NA_character_,
    estimate = 1
  )

  plot <- plot_selectivity(dat, interactive = FALSE)
  curves <- plot$layers[[2]]$data

  expect_equal(curves$year, 2000)
  expect_equal(curves$block, "2000-2001")
  expect_equal(curves$group_var, "1")
  expect_no_error(ggplot2::ggplot_build(plot))
})

test_that("equivalent consecutive curves collapse across supplied blocks", {
  dat <- tidyr::expand_grid(year = 2000:2003, age = 0:1) |>
    dplyr::mutate(
      model = "first",
      label = "selectivity_age",
      module_name = "AGE_SELEX",
      uncertainty = NA_real_,
      uncertainty_label = NA_character_,
      estimate = age / 2,
      block = dplyr::if_else(year <= 2001, "early", "late")
    )

  plot <- plot_selectivity(dat, interactive = FALSE)
  curves <- plot$layers[[2]]$data
  expect_equal(curves$year, c(2000, 2000))
  expect_equal(curves$block, c("2000-2003", "2000-2003"))
  expect_equal(curves$estimate, c(0, 0.5))
  expect_equal(curves$group_var, curves$block)
  expect_no_error(ggplot2::ggplot_build(plot))
})

test_that("supplied blocks collapse only complete consecutive matching curves", {
  dat <- tidyr::expand_grid(
    year = c(2000:2002, 2004:2005),
    age = 0:2,
    fleet = c("A", "B"),
    model = c("first", "second")
  ) |>
    dplyr::filter(!(fleet == "B" & year == 2005 & age == 2)) |>
    dplyr::mutate(
      label = "selectivity_age",
      module_name = "AGE_SELEX",
      unit = "years",
      uncertainty = dplyr::if_else(year == 2001, 0.5, 0.1),
      uncertainty_label = "se",
      estimate = dplyr::if_else(year == 2002 & age == 1, 0.75, age / 2),
      block = paste0("b", year)
    )

  plot <- plot_selectivity(dat, facet = "fleet", interactive = FALSE)
  curves <- plot$layers[[2]]$data
  first_a <- dplyr::filter(curves, model == "first", fleet == "A")
  first_b <- dplyr::filter(curves, model == "first", fleet == "B")
  expect_equal(
    first_a |> dplyr::distinct(year, block),
    tibble::tibble(year = c(2000, 2002, 2004), block = c("2000-2001", "b2002", "2004-2005"))
  )
  expect_equal(
    first_b |> dplyr::distinct(year, block),
    tibble::tibble(year = c(2000, 2002, 2004, 2005), block = c("2000-2001", "b2002", "b2004", "b2005"))
  )
  expect_equal(unique(first_a$uncertainty[first_a$year == 2000]), 0.1)
  expect_setequal(unique(curves$model), c("first", "second"))
  expect_no_error(ggplot2::ggplot_build(plot))

  heatmap <- plot_selectivity(dat, geom = "heatmap", facet = "fleet", interactive = FALSE)
  heatmap_data <- heatmap$layers[[1]]$data
  expect_equal(nrow(heatmap_data), nrow(dat))
  expect_setequal(heatmap_data$year, unique(dat$year))
  expect_equal(unique(heatmap_data$block[heatmap_data$year == 2001]), "2000-2001")
  expect_no_error(ggplot2::ggplot_build(heatmap))

  skip_if_not_installed("ggridges")
  ridge <- plot_selectivity(dat, geom = "ridge", facet = "fleet", interactive = FALSE)
  expect_equal(nrow(ridge$layers[[1]]$data), nrow(curves))
  expect_no_error(ggplot2::ggplot_build(ridge))
})

test_that("different simultaneous block curves remain separate", {
  dat <- tidyr::expand_grid(year = 2000:2001, age = 0:1, block = c("A", "B")) |>
    dplyr::mutate(
      model = "first",
      label = "selectivity_age",
      module_name = "AGE_SELEX",
      uncertainty = NA_real_,
      uncertainty_label = NA_character_,
      estimate = dplyr::if_else(block == "A", age / 2, age / 3)
    )
  plot <- plot_selectivity(dat, interactive = FALSE)
  curves <- plot$layers[[2]]$data
  expect_equal(nrow(curves), 4L)
  expect_setequal(curves$block, c("A", "B"))
  expect_setequal(curves$year, 2000)
  expect_equal(dplyr::n_distinct(ggplot2::ggplot_build(plot)$data[[2]]$group), 2L)
})

test_that("a reused block label does not merge separate curve runs", {
  dat <- tidyr::expand_grid(year = 2000:2003, age = 0:1) |>
    dplyr::mutate(
      model = "first",
      label = "selectivity_age",
      module_name = "AGE_SELEX",
      uncertainty = NA_real_,
      uncertainty_label = NA_character_,
      estimate = dplyr::if_else(year == 2002 & age == 1, 0.75, age / 2),
      block = "shared",
      .selectivity_block = "keep block column",
      .selectivity_keep = "keep flag column"
    )
  plot <- plot_selectivity(dat, interactive = FALSE)
  curves <- plot$layers[[2]]$data
  expect_equal(
    curves |> dplyr::distinct(year, block),
    tibble::tibble(year = c(2000, 2002, 2003), block = c("2000-2001", "2002", "2003"))
  )
  expect_equal(unique(curves$.selectivity_block), "keep block column")
  expect_equal(unique(curves$.selectivity_keep), "keep flag column")
  expect_equal(dplyr::n_distinct(ggplot2::ggplot_build(plot)$data[[2]]$group), 3L)
})

test_that("line legends separate fleets and share block colors across models", {
  dat <- tidyr::expand_grid(
    year = 2000:2001,
    age = 0:1,
    fleet = c("A", "B"),
    model = c("first", "second")
  ) |>
    dplyr::mutate(
      label = "selectivity_age",
      module_name = "AGE_SELEX",
      uncertainty = NA_real_,
      uncertainty_label = NA_character_,
      estimate = dplyr::if_else(year == 2000, age / 2, age / 3),
      block = dplyr::if_else(year == 2000, "early", "late")
    )

  plot <- plot_selectivity(dat, facet = "fleet", interactive = FALSE)
  built <- ggplot2::ggplot_build(plot)
  scale <- built$plot$scales$get_scales("colour")
  entries <- plot$layers[[2]]$data |>
    dplyr::distinct(fleet, block, fleet_block_key)
  entries$colour <- scale$map(entries$fleet_block_key)
  guide_keys <- legendry::key_group_lut(entries$fleet_block_key, entries$fleet)(scale)

  expect_equal(length(scale$get_breaks()), 4L)
  expect_equal(scale$get_labels(), entries$block)
  expect_equal(as.character(guide_keys$.group), c("A", "A", "B", "B"))
  expect_true(all(vapply(split(entries$colour, entries$block), function(x) length(unique(x)) == 1L, logical(1))))
  expect_equal(length(unique(entries$colour)), 2L)
  expect_setequal(unique(built$data[[2]]$colour), entries$colour)
  expect_equal(length(unique(built$data[[2]]$group)), 8L)
  expect_no_error(ggplot2::ggplotGrob(plot))
  expect_null(plot$layers[[2]]$mapping$fill)

  legend_rect_counts <- function(plot) {
    grob <- ggplot2::ggplotGrob(plot)
    legend <- grob$grobs[[which(grob$layout$name == "guide-box-right")]]$grobs[[1]]
    keys <- legend$grobs[grep("^key-", legend$layout$name)]
    vapply(keys, function(key) {
      sum(vapply(key$children, inherits, logical(1), what = "rect"))
    }, integer(1))
  }
  expect_true(all(legend_rect_counts(plot) == 1L))

  with_uncertainty <- dat |>
    dplyr::mutate(uncertainty = 0.1, uncertainty_label = "se")
  uncertainty_plot <- plot_selectivity(with_uncertainty, facet = "fleet", interactive = FALSE)
  built_uncertainty <- ggplot2::ggplot_build(uncertainty_plot)
  lines <- built_uncertainty$data[[2]]
  ribbons <- built_uncertainty$data[[1]]
  ribbon_groups <- paste(ribbons$PANEL, ribbons$group)
  line_groups <- paste(lines$PANEL, lines$group)
  expect_equal(ribbons$fill, lines$colour[match(ribbon_groups, line_groups)])
  expect_true(all(legend_rect_counts(uncertainty_plot) > 1L))

  partial_uncertainty <- dat |>
    dplyr::mutate(
      uncertainty = dplyr::if_else(year == 2000, 0.1, NA_real_),
      uncertainty_label = dplyr::if_else(year == 2000, "se", NA_character_)
    )
  partial_plot <- plot_selectivity(partial_uncertainty, facet = "fleet", interactive = FALSE)
  line_keys <- partial_plot$layers[[2]]$data |>
    dplyr::distinct(fleet, block, fleet_block_key)
  ribbon_keys <- partial_plot$layers[[1]]$data |>
    dplyr::distinct(fleet, block, fleet_block_key)
  expect_equal(ribbon_keys, dplyr::filter(line_keys, block == "early"))
  expect_equal(nrow(partial_plot$layers[[1]]$data), nrow(dat) / 2)
  expect_no_error(ggplot2::ggplot_build(partial_plot))

  single_model <- plot_selectivity(
    dplyr::filter(dat, model == "first"),
    facet = "fleet",
    interactive = FALSE
  )
  expect_equal(single_model$theme$legend.position, "right")
  grob <- ggplot2::ggplotGrob(single_model)
  guide <- grob$grobs[[which(grob$layout$name == "guide-box-right")]]
  expect_false(inherits(guide, "zeroGrob"))

  single_entry <- dat |>
    dplyr::filter(model == "first", fleet == "A", year == 2000)
  single_plot <- plot_selectivity(single_entry, interactive = FALSE)
  single_grob <- ggplot2::ggplotGrob(single_plot)
  single_guide <- single_grob$grobs[[which(single_grob$layout$name == "guide-box-right")]]
  expect_false(inherits(single_guide, "zeroGrob"))
  expect_equal(length(ggplot2::ggplot_build(single_plot)$plot$scales$get_scales("colour")$get_breaks()), 1L)

  no_fleet <- dat |>
    dplyr::filter(model == "first") |>
    dplyr::select(-fleet)
  plot <- plot_selectivity(no_fleet, interactive = FALSE)
  scale <- ggplot2::ggplot_build(plot)$plot$scales$get_scales("colour")
  expect_equal(scale$get_labels(), c("early", "late"))

  no_fleet_models <- plot_selectivity(dplyr::select(dat, -fleet), interactive = FALSE)
  expect_true(all(legend_rect_counts(no_fleet_models) == 1L))
})

test_that("fleet-block keys handle punctuation and missing values", {
  dat <- tidyr::expand_grid(
    year = 2000:2001,
    age = 0:1,
    fleet = c("A: north", "B")
  ) |>
    dplyr::mutate(
      model = "first",
      label = "selectivity_age",
      module_name = "AGE_SELEX",
      uncertainty = NA_real_,
      uncertainty_label = NA_character_,
      estimate = dplyr::if_else(year == 2000, age / 2, age / 3),
      block = dplyr::if_else(year == 2000, "early: phase", NA_character_)
    )

  plot <- plot_selectivity(dat, facet = "fleet", interactive = FALSE)
  built <- ggplot2::ggplot_build(plot)
  scale <- built$plot$scales$get_scales("colour")
  entries <- plot$layers[[2]]$data |>
    dplyr::distinct(fleet, block, fleet_block_key)
  guide_keys <- legendry::key_group_lut(entries$fleet_block_key, entries$fleet)(scale)

  expect_equal(nrow(entries), 4L)
  expect_setequal(as.character(guide_keys$.group), c("A: north", "B"))
  expect_setequal(scale$get_labels(), c("early: phase", "Missing block"))
  expect_equal(unique(scale$map(entries$fleet_block_key[is.na(entries$block)])), "grey50")
  expect_no_error(ggplot2::ggplotGrob(plot))

  dat$fleet[dat$fleet == "B"] <- NA_character_
  plot <- plot_selectivity(dat, facet = "fleet", interactive = FALSE)
  scale <- ggplot2::ggplot_build(plot)$plot$scales$get_scales("colour")
  entries <- plot$layers[[2]]$data |>
    dplyr::distinct(fleet, block, fleet_block_key)
  guide_keys <- legendry::key_group_lut(
    entries$fleet_block_key,
    ifelse(is.na(entries$fleet), "Missing fleet", entries$fleet)
  )(scale)
  expect_setequal(as.character(guide_keys$.group), c("A: north", "Missing fleet"))
  expect_no_error(ggplot2::ggplotGrob(plot))

  dat$fleet_block_key <- "existing"
  plot <- plot_selectivity(dat, facet = "fleet", interactive = FALSE)
  expect_equal(unique(plot$layers[[2]]$data$fleet_block_key), "existing")
  expect_no_error(ggplot2::ggplotGrob(plot))
})

test_that("fleet-block keys remain distinct when their names contain separators", {
  dat <- tidyr::expand_grid(year = 2000:2001, age = 0:1, fleet = c("A", "A_B")) |>
    dplyr::mutate(
      model = "first",
      label = "selectivity_age",
      module_name = "AGE_SELEX",
      uncertainty = NA_real_,
      uncertainty_label = NA_character_,
      estimate = dplyr::if_else(year == 2000, age / 2, age / 3),
      block = dplyr::if_else(year == 2000, "C", "B_C")
    )
  plot <- plot_selectivity(dat, facet = "fleet", interactive = FALSE)
  keys <- plot$layers[[2]]$data |>
    dplyr::distinct(fleet, block, fleet_block_key)

  expect_equal(dplyr::n_distinct(keys$fleet_block_key), 4L)
  expect_no_error(ggplot2::ggplotGrob(plot))
})

test_that("equivalent curves merge across missing block labels", {
  dat <- tidyr::expand_grid(year = 2000:2001, age = 0:1) |>
    dplyr::mutate(
      model = "first",
      label = "selectivity_age",
      module_name = "AGE_SELEX",
      uncertainty = NA_real_,
      uncertainty_label = NA_character_,
      estimate = age / 2,
      block = dplyr::if_else(year == 2000, "early", NA_character_)
    )

  plot <- plot_selectivity(dat, interactive = FALSE)
  curves <- plot$layers[[2]]$data
  expect_equal(curves$year, c(2000, 2000))
  expect_equal(curves$block, c("2000-2001", "2000-2001"))
  expect_equal(curves$group_var, curves$block)
})

make_selectivity_geom_data <- function(bin, models = "first") {
  is_age <- bin == "age"
  dat <- tidyr::expand_grid(
    year = 2000:2002,
    bin = if (is_age) 0:2 else c(10, 20, 30),
    model = models
  ) |>
    dplyr::mutate(
      label = if (is_age) "selectivity_age" else "selectivity_length",
      module_name = if (is_age) "AGE_SELEX" else "LEN_SELEX",
      unit = if (is_age) "years" else "cm",
      uncertainty = NA_real_,
      uncertainty_label = NA_character_,
      estimate = if (is_age) bin / 2 else (bin - 10) / 20
    )
  names(dat)[names(dat) == "bin"] <- bin
  dat
}

test_that("selectivity heatmaps retain contours and separate facets and models", {
  dat <- tidyr::crossing(
    make_selectivity_geom_data("age", c("first", "second")),
    area = c("A", "B")
  )
  plot <- plot_selectivity(
    dat,
    geom = "heatmap",
    facet = "area",
    contours = c(0.25, 0.75),
    interactive = FALSE
  )
  built <- ggplot2::ggplot_build(plot)

  expect_equal(nrow(built$data[[1]]), nrow(dat))
  expect_setequal(built$data[[1]]$x, 2000:2002)
  expect_setequal(built$data[[1]]$y, 0:2)
  expect_setequal(built$data[[2]]$level, c(0.25, 0.75))
  expect_equal(dplyr::n_distinct(built$data[[2]]$PANEL), 4L)
  expect_equal(nrow(built$layout$layout), 4L)
  expect_setequal(names(plot$facet$params$facets), c("area", "model"))
  expect_no_error(ggplot2::ggplotGrob(plot))
})

test_that("selectivity ridges use the available age or length bins", {
  skip_if_not_installed("ggridges")

  for (bin in c("age", "length_bins")) {
    dat <- make_selectivity_geom_data(bin)
    plot <- plot_selectivity(dat, geom = "ridge", interactive = FALSE)
    built <- ggplot2::ggplot_build(plot)

    expect_equal(nrow(built$data[[1]]), nrow(dat) / 3)
    expect_setequal(built$data[[1]]$x, dat[[bin]])
    expect_equal(sort(built$data[[1]]$height), sort(dat$estimate[dat$year == 2000]))
    expect_equal(nrow(built$layout$layout), 1L)
    expect_equal(as.character(plot$labels$x), if (bin == "age") "Age" else "Length (cm)")
    expect_no_error(ggplot2::ggplotGrob(plot))
  }
})

test_that("ridge legends group fleets and share colors by block", {
  skip_if_not_installed("ggridges")

  dat <- tidyr::expand_grid(
    year = 2000:2001,
    age = 0:1,
    fleet = c("A", "B"),
    model = c("first", "second")
  ) |>
    dplyr::mutate(
      label = "selectivity_age",
      module_name = "AGE_SELEX",
      uncertainty = NA_real_,
      uncertainty_label = NA_character_,
      estimate = dplyr::if_else(year == 2000, age / 2, age / 3),
      block = dplyr::if_else(year == 2000, "early", "late")
    )
  plot <- plot_selectivity(dat, geom = "ridge", facet = "fleet", interactive = FALSE)
  built <- ggplot2::ggplot_build(plot)
  scale <- built$plot$scales$get_scales("colour")
  entries <- plot$layers[[1]]$data |>
    dplyr::distinct(fleet, block, fleet_block_key)
  entries$colour <- scale$map(entries$fleet_block_key)
  guide_keys <- legendry::key_group_lut(entries$fleet_block_key, entries$fleet)(scale)

  expect_equal(length(scale$get_breaks()), 4L)
  expect_equal(scale$get_labels(), entries$block)
  expect_equal(as.character(guide_keys$.group), c("A", "A", "B", "B"))
  expect_true(all(vapply(split(entries$colour, entries$block), function(x) length(unique(x)) == 1L, logical(1))))
  expect_equal(length(unique(entries$colour)), 2L)
  expect_equal(built$data[[1]]$fill, built$data[[1]]$colour)
  expect_setequal(built$data[[1]]$colour, entries$colour)
  expect_equal(as.character(plot$labels$x), "Age")
  expect_equal(as.character(plot$labels$y), "Block")
  expect_equal(nrow(built$layout$layout), 4L)
  expect_no_error(ggplot2::ggplotGrob(plot))
})

test_that("grouped legends support ridge layers inheriting plot data", {
  skip_if_not_installed("ggridges")

  dat <- tidyr::expand_grid(age = 0:1, fleet = c("A", "B"), block = c("early", "late")) |>
    dplyr::mutate(estimate = age / 2)
  plot <- ggplot2::ggplot(dat, ggplot2::aes(x = age, y = block, height = estimate, fill = block)) +
    ggridges::geom_density_ridges(stat = "identity")
  plot <- add_grouped_legend(plot)
  built <- ggplot2::ggplot_build(plot)
  scale <- built$plot$scales$get_scales("colour")

  expect_equal(nrow(built$data[[1]]), nrow(dat))
  expect_equal(length(scale$get_breaks()), 4L)
  expect_equal(built$data[[1]]$fill, built$data[[1]]$colour)
  expect_no_error(ggplot2::ggplotGrob(plot))
})

test_that("grouped legends preserve a fixed ridge fill", {
  skip_if_not_installed("ggridges")

  dat <- tidyr::expand_grid(age = 0:1, fleet = c("A", "B"), block = c("early", "late")) |>
    dplyr::mutate(estimate = age / 2)
  plot <- ggplot2::ggplot(dat, ggplot2::aes(x = age, y = block, height = estimate)) +
    ggridges::geom_density_ridges(stat = "identity", fill = "grey50")
  plot <- add_grouped_legend(plot)
  built <- ggplot2::ggplot_build(plot)

  expect_null(plot$layers[[1]]$mapping$fill)
  expect_null(plot$scales$get_scales("fill"))
  expect_equal(unique(built$data[[1]]$fill), "grey50")
  expect_no_error(ggplot2::ggplotGrob(plot))
})

test_that("grouped legends support inherited line data without changing other layers", {
  dat <- tidyr::expand_grid(age = 0:1, fleet = c("A", "B"), block = c("early", "late")) |>
    dplyr::mutate(estimate = age / 2)
  plot <- ggplot2::ggplot(dat, ggplot2::aes(x = age, y = estimate)) +
    ggplot2::geom_line() +
    ggplot2::geom_vline(xintercept = 0.5) +
    ggplot2::labs(y = "Selectivity")
  plot <- add_grouped_legend(plot)
  built <- ggplot2::ggplot_build(plot)
  scale <- built$plot$scales$get_scales("colour")

  expect_equal(length(scale$get_breaks()), 4L)
  expect_equal(nrow(built$data[[1]]), nrow(dat))
  expect_equal(built$data[[2]]$xintercept, 0.5)
  expect_equal(as.character(plot$labels$y), "Selectivity")
  expect_no_error(ggplot2::ggplotGrob(plot))
})

test_that("selectivity ridges use heatmap facets and separate models", {
  skip_if_not_installed("ggridges")

  dat <- make_selectivity_geom_data("age", c("first", "second"))
  model_only <- plot_selectivity(dat, geom = "ridge", interactive = FALSE)
  model_heatmap <- plot_selectivity(dat, geom = "heatmap", interactive = FALSE)
  expect_setequal(ggplot2::ggplot_build(model_only)$layout$layout$model, c("first", "second"))
  expect_setequal(ggplot2::ggplot_build(model_heatmap)$layout$layout$model, c("first", "second"))

  dat <- tidyr::crossing(dat, area = c("A", "B"))
  ridge <- plot_selectivity(dat, geom = "ridge", facet = "area", interactive = FALSE)
  heatmap <- plot_selectivity(dat, geom = "heatmap", facet = "area", interactive = FALSE)
  ridge_layout <- ggplot2::ggplot_build(ridge)$layout$layout
  heatmap_layout <- ggplot2::ggplot_build(heatmap)$layout$layout

  expect_setequal(names(ridge$facet$params$facets), c("area", "model"))
  expect_equal(ridge_layout[, c("area", "model")], heatmap_layout[, c("area", "model")])
  expect_equal(nrow(ridge_layout), 4L)
  expect_no_error(ggplot2::ggplotGrob(ridge))

  detected <- plot_selectivity(dat, geom = "ridge", interactive = FALSE)
  expect_setequal(names(detected$facet$params$facets), c("area", "model"))
  expect_equal(
    ggplot2::ggplot_build(detected)$layout$layout[, c("area", "model")],
    heatmap_layout[, c("area", "model")]
  )
})
