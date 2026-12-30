# set up mock new structure
sable_path <- "~/Stock Assessment Workflow/SS_output_examples/Sablefish/sablefish_20231219"
r4ss_output <- r4ss::SS_output(sable_path)
sable_r4ss <- convert_output(r4ss_output)

# rework std output strucutre
# grouping into partitions
# column names: label, estimate, year, fleet, age,  intial, likelihood, module_name, uncertainty, uncertainty_label, age_a, length_bins, unit, model
partitions_cols <- c("sex", "area", "growth_pattern", "birthseas", "platoon", "bio_pattern", "settlement", "morph", "beg_mid", "type", "factor", "part", "kind", "nsim", "bin", "count", "block")

new_std <- sable_r4ss |>
  dplyr::mutate(
    # TODO: add check to determine if any of the partitions are non-unique even if they are non-na
    dplyr::across(
      tidyr::any_of(partitions_cols),
      ~ dplyr::if_else(is.na(.x), NA_character_, paste0(dplyr::cur_column(), ".", .x)),
      .names = ".tmp_{.col}"
    )
  ) |>
  # 2. Collapse those temporary columns with "-", ignoring NAs
  tidyr::unite(
    col = "partition",
    tidyselect::starts_with(".tmp_"),
    sep = "-",
    na.rm = TRUE,
    remove = TRUE
  ) |>
  # 3. Optional: convert empty string "" (when all cols were NA) to NA
  dplyr::mutate(partition = dplyr::na_if(partition, "")) |>
  dplyr::select(tidyr::any_of(
    c("label", "estimate", "year", "fleet",
    "age",  "intial", "likelihood",
    "module_name", "uncertainty", 
    "uncertainty_label", "age_a", 
    "length_bins", "unit", "model", "partition")
  ))


# code for unpacking to add in the beginning of stockplotr fxn
# only use the information provided in the partition column to unpack the data frame
# do we want to unpack partitions pre or post filtering of the data
unpacked_df <- new_std |>
  # 1. Track original rows so we can pivot back safely
  dplyr::mutate(.row_id = dplyr::row_number()) |>
  # 2. Split on "-" into separate rows (keeps NA partitions intact)
  tidyr::separate_longer_delim(partition, delim = "-") |>
  # 3. Use separate_wider_delim on "." to split into key and value columns
  tidyr::separate_wider_delim(
    partition,
    delim = ".",
    names = c(".part_name", ".part_val"),
    too_many = "merge",
    too_few = "align_start"
  ) |>
  # 4. Pivot so each name becomes a column and its value fills that column
  tidyr::pivot_wider(
    names_from = .part_name,
    values_from = .part_val
  ) |>
  # 5. Clean up helper columns (and the NA column created if any row had partition = NA)
  dplyr::select(-tidyr::any_of(c(".row_id", "NA")))
