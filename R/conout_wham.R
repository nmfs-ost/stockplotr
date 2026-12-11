# Development script for WHAM converter
# Example
# Haddock example from dan ----
had.dir <- "~/Stock Assessment Workflow/Scoping/Assessment Models/WHAM/Gulf of Maine Haddock"
had.obj <- "GOMHADwham2024MTA.rds"
output_file <- file.path(had.dir, had.obj)

# More complex example for testing
proj.dir <- "~/Stock Assessment Workflow/Scoping/Assessment Models/WHAM/test_projection.rda"

# read in WHAM model object
haddock <- readRDS(output_file)
load(proj.dir) # proj

assign_wham_dimensions <- function(dat) {
  # Dimensions
  # set dimensions of the output object before transforming
  inp <- dat$input
  # n_project_years <- inp$data$n_years_proj

  dim_list <- list(
    # n_years_model <- inp$data$n_years_model
    n_years_model = inp$years, # paste0("year_", inp$years),
    # n_fleets <- inp$data$n_fleets
    n_fleets = inp$fleet_names,
    # n_indices <- inp$data$n_indices
    n_indices = inp$index_names,
    # n_stocks <- inp$data$n_stocks
    n_stocks = inp$stock_names,
    # n_iter # can't find
    # n_ages <- inp$data$n_ages
    n_ages = inp$ages.lab, # paste0("age_", inp$ages.lab),
    # n_regions <- inp$data$n_regions
    n_regions = inp$region_names,
    # n_years_Ecov <- inp$data$n_years_Ecov
    n_years_Ecov = inp$years_Ecov, # paste0("year_", inp$years_Ecov),
    n_Ecov = inp$data$n_Ecov, # paste0("ecov_", inp$data$n_Ecov),
    Encov = inp$Ecov_names,
    n_seasons = inp$data$n_seasons # paste0("season_", seq_along(inp$data$n_seasons))
    # Scalar # can't find
  )
  if (any(grepl("\\+", dim_list$n_ages))) dim_list$n_ages <- stringr::str_replace_all(dim_list$n_ages, "[\\+]*", "")

  # Read in dimensions csv
  wham_dimensions <- read.csv("inst/resources/wham_object_dimensions.csv") |>
    dplyr::mutate(param_name = tolower(param_name)) |>
    dplyr::select("param_name", "Dimensions")

  # Output
  rep <- dat$rep
  names(rep) <- tolower(names(rep))

  # Assign the dimensions of rep from the wham_dimensions dataframe and created objects from the input
  dim_order <- list()
  for (i in tolower(names(rep))) {
    if (i == "log_fxspr_static") next # putting manual skip for now
    dim_info <- wham_dimensions[wham_dimensions$param_name == i, "Dimensions"]
    if (length(dim_info) > 0) {
      dim_info <- unlist(stringr::str_split(dim_info, stringr::fixed(".")))
      dim_order[[i]] <- dim_info
      # assign values to names in dimensions as list
      # dim_list <- list()
      # for (j in seq_along(dim_info)) {
      #   dim_list[[dim_info[j]]] <- get(dim_info[j])
      # }
    } else {
      dim_order[[i]] <- NULL
      next
    }
  }
  # assign dims and values to dims
  # Find elements that exist in both rep and dim_order
  common_names <- intersect(names(rep), names(dim_order))

  for (nm in common_names) {
    dims <- dim_order[[nm]]
    obj  <- rep[[nm]]
    
    # Skip if dim_order is empty ("") or if the object is not an array/matrix (e.g., selaa is a list)
    if (all(dims == "") || is.null(dim(obj))) next
    
    # Look up the corresponding labels in dim_list (this preserves the dimension names!)
    dn <- dim_list[dims]
    names(dn) <- dims
    
    # Verify that the number of dimensions and their sizes match before assigning
    obj_dims <- dim(obj)
    if (length(dn) == length(obj_dims) && all(lengths(dn) == obj_dims)) {
      dimnames(rep[[nm]]) <- dn
    } else {
      warning(sprintf(
        "Skipped '%s': object dims (%s) do not match dim_list lengths (%s)",
        nm,
        paste(obj_dims, collapse = " x "),
        paste(lengths(dn), collapse = " x ")
      ))
    }
  }
  rep
}

conout_wham <- function(
  file,
  out_new,
  fleet_names = NULL) {
  # read file
  if (is.character(file)) {
    dat <- readRDS(file)
  } else {
    dat <- file
  }

  # assing dimensions before unpacking
  output <- assign_wham_dimensions(dat) |> suppressMessages() |> suppressWarnings()

  # Manipulating data set
  # conditional statement for age or year
  # data named estimate
  # label is the name for that pulled set in list
  # if contains list then matrix of num years by num ages - then those are fleets?

  # for loop
  # apply same approach as BAM for now ?
  # will need to id dimension and how to reshape from there
  for (i in 1:length(output)) {
    # Pull out the data
    extract <- output[i]
    # Pull label
    label <- names(output[i])
    # identify the dimensions of the vector/matrix/array
    dimension <- dim(extract[[1]])
  
  
}
}


# Export all output variable names
# Break apart input names
# I think this was a part of extracting all input variable names from the nested input list and output for standardizing names
# in_var_names <- c()
# for (i in 1:length(names(inpu))) {
#   # check if list
#   if (is.list(input[[i]]) & !is.null(names(input[[i]]))) {
#     # extract var name and add to vector
#     sub_var <- names(input[i])
#     sub_var_df <- input[[i]]
#     in_var_names <- c(in_var_names, sub_var)
#     # check throughout list if another nested list
#     for (j in 1:length(names(sub_var_df))) {
#       var_next <- names(sub_var_df[j])
#       var_next_df <- sub_var_df[[j]]
#       # if is a list and has names within the names, add to the in_var_names
#       if (is.list(var_next_df) & !is.null(names(var_next_df))) {
#         # add to vector
#         in_var_names <- c(in_var_names, var_next, names(var_next_df))
#       } else {
#         # add name for var_next to list
#         in_var_names <- c(in_var_names, var_next)
#       }
#     }
#   } else {
#     # extract name
#     sub_var <- names(input[i])
#     # add to vector
#     in_var_names <- c(in_var_names, sub_var)
#   }
# }
# var_names <- data.frame(
#   input_names = in_var_names,
#   output_names = c(names(output), rep(NA, length(in_var_names) - length(names(output))))
# )
