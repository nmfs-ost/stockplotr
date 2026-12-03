# Development script for WHAM converter
# Example
# Haddock example from dan ----
had.dir <- "~/Stock Assessment Workflow/Scoping/Assessment Models/WHAM/Gulf of Maine Haddock"
had.obj <- "GOMHADwham2024MTA.rds"
output_file <- file.path(had.dir, had.obj)

# read in WHAM model object
haddock <- readRDS(output_file)

# rep = report contain quantities and other stuff
# names(haddock$rep)

# Dimensions
# set dimensions of the output object before transforming
inp <- haddock$input
# n_project_years <- inp$data$n_years_proj

dm_list <- list(
  # n_years_model <- inp$data$n_years_model
  n_years_model = paste0("year_", inp$years),
  # n_fleets <- inp$data$n_fleets
  n_fleets = inp$fleet_names,
  # n_indices <- inp$data$n_indices
  n_indices = inp$index_names,
  # n_stocks <- inp$data$n_stocks
  n_stocks = inp$stock_names,
  # n_iter # can't find
  # n_ages <- inp$data$n_ages
  n_ages = paste0("age_", inp$ages.lab),
  # n_regions <- inp$data$n_regions
  n_regions = inp$region_names,
  # n_years_Ecov <- inp$data$n_years_Ecov
  n_years_Ecov = paste0("year_", inp$years_Ecov),
  n_Ecov = paste0("ecov_", inp$data$n_Ecov),
  Encov = inp$Ecov_names,
  n_seasons = paste0("season_", seq_along(n_seasons))
  # Scalar # can't find
)
if (any(grepl("\\+", dm_list$n_ages))) dm_list$n_ages <- stringr::str_replace_all(dm_list$n_ages, "[\\+]*", "")

# Read in dimensions csv
wham_dimensions <- read.csv("inst/resources/wham_object_dimensions.csv") |>
  dplyr::mutate(param_name = tolower(param_name)) |>
  dplyr::select("param_name", "Dimensions")

# Output
rep <- haddock$rep
names(rep) <- tolower(names(rep))

# Assign the dimensions of rep from the wham_dimensions dataframe and created objects from the input
dim_order <- list()
for (i in tolower(names(rep))) {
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
rep2 <- Map(function(arr, d_names) {
  if (length(d_names) == 0 || any(d_names == "")) {
    return(arr)
  }
  if (is.null(dim(arr))) {
    names(arr) <- dim_list[[d_names]]
  } else {
    dimnames(arr) <- dim_list[d_names]
  }
  arr
}, rep, dim_order)

# debug: check the dim mismatch in above mapping
for (nm in names(rep)) {
  n_arr <- length(dim(rep[[nm]]))
  n_ord <- length(dim_order[[nm]])
  # condition to skip if dim_order is NULL or empty or ""
  if (is.null(dim_order[[nm]]) || length(dim_order[[nm]]) == 0 || all(dim_order[[nm]] == "")) next
  if (n_arr != n_ord) {
    message(sprintf("Mismatch in '%s': array has %d dims, dim_order has %d (%s)",
                    nm, n_arr, n_ord, paste(dim_order[[nm]], collapse = ", ")))
  }
}

# Manipulating data set
# conditional statement for age or year
# data named estimate
# label is the name for that pulled set in list
# if contains list then matrix of num years by num ages - then those are fleets?

# what does each indicate when a vector in the list is 1 x 4 x 47 x 9 ?

# Export all output variable names
# Break a part input names
in_var_names <- c()
for (i in 1:length(names(inpu))) {
  # check if list
  if (is.list(input[[i]]) & !is.null(names(input[[i]]))) {
    # extract var name and add to vector
    sub_var <- names(input[i])
    sub_var_df <- input[[i]]
    in_var_names <- c(in_var_names, sub_var)
    # check throughout list if another nested list
    for (j in 1:length(names(sub_var_df))) {
      var_next <- names(sub_var_df[j])
      var_next_df <- sub_var_df[[j]]
      # if is a list and has names within the names, add to the in_var_names
      if (is.list(var_next_df) & !is.null(names(var_next_df))) {
        # add to vector
        in_var_names <- c(in_var_names, var_next, names(var_next_df))
      } else {
        # add name for var_next to list
        in_var_names <- c(in_var_names, var_next)
      }
    }
  } else {
    # extract name
    sub_var <- names(input[i])
    # add to vector
    in_var_names <- c(in_var_names, sub_var)
  }
}
var_names <- data.frame(
  input_names = in_var_names,
  output_names = c(names(output), rep(NA, length(in_var_names) - length(names(output))))
)

# write.csv(var_names, file = "~/Stock Assessment Workflow/Scoping/Assessment Models/WHAM/WHAM_var_names.csv", row.names = FALSE)

#### Converter start ----

#### out_new ----
out_new <- data.frame(
  label = NA,
  time = NA,
  year = NA,
  fleet = NA,
  area = NA,
  season = NA,
  subseason = NA,
  age = NA,
  sex = NA,
  growth_pattern = NA,
  len_bins = NA,
  # initial = NA,
  estimate = NA,
  uncertainty = NA,
  uncertainty_label = NA,
  # likelihood = NA,
  # gradient = NA,
  # estimated = NA, # TRUE/FALSE
  module_name = NA,
  # Additional factors from SS3
  bio_pattern = NA,
  birthseas = NA,
  settlement = NA,
  morph = NA,
  # beg/mid = NA, # need to identify df where this is applicable
  type = NA,
  factor = NA,
  platoon = NA,
  month = NA,
  sexes = NA,
  part = NA,
  bin = NA,
  kind = NA,
  nsim = NA,
  age_a = NA
)
out_new <- out_new[-1, ]

## read file ----
dat <- readRDS(output_file)
# extract input
input <- dat$input
# extract output
output <- dat$rep

# Pull out potential factors and their lengths due to set up of file
# extracted from input
# identify fleet names
fleet_names <- input$fleet_names
nfleets <- input$data$n_fleets

# identify age structure
# plus group identifier removed - *always assumed*
ages <- as.numeric((stringr::str_replace_all(input$ages.lab, "[\\+]*", "")))
nages <- input$data$n_ages

# identify years
years <- input$years
nyears <- input$data$n_years_model

# Other factors ?
# area
nareas <- input$data$n_regions
# is there any instance where region is defined by name or all just numbered?

# season
nseas <- input$data$n_seasons

# subseason
# sex
# growth pattern
# len bins
# bio_pattern
# birthseas
# settlement
# morph
# platoon
# month

# TODO: n selblocks? - not sure what this is
# selex blocks - but does it mean anything for plotting/tables?

# indices
# unsure how relevant this is
nindices <- input$data$n_indices

# TODO: n stocks ?
# I have no idea what this one is but it's pulled in plot_wham_output
nstocks <- input$data$n_stocks

# selectivity blocks
nselex <- input$data$n_selblocks

# Create list for morphed dfs to go into (for rbind later)
out_list <- list()

weight_at_age <- input$data$waa

# for loop
for (i in 1:length(output)) {
  # Pull out the data
  extract <- output[i]
  # Pull label
  label <- names(output[i])
  # identify the dimensions of the vector/matrix/array
  dimension <- dim(extract[[1]])
  # identify dimensions with factors (if known)
  # TODO: verify with Dan
  
}