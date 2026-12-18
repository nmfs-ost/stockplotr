# Development script for WHAM converter
# Example
# Haddock
# had.dir <- "~/Stock Assessment Workflow/Scoping/Assessment Models/WHAM/Gulf of Maine Haddock"
# had.obj <- "GOMHADwham2024MTA.rds"
# output_file <- file.path(had.dir, had.obj)

# # More complex example for testing
# proj.dir <- "~/Stock Assessment Workflow/Scoping/Assessment Models/WHAM/test_projection.rda"

# # read in WHAM model object
# haddock <- readRDS(output_file)
# load(proj.dir) # proj

deduplicate_nstocks <- function(arr, nstocks_axis, tol = 1e-12) {
  dims <- dim(arr)
  
  # If it's a plain vector (no dims), nothing to deduplicate
  if (is.null(dims) || length(dims) < nstocks_axis) {
    return(arr)
  }
  
  # Special case: 1x2 matrix where n_stocks is axis 1 (length 1) 
  # and the 2 columns are identical duplicates
  if (length(dims) == 2 && nstocks_axis == 1 && dims[1] == 1 && dims[2] == 2) {
    if (isTRUE(all.equal(arr[1, 1], arr[1, 2], tolerance = tol, check.attributes = FALSE))) {
      return(arr[, 1, drop = FALSE]) # Returns 1x1 matrix
    }
  }
  
  n_slices <- dims[nstocks_axis]
  if (n_slices <= 1) return(arr)
  
  # General N-dimensional deduplication along nstocks_axis
  slices <- lapply(seq_len(n_slices), function(k) {
    idx <- lapply(dims, seq_len)
    idx[[nstocks_axis]] <- k
    do.call("[", c(list(arr), idx, list(drop = FALSE)))
  })
  
  keep <- rep(TRUE, n_slices)
  for (i in 2:n_slices) {
    for (j in seq_len(i - 1)) {
      if (keep[j] && isTRUE(all.equal(slices[[i]], slices[[j]], tolerance = tol, check.attributes = FALSE))) {
        keep[i] <- FALSE
        break
      }
    }
  }
  
  idx <- lapply(dims, seq_len)
  idx[[nstocks_axis]] <- which(keep)
  do.call("[", c(list(arr), idx, list(drop = FALSE)))
}

# deduplicate_nstocks <- function(arr, nstocks_axis, tol = 1e-12) {
#           dims <- dim(arr)
          
#           # If it's a 1D vector without dim(), or the axis only has length 1, nothing to deduplicate
#           if (is.null(dims) || dims[nstocks_axis] <= 1) {
#             return(arr)
#           }
          
#           n_slices <- dims[nstocks_axis]
          
#           # Helper to extract a single slice `k` along `nstocks_axis`
#           get_slice <- function(k) {
#             idx <- lapply(dims, seq_len)
#             idx[[nstocks_axis]] <- k
#             do.call("[", c(list(arr), idx, list(drop = FALSE)))
#           }
          
#           first_slice <- get_slice(1)
          
#           # Check if every subsequent slice along that dimension equals the first slice
#           is_duplicated <- all(vapply(2:n_slices, function(k) {
#             isTRUE(all.equal(first_slice, get_slice(k), tolerance = tol, check.attributes = FALSE))
#           }, logical(1)))
          
#           # If duplicated across the entire dimension, keep only the 1st slice (preserving dimensions)
#           if (is_duplicated) {
#             return(first_slice)
#           }
#           return(arr)
# }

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
    # cli::cli_alert_info("Assigning dimensions for {i}")
    if (i == "log_fxspr_static") next # putting manual skip for now
    dim_info <- wham_dimensions[wham_dimensions$param_name == i, "Dimensions"]
    if (length(dim_info) > 0) {
      dim_info <- unlist(stringr::str_split(dim_info, stringr::fixed(".")))
      dim_order[[i]] <- dim_info
    } else {
      dim_order[[i]] <- NULL
      next
    }
  }
  # assign dims and values to dims
  # Find elements that exist in both rep and dim_order
  common_names <- intersect(names(rep), names(dim_order))

  for (nm in common_names) {
    if (nm %in% c("trans_mu_base", "nll_ecov_obs", "all_naa")) next

    cli::cli_alert_info("Assigning dimensions for {nm}")
    dims <- dim_order[[nm]]
    obj  <- rep[[nm]]

    # handle special cases
    if (nm == "log_ypr_fxspr") {
      obj <- deduplicate_nstocks(obj, nstocks_axis = which(dims == "n_fleets"))
    }
    
    # Skip if dim_order is empty ("") or if the object is not an array/matrix (e.g., selaa is a list)
    # first check if vector then assing names from the dims
    
    if (is.vector(obj)) {
      if (all(dims != "")) {
        # check if reference point
        if (length(obj) == 2 && dims == "n_stocks") {
          # check if all values in obj are equal
          if (length(unique(obj)) == 1) {
            obj <- matrix(
              obj[1], 
              nrow = 1, 
              dimnames = list("[1]", as.character(dim_list[[dims]]))
            )
          } else {
            cli::cli_alert_warning("Skipped '{nm}': object is a vector with length > 1, but values are not equal.")
            next
          }
        } else {
          obj <- matrix(
            obj, 
            nrow = 1, 
            dimnames = list("[1]", as.character(dim_list[[dims]]))
          )
        names(dimnames(obj)) <- c(dims, "") 
        }
      }
      rep[[nm]]  <- obj
      next
    }
    if (all(dims == "") || is.null(dim(obj))) next
    
    # if n_stocks in dims, check if all values in obj are equal, if so, remove duplicate info
    if ("n_stocks" %in% dims) {
      # check what format the data is in and approach that way
      if (is.matrix(obj)) {
        obj <- deduplicate_nstocks(obj, nstocks_axis = which(dims == "n_stocks"))
      }
    }

    # Look up the corresponding labels in dim_list (this preserves the dimension names!)
    dn <- dim_list[dims]
    names(dn) <- dims
    
    # Verify that the number of dimensions and their sizes match before assigning
    # check if dimnames weren't already assigned
    # if (is.null(dimnames(obj))) {
      obj_dims <- dim(obj)
      if (length(dn) == length(obj_dims) && all(lengths(dn) == obj_dims)) {
        dimnames(obj) <- dn
      } else {
        warning(sprintf(
          "Skipped '%s': object dims (%s) do not match dim_list lengths (%s)",
          nm,
          paste(obj_dims, collapse = " x "),
          paste(lengths(dn), collapse = " x ")
        ))
      }
    # }
    rep[[nm]] <- obj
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

  # check if n_stocks > 1
  if (length(dat$inp$stock_names) > 1) {
    cli::cli_abort("Currently only handling single stock models.")
  }

  # assing dimensions before unpacking
  output <- assign_wham_dimensions(dat) |> suppressMessages() |> suppressWarnings()

  # residuals <- dat$osa # not sure this is needed
  # sdrep <- data.frame(
  #   label = names(dat$sdrep$value),
  #   estimate = dat$sdrep$value,
  #   uncertainty = dat$sdrep$sd,
  #   uncertainty_label = "log_sd",
  #   module_name = "sdrep"
  # ) # not sure about this either, but I think it is needed for the uncertainty column in the final output

  # Manipulating data set
  # for loop to unpack rep
  rep_list <- list()
  # skip
  skip_vars <- c(
    "ecov_obs_sigma", # missing in sheet
    "log_faa_xspr_static", # missing in sheet
    "ecov_x", # no dimensions in sheet
    "fracyr_ssb_all", # complex dimensions
    "seasonal_ps_terminal_year", # complex dimensions
    "annual_ps", # complex dimensions
    "nll_sel", # what does scalar mean?
    "qaa", # missing dimensions in sheet
    "log_y_fxspr_static", # missing dimensions in sheet
    "log_fxspr_iter_static", # don't know what n_inter represents
    "selpars", # missing dimensions in sheet
    "nll_ecov_obs", # undefined dimensions
    "all_naa", "all_naa_1", # defined dimensions, but unsure of 2x meaning
    "log_faa_xspr", # complex dimensions; name duplicated in dims sheet
    "log_y_fxspr", # complex dimensions
    "fbar", # complex dimensions
    "selpars_re_mats" # no dimensions in sheet
  )
  for (i in names(output)) {
    if (i %in% skip_vars) next
    cli::cli_alert_info("Processing {i}")
    # Pull out the data
    extract <- output[[i]]
    
    # Reformat data so dim names are a column and the labels are the values
    if (!is.null(dimnames(extract))) {
      if (length(extract) == 1) {
        dim_df <- data.frame(
          estimate = extract[[1]],
          label = paste(names(dimnames(extract)), collapse = "_")
        )
      } else if (nrow(extract) == 1 && length(names(dimnames(extract))[!names(dimnames(extract)) == ""]) < 2) {
        dim_df <- data.frame(
          estimate = extract[1, ],
          label = colnames(extract)
        ) |>
          dplyr::rename("{names(dimnames(extract))[1]}" := label)
      } else {
        dim_df <- as.data.frame.table(extract, responseName = "estimate")
      }
    } else if (!is.null(names(extract))) {
      dim_df <- data.frame(
        estimate = extract,
        label = names(extract)
      )
    } else {
      # Place for manual assignment of dimensions
      if (i == "selaa") {
        next # skipping for now because of complexity of dimensions
        # TODO: determine what the element name is that I am calling dim here
        if(is.list(extract)) {
          list_labs <- paste0("dim_", seq_along(extract))
        } else {
          stop("not handling for condition atm")
        }
        extract <- setNames(extract, list_labs)
        # dimensions for each element are: n_years_model and n_ages
        extract <- lapply(extract, function(x) {
          dimnames(x) <- list(
            n_years_model = dat$inp$years,
            n_ages = stringr::str_replace_all(dat$inp$ages.lab, "[\\+]*", "")
          )
          x
        })
        # combine elements of extract into single data frame
        dim_df <- do.call(rbind, lapply(names(extract), function(nm) {
          df <- as.data.frame.table(extract[[nm]], responseName = "estimate")
          df$dim <- nm
          df
        }))
      } else if (i %in% c("log_fxspr_static", "nll", "nll_ecov_obs_sig")) {
        dim_df <- data.frame(
          estimate = extract,
          label = i
        )
      } else if (i %in% c("trans_mu_base", "log_fxspr_iter")) {
        next
      } else if (i == "log_spr_fxspr_static") {
        if (length(extract) > 2) {
          next
        } else {
          # test if the values are =
          if (extract[1] == extract[2]) {
            dim_df <- data.frame(
              estimate = extract[1]
            )
          } else {
            dim_df <- data.frame(
              estimate = extract,
              label = c(glue::glue("{i}_observed"), glue::glue("{i}_predicted"))
            )
          }
        }
      } else {
        stop(sprintf("Manual dimension assignment not implemented for '%s'", i))
      }
    }
    # rename columns if they exist in the dim_df
    df <- dim_df |>
      dplyr::rename(
        dplyr::any_of(c(
          year = "n_years_model",
          fleet = "n_fleets",
          index = "n_indices", # might need to change to fleet
          stock = "n_stocks",
          age = "n_ages",
          area = "n_regions",
          year_ecov = "n_years_Ecov",
          ecov = "n_Ecov",
          encov = "Encov",
          season = "n_seasons"
        ))
      ) |>
      # add label column if doesnt exist
      dplyr::mutate(
        label = ifelse("label" %in% names(dim_df), label, i),
        module_name = "rep"
      ) |>
      # remove stock because already done a check in the beginning for single stock models
      dplyr::select(-dplyr::any_of("stock"))
    # remove n_regions.1 if present and matches area
    if ("n_regions.1" %in% names(df) & all(df$n_regions.1 == df$area)) {
      df <- df |>
        dplyr::select(-dplyr::any_of("n_regions.1"))
    }
    # check if fleet column and index column are present at the same time, if not, rename all index instances to fleet otherwise, give warning
    if ("fleet" %in% names(df) & "index" %in% names(df)) {
      cli::cli_alert_warning("Both 'fleet' and 'index' columns present in '{i}'. Renaming 'index' to 'fleet'.")
      df <- df |>
        dplyr::rename(fleet = index)
    } else if ("index" %in% names(df)) {
      cli::cli_alert_info("Renaming 'index' column to 'fleet' in '{i}'.")
      df <- df |>
        dplyr::rename(fleet = index)
    }
    # TODO:uncomment out below once getting to std framework
    df[setdiff(tolower(names(out_new)), tolower(names(df)))] <- NA
    rep_list[[i]] <- df
  } # close loop
  # check for dfs in rep_list that have > or < number of columns than out_new
  # col_mismatch <- rep_list |> purrr::keep(\(df) ncol(df) != ncol(out_new))
  # Combine into single df
  rep_new <- do.call(rbind, rep_list)
  # manually add recruitment -- found as first age in naa matrix
  recruitment <- rep_new |>
    dplyr::filter(label == "naa" & age == min(unique(rep_new$age), na.rm = TRUE)) |>
    dplyr::mutate(label = "recruitment")
  rbind(rep_new, recruitment)
} # close function

