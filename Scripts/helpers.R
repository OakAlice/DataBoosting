# Helper functions that dont otherwise fit into a different file ----------

make_ID_groups <- function(features, k, id_col = "ID", seed = NULL) {
  if (!is.null(seed)) set.seed(seed)
  ids <- unique(features[[id_col]])
  if (length(ids) < k) stop("Fewer IDs (", length(ids), ") than k (", k, ")")
  
  data.frame(
    ID    = sample(ids),                    # shuffle
    group = rep_len(seq_len(k), length(ids)) # deal out 1..k evenly
  ) |> setNames(c(id_col, "group"))
}

reset_everything <- function() {
  #' this deletes everything except the raw data and the Hz for fresh runs 
  #' be careful!!!!!!!!!
  
  data_files <- list.files("Data", full.names = TRUE, recursive = TRUE)
  keep_files <- list.files("Data", full.names = TRUE, recursive = TRUE,
                             pattern = "Formatted_raw_data\\.csv$")
  keep_files <- c(keep_files, "Data/DatasetCharacteristics.csv")
  delete_files <- c(setdiff(data_files, keep_files),
                    list.files("Output", full.names = TRUE, recursive = TRUE))
  
  file.remove(delete_files) %>% invisible()
  message("cleared and ready for the next run :)")
}

subset_target_data <- function(train, cut, target_class){
  #' select some subset of the data to be retained
  
  target <- train %>% dplyr::filter(Activity == target_class) # this is the data we're messing with
  target$key <- paste0(target$ID, "_", lubridate::round_date(target$Time, unit = "second"))
  # unique seconds 
  keys <- unique(target$key)
  
  if (cut > length(keys)){
    message("class ", target_class, ": only ", length(keys), " seconds available (wanted ", cut, "), skipping.")
    return(NULL) # return nothing, which triggers a skip
  }
  target_keys <- sample(keys, cut)
  
  target_selected <- target %>% dplyr::filter(key %in% target_keys) %>% select(-key)
  
  all <- bind_rows(train %>% dplyr::filter(Activity != target_class), target_selected)
  
  return(all)
}


plotTraceExamples <- function(behaviours, data, individuals, n_samples, n_col) {
  
  data <- data %>% dplyr::filter(ID %in% sample(unique(data$ID), individuals))
  
  # Create plots for each behavior (with error catching)
  plots <- purrr::map(behaviours, function(behaviour) {
    tryCatch(
      {
        plot_behaviour(behaviour, n_samples, data)
      },
      error = function(e) {
        message("Skipping plot for ", behaviour, ": ", e$message)
        NULL  # Return NULL to indicate skipping
      }
    )
  })
  
  # Remove NULL plots (for behaviors with no data)
  plots <- purrr::compact(plots)
  
  # Combine plots into a single grid
  grid_plot <- cowplot::plot_grid(plotlist = plots, ncol = n_col)
  
  return(grid_plot = grid_plot)
}

# Function to create the plot for each behavior
plot_behaviour <- function(behaviour, n_samples, data) {
  df <- data %>%
    dplyr::filter(Activity == behaviour) %>%
    group_by(ID, Activity) %>%
    slice(1:n_samples) %>%
    mutate(relative_time = row_number())
  
  # Check if the filtered dataframe is empty
  if (nrow(df) == 0) {
    stop("No data available for behaviour: ", behaviour)
  }
  
  ggplot(df, aes(x = relative_time)) +
    geom_line(aes(y = X, color = "X"), show.legend = FALSE) +
    geom_line(aes(y = Y, color = "Y"), show.legend = FALSE) +
    geom_line(aes(y = Z, color = "Z"), show.legend = FALSE) +
    labs(title = paste(behaviour),
         x = NULL, y = NULL) +
    scale_color_manual(values = c(X = "salmon", Y = "turquoise", Z = "darkblue"), guide = "none") +
    facet_wrap(~ ID, nrow = 1, scales = "free_x") +
    theme_minimal() +
    theme(panel.grid = element_blank(),
          axis.text.x = element_blank(),
          axis.text.y = element_blank())
}
