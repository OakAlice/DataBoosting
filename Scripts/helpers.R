# Helper functions that dont otherwise fit into a different file ----------

make_ID_groups <- function(features, k, id_col = "ID", seed = NULL) {
  #' FIX: IDs are sorted before shuffling. Previously unique() kept the order the IDs first
  #' appear in, which differs between raw_data (file order) and feats (sorted by ID), so the
  #' same seed gave Baseline and the trials DIFFERENT folds.
  #' Better still, call make_fold_table() once per species and pass that table around.
  if (!is.null(seed)) set.seed(seed)
  ids <- sort(unique(as.character(features[[id_col]])))
  if (length(ids) < k) stop("Fewer IDs (", length(ids), ") than k (", k, ")")

  data.frame(
    ID    = sample(ids),                    # shuffle
    group = rep_len(seq_len(k), length(ids)) # deal out 1..k evenly
  ) |> setNames(c(id_col, "group"))
}

make_fold_table <- function(species, raw_data, k, seed = 42) {
  #' NEW: one fold table per species, saved to Output/<species>/folds.csv and reused by
  #' Baseline and every trial (and by resumed runs, so they keep the same folds).
  path <- file.path("Output", species, "folds.csv")
  if (file.exists(path)) {
    folds <- fread(path, colClasses = c(ID = "character"))
    if (setequal(folds$ID, unique(as.character(raw_data$ID))) && max(folds$group) == k) return(as.data.frame(folds))
    warning("Saved fold table for ", species, " does not match the data; rebuilding it")
  }
  folds <- make_ID_groups(raw_data, k = k, seed = seed)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  fwrite(folds, path)
  folds
}

add_segments <- function(data, gap = 1) {
  #' NEW: sort by ID and Time and number the continuous recording segments (globally unique).
  #' A new segment starts at a new ID, when the time step is > gap seconds (or negative), or
  #' when the optional column .seg changes (.seg marks blocks kept by subset_target_data, so
  #' two kept windows that were not neighbours are never joined, whatever the time gap).
  #' Time steps are plain seconds, so difftime's automatic unit choice can't interfere.
  data <- as.data.table(data)
  data <- data[order(ID, Time)]
  tnum <- as.numeric(data$Time)
  dt <- tnum - shift(tnum)
  new_seg <- is.na(dt) | dt > gap | dt < 0 | data$ID != shift(data$ID)
  if (".seg" %in% names(data)) new_seg <- new_seg | data$.seg != shift(data$.seg)
  new_seg[is.na(new_seg)] <- TRUE
  data[, segment := cumsum(new_seg)]
  data[]
}

label_raw_windows <- function(data, sample_rate, window_setting = 1) {
  #' NEW: give every raw row the index of the non-overlapping feature window it falls in,
  #' using the same segmentation and window grid as generate_features_master (overlap 0).
  #' Rows in the incomplete tail of a segment get NA. win_label is the window's majority
  #' label (ties -> first level alphabetically, as in process_features_per_chunk).
  spw <- as.integer(window_setting * sample_rate)
  data <- add_segments(data)
  data[, `:=`(widx = (seq_len(.N) - 1L) %/% spw, n_full = .N %/% spw), by = segment]
  data[widx >= n_full, widx := NA_integer_]
  data[, win := ifelse(is.na(widx), NA_character_, paste0(segment, "_", widx))]
  lev <- sort(unique(as.character(data$Activity)))
  win_lab <- data[!is.na(win), .(win_label = lev[which.max(tabulate(match(Activity, lev), length(lev)))]), by = win]
  data[win_lab, win_label := i.win_label, on = "win"]
  data[, n_full := NULL]
  data[]
}

subset_target_data <- function(train, cut, target_class, sample_rate, window_setting = 1, lab = NULL){
  #' select some subset of the data to be retained
  #'
  #' FIX (rewritten): the cut is now `cut` whole feature WINDOWS of the target class, taken
  #' from the same window grid as the full feature set (feats).
  #' The old version sampled rounded clock seconds of target rows. Problems with that:
  #'  * a rounded second holds about 49-50 samples at Clemente's ~49.6 Hz, but a window needs
  #'    exactly 50, so many kept seconds produced NO training window (cut != windows kept);
  #'  * kept windows did not line up with the windows in feats, so target_count was counted
  #'    in a different unit from what was kept;
  #'  * kept rows were appended unsorted after the non-target rows, so functions that read rows
  #'    in order (overlap, rotation, warp) stitched together non-adjacent seconds.
  #' Now: every unselected target-majority window is dropped in full, everything else is kept
  #' untouched, rows are sorted by ID and Time, and .seg marks the kept blocks so that later
  #' segmenting never joins two windows that were not neighbours. Features of the result are
  #' therefore exactly feats(train) minus the dropped target windows.

  # lab: optional output of label_raw_windows(train, ...), so it is computed once per fold
  if (is.null(lab)) lab <- label_raw_windows(train, sample_rate, window_setting)
  target_wins <- unique(lab$win[!is.na(lab$win) & lab$win_label == target_class])

  if (cut > length(target_wins)){
    message("class ", target_class, ": only ", length(target_wins), " windows available (wanted ", cut, "), skipping.")
    return(NULL) # triggers a skip, which the wrapper now records as an NA row
  }
  keep_wins <- if (cut == length(target_wins)) target_wins else sample(target_wins, cut)
  drop_wins <- setdiff(target_wins, keep_wins)

  kept <- lab[is.na(win) | !win %in% drop_wins]
  # new block wherever a dropped window used to sit between two kept rows
  kept[, .seg := {
    w <- nafill(widx, "locf"); w[is.na(w)] <- -1L
    paste0(segment, "_", cumsum(c(TRUE, diff(w) > 1)))
  }, by = segment]
  kept[, c("win", "win_label", "widx", "segment") := NULL]

  return(kept[])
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
