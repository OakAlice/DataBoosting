# Function for boosting training data -------------------------------------
# NOTE: currently SMOTE and ADSYN only works if there is a single class being boosted
# currently have them all going to the previous prevalance except overlap which will do its own thing
# this needs to be mroe clearly thought out.
# Probably filled with bugs and errors

clean_raw_data <- function(raw_data, metadata_cols) {
  
  # for cleaning the raw training data
  clean_cols <- removeBadFeatures(raw_data, var_threshold = 0.3, corr_threshold = 0.9)
  
  if (is.null(clean_cols) || length(clean_cols) == 0) return(NULL) # skip out of this fast
  
  clean_raw <- raw_data %>%
    select(all_of(clean_cols), any_of(metadata_cols)) %>%
    na.omit()
  
  feat_cols <- setdiff(clean_cols, c(metadata_cols))
  X <- as.matrix(clean_raw[, ..feat_cols, drop = FALSE])
  y <- clean_raw$Activity
  
  return(list(clean_raw = clean_raw, feat_cols = clean_cols, y = y, X = X))
}

oversample_minority <- function(feature_data, target_class, target_n){
  # literally just duplicate rows from the target class
  # chose to sample it up to the mean (probably roughly half of what the majority class had)
  
  target_oversamples <- feature_data %>%
    group_by(across(all_of("Activity"))) %>%
    group_modify(~ {
      cls       <- .y[["Activity"]]
      n_current <- nrow(.x)
      
      if (cls %in% target_class && n_current < target_n) {
        slice_sample(.x, n = target_n - n_current, replace = TRUE)
      } else {
        .x[0, ]   # zero rows, same columns
      }
    }) %>%
    ungroup()
  target_oversamples$ID <- "Synth"
  
  return(target_oversamples)
}

overlap_minority <- function(raw_data, sample_rate, metadata_cols, target_class, window_setting, overlap_percent) {

  window_samples <- window_setting * sample_rate
  overlap_samples <- round(overlap_percent / 100 * window_samples)
  step <- window_samples - overlap_samples
  
  # Find contiguous blocks
  runs <- rle(as.character(raw_data$ID))
  ends <- cumsum(runs$lengths)
  starts <- ends - runs$lengths + 1
  
  # Generate windows within each ID
  bounds <- do.call(rbind, Map(function(start, end) {
    L <- end - start + 1
    if (L < window_samples) return(NULL)               # drop short blocks
    n <- floor((L - window_samples) / step) + 1        # full windows only
    window_start <- start + (seq_len(n) - 1) * step
    data.frame(start = window_start, end = window_start + window_samples - 1)
  }, starts, ends))
  
  # Keep only windows containing the minority class as the label
  # thought about doing it if any minority appeared but this is cleaner
  is_t <- raw_data$Activity %in% target_class
  cs   <- c(0, cumsum(is_t))                               # running count of target samples
  n_t  <- cs[bounds$end + 1] - cs[bounds$start]            # target samples per window
  selected <- which(n_t / (bounds$end - bounds$start + 1) > 0.5)
  
  # Extract selected windows
  raw_windows <- lapply(selected, function(i) {
    raw_data[bounds$start[i]:bounds$end[i], , drop = FALSE]
  })
  
  # Generate features
  features <- lapply(raw_windows, function(window) {
    process_features_per_chunk(
      as.data.table(window),
      features_type = c("timeseries", "statistical"),
      window_length = window_setting,
      sample_rate = sample_rate,
      overlap_percent = overlap_percent,
      available_axes = available_axes
    )
  })
  features <- bind_rows(features)
  features$ID <- "Synth"
  
  return(features)
}

noise_minority <- function(original_features, metadata_cols, target_class, target_n, sigma_frac = 0.1) {
  # random noise injection
  
  cleaned <- clean_raw_data(original_features, metadata_cols)
  y <- cleaned$y
  X <- cleaned$X
  
  synth_list <- lapply(intersect(target_class, unique(y)), function(cls) {
    X_min    <- X[y == cls, , drop = FALSE]
    n_needed <- target_n - nrow(X_min)
    if (n_needed <= 0) return(NULL)
    
    base <- X_min[sample.int(nrow(X_min), n_needed, replace = TRUE), , drop = FALSE]
    
    sds <- if (nrow(X_min) > 1) apply(X_min, 2, sd) else rep(0, ncol(X_min))
    sds[is.na(sds)] <- 0
    
    noise <- sweep(matrix(rnorm(length(base)), nrow = nrow(base)),
                   2, sds * sigma_frac, "*")
    
    out <- as.data.frame(base + noise)
    out[["Activity"]] <- cls
    out$ID   <- "Synth"
    out$Time <- NA
    out
  })
  
  synth_features <- bind_rows(synth_list)
  synth_features$ID <- "Synth"
  return (synth_features)
}

rotation_minority <- function(raw_data, target_class, n_needed,
                              Hz, window_s, max_angle = 15, rot_axis = NULL,
                              axis_cols = c("X", "Y", "Z")) {
  # rotate real raw windows by small random angles, then compute features
  # rot_axis: NULL = random axis per window; or a unit vector e.g. c(0, 0, 1)
  win_len  <- window_s * Hz
  
  # Rodrigues rotation matrix
  rot_mat <- function(axis, theta) {
    axis <- axis / sqrt(sum(axis^2))
    K <- matrix(c(0, -axis[3], axis[2],
                  axis[3], 0, -axis[1],
                  -axis[2], axis[1], 0), 3, byrow = TRUE)
    diag(3) + sin(theta) * K + (1 - cos(theta)) * K %*% K
  }
  
  synth_raw_list <- lapply(intersect(target_class, unique(raw_data$Activity)), function(cls) {
    
    # class already at or above the mean: add extra_prop of its current count instead
    if (n_needed <= 0) {
      message("Already at maximum count")
      return(NULL)   # only when the class has 0 windows
    }
    
    # non-overlapping raw windows of this class, within contiguous runs per ID
    cls_windows <- raw_data %>%
      as_tibble() %>%
      mutate(.row = row_number()) %>%
      dplyr::filter(.data[["Activity"]] == cls) %>%
      group_by(ID, run = cumsum(c(1, diff(.row)) != 1)) %>%
      group_map(~ {
        n_w <- nrow(.x) %/% win_len
        lapply(seq_len(n_w), function(i) {
          idx <- ((i - 1) * win_len + 1):(i * win_len)
          list(m    = as.matrix(.x[idx, axis_cols, drop = FALSE]),
               time = .x$Time[idx])
        })
      }) %>%
      unlist(recursive = FALSE)
    
    if (length(cls_windows) == 0) {
      warning("No windows of length ", win_len, " for class '", cls, "'")
      return(NULL)
    }
    
    message("class ", cls, ": have = ", length(cls_windows), ", adding = ", n_needed)
    
    # code courtesy of claude
    lapply(seq_len(n_needed), function(i) {
      w <- cls_windows[[sample.int(length(cls_windows), 1)]]
      axis <- if (is.null(rot_axis)) rnorm(3) else rot_axis
      theta <- runif(1, -max_angle, max_angle) * pi / 180
      m <- w$m %*% t(rot_mat(axis, theta))     # rotate every row (sample)
      colnames(m) <- axis_cols
      
      out <- as.data.frame(m)
      out$ID   <- paste0("Synth_", cls, "_", i)   # unique per window so none get merged
      out$Time <- w$time # original timestamps preserved so the generate features doesnt break
      out$Activity <- cls
      out
    }) %>% bind_rows()
  })
  
  synth_raw <- bind_rows(synth_raw_list)
  if (nrow(synth_raw) == 0) return(NULL)
  
  synth_features <- generate_features_master(data = synth_raw, sample_rate = Hz, overlap_setting = 0, window_setting  = window_s)
  synth_features$ID <- "Synth"
  return(list(synth_raw = synth_raw,
              synth_features = synth_features))
}

smote_minority <- function(training_data, metadata_cols, target_class, target_n, k = 5) {
  
  cleaned <- clean_raw_data(training_data, metadata_cols)
  y   <- as.character(cleaned$y)
  X   <- as.data.frame(cleaned$X)
  ids <- as.character(training_data[["ID"]])   # assumes rows align with cleaned$X / cleaned$y
  
  # Generate exactly n synthetic rows of class cls from the rows in `idx`
  gen_synth <- function(idx, cls, n, k) {
    n_min <- length(idx)
    if (n <= 0 || n_min < 2) return(NULL)
    k_use <- min(k, n_min - 1)
    
    # smotefamily oversamples the smaller class, so "other" must be larger.
    # Decoy rows come from all other-class rows and are discarded afterwards.
    oth_idx <- which(y != cls)
    if (length(oth_idx) == 0) return(NULL)
    want_oth <- n_min + 1
    oth_pick <- if (length(oth_idx) >= want_oth) sample(oth_idx, want_oth) else
      sample(oth_idx, want_oth, replace = TRUE)
    
    X_in <- rbind(X[idx, , drop = FALSE], X[oth_pick, , drop = FALSE])
    y_in <- c(rep(cls, n_min), rep("other", length(oth_pick)))
    
    syn <- tryCatch(
      smotefamily::SMOTE(X_in, y_in, K = k_use, dup_size = ceiling(n / n_min)),
      error = function(e) { message("SMOTE failed for ", cls, ": ", e$message); NULL }
    )
    if (is.null(syn)) return(NULL)
    
    s <- syn$syn_data[syn$syn_data$class == cls, , drop = FALSE]
    if (nrow(s) == 0) return(NULL)
    if (nrow(s) > n) s <- s[sample(nrow(s), n), , drop = FALSE]
    s
  }
  
  out <- lapply(target_class, function(cls) {
    cls_idx  <- which(y == cls)
    have     <- length(cls_idx)
    n_needed <- target_n - have   # synthetic rows needed to land on exactly target_n
    
    message("class ", cls, "): have = ", have,
            ", target_n = ", target_n, ", adding = ", max(n_needed, 0))
    if (n_needed <= 0) return(NULL)
    
    return(gen_synth(cls_idx, cls, n_needed, k))
  })
  
  synth_data <- data.table::rbindlist(out)
  if (nrow(synth_data) == 0) return(NULL)
  
  synth_data %>%
    rename(!!"Activity" := class) %>%
    mutate(ID = "Synth", Time = NA)
}


window_warp_bout <- function(bout, signal_cols,
                             warp_range = c(0.8, 1.2),
                             window_range = c(0.2, 0.5)) {
  #' Apply local window warping to a continuous accelerometer bout.
  #' warp_range: temporal compression/stretching factor
  #' window_range: proportion of bout to warp
  
  n <- nrow(bout)
  
  if (n < 10) return(NULL)
  
  # Select a window to warp
  window_length <- sample(
    max(3, floor(n * window_range[1])) :
      max(3, floor(n * window_range[2])),
    1
  )
  window_length <- min(window_length, n)
  
  start <- sample(seq_len(n - window_length + 1), 1)
  end <- start + window_length - 1
  
  # Stretch or compress the selected window
  factor <- runif(1, warp_range[1], warp_range[2])
  new_length <- max(2, round(window_length * factor))
  
  warped <- copy(bout)
  
  for (col in signal_cols) {
    
    signal <- bout[[col]]
    
    warped_segment <- approx(
      x = seq_len(window_length),
      y = signal[start:end],
      xout = seq(1, window_length, length.out = new_length)
    )$y
    
    # Replace original window with warped version
    modified <- c(
      signal[seq_len(start - 1)],
      warped_segment,
      signal[(end + 1):n]
    )
    
    # Restore original bout length
    warped[[col]] <- approx(
      x = seq_along(modified),
      y = modified,
      xout = seq(1, length(modified), length.out = n)
    )$y
  }
  
  warped
}

warp_minority <- function(raw_data, metadata_cols, target_class,
                                 target_count, Hz, window_setting = 1,
                                 warp_range = c(0.8, 1.2),
                                 window_range = c(0.2, 0.5)) {
  
  raw_data <- data.table::copy(as.data.table(raw_data))
  
  id_col <- "ID"
  time_col <- "Time"
  activity_col <- "Activity"
  
  signal_cols <- setdiff(
    names(raw_data),
    c(metadata_cols, activity_col, time_col)
  )
  
  # Identify continuous bouts before filtering target behaviour
  raw_data[, bout_id := cumsum(
    Activity != shift(Activity, fill = first(Activity)) |
      (Time - shift(Time, fill = first(Time))) > 1
  ), by = ID]
  
  bouts <- split(
    raw_data[Activity == target_class],
    by = c(id_col, "bout_id")
  )
  
  bouts <- Filter(function(x) nrow(x) >= 10, bouts)
  
  if (length(bouts) < 2) return(NULL)
  
  # Generate synthetic bouts
  synthetic_bouts <- vector("list", target_count)
  
  for (i in seq_len(target_count)) {
    
    source <- bouts[[sample(seq_along(bouts), 1)]]
    
    synthetic <- window_warp_bout(
      source,
      signal_cols = signal_cols,
      warp_range = warp_range,
      window_range = window_range
    )
    
    if (is.null(synthetic)) next
    
    # Give synthetic bout a unique ID
    synthetic[, ID := paste0(
      as.character(source[[id_col]][1]), "_WW_", i
    )]
    
    # Restore original time intervals
    synthetic[, Time := source[[time_col]]]
    
    synthetic_bouts[[i]] <- synthetic
  }
  
  synthetic_raw <- rbindlist(
    Filter(Negate(is.null), synthetic_bouts),
    fill = TRUE
  )
  
  if (nrow(synthetic_raw) == 0) return(NULL)
  
  # Generate features from synthetic raw signals
  synth_features <- generate_features_master(
    synthetic_raw,
    sample_rate = Hz,
    overlap_setting = 0,
    window_setting = window_setting
  )
  
  if (nrow(synth_features) == 0) return(NULL)
  
  synth_features <- synth_features %>% mutate(Activity == target_class)
  synth_features <- synth_features %>% dplyr::slice_sample(n = min(target_count, nrow(.)))
  
  synth_features
}

  
# main wrapper ------------------------------------------------------------
boost_training_data <- function(raw_data, metadata_cols, target_class, target_count, method, Hz, window_setting = 1){
  #' Function for boosting the minority representation in the training data... I hate this code, so ugly.
  #' Requires input of the raw data and the feature data fml...
  #' raw_data: dataframe of training feature data
  #' metadata_cols: string list of the metadata columns
  #' taget_col: string name of the target column
  #' target_class: list of classes (NOTE: only works for a single class at this point)
  #' method (Nothing | Oversample | Overlap# | SMOTE | ADSYN | Random_noise | DTW): defined method
  #' Hz: frequency of the sampling 
  #' path_to_features: In case these have already been generated, saves a lot of time. Ugly tho.
   
  # generate the feature data from this subset of the data
  feature_data <- generate_features_master(raw_data, sample_rate = Hz, overlap_setting = 0, window_setting =1)
  
  if (method %in% c("Nothing", "Weighted")){
    # just give this back to us for now
    boosted_data <- feature_data
    synth_features = NA
  
  } else if (method %in% c("Oversample", "Scramble")){
    synth_features <- oversample_minority(feature_data, target_class, target_count)
    boosted_data <- rbindlist(list(feature_data, synth_features), use.names = TRUE, fill = TRUE)
    
  } else if (grepl("Overlap", method, fixed = TRUE)){
    overlap_percent <- as.numeric(gsub("Overlap", "", method))
    synth_features <- overlap_minority(raw_data, Hz, metadata_cols, target_class, window_setting, overlap_percent)
    if (nrow(synth_features)>0){
      synth_features <- synth_features %>% dplyr::filter(Activity == target_class) # get rid of the non target ones
    }
    boosted_data <- rbindlist(list(feature_data, synth_features), use.names = TRUE, fill = TRUE)
    
  } else if (method == "RandomNoise"){
    synth_features <- noise_minority(original_features = feature_data, metadata_cols, target_class, target_count)
    boosted_data <- rbindlist(list(feature_data, synth_features), use.names = TRUE, fill = TRUE)
    
  } else if (method == "Rotation") {
    
    have <- feature_data %>% dplyr::filter(Activity == target_class) %>% nrow()
    n_needed <- target_count - have
    
    synth <- rotation_minority(raw_data, target_class, n_needed, Hz, window_setting,
                                        max_angle = 5) # how much it can rotate by... have made this conservative
    synth_features <- synth$synth_features
    boosted_data <- rbindlist(list(feature_data, synth_features), use.names = TRUE, fill = TRUE)
    
  } else if (method =="SMOTE"){
      
      if (nrow(feature_data[feature_data$Activity == target_class])<10){
        message("Too few samples for smote")
        return(NULL) # exit out if this can't be done # this is definitely going to error downstream UGH
      }
      
      synth_features <- smote_minority(training_data = feature_data,
                                       metadata_cols, target_class, target_n = target_count,
                                       k = 5)
      boosted_data <- rbindlist(list(feature_data, synth_features), use.names = TRUE, fill = TRUE)
      
  } else if (method == "Warp") {
    
    have <- feature_data %>% dplyr::filter(Activity == target_class) %>% nrow()
    n_needed <- target_count - have
    
    synth_features <- warp_minority(
      raw_data,
      metadata_cols, target_class, target_count = n_needed, Hz, window_setting,
      warp_range = c(0.8, 1.2)
    )

    boosted_data <- rbindlist(list(feature_data, synth_features),use.names = TRUE, fill = TRUE)
  
  } else if (method == "RotateWarp"){
    # the first of the combination methods
    have <- feature_data %>% dplyr::filter(Activity == target_class) %>% nrow()
    n_needed <- target_count - have
    
    # rotate
    synth <- rotation_minority(raw_data, target_class, n_needed, Hz, window_setting,
                               max_angle = 5) # how much it can rotate by... have made this conservative
    synth_raw <- synth$synth_raw
     
    if (is.null(synth_raw) || nrow(synth_raw) < 50) {
      synth_features <- NULL
    } else {
      # warp
      synth_features <- warp_minority(
        raw_data = synth_raw,
        metadata_cols, target_class, target_count = n_needed, Hz, window_setting,
        warp_range = c(0.8, 1.2)
      )
    }
    
    boosted_data <- rbindlist(list(feature_data, synth_features), use.names = TRUE, fill = TRUE)
    
  }
  
 if (method == "Scramble"){ # Control 2
  # oversample to bring to total count and then scramble the lables
  boosted_data$Activity <- sample(boosted_data$Activity)
 }
  
  return (list(boosted_data = boosted_data,
               synth_features = synth_features))
}
