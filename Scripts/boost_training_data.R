# Function for boosting training data -------------------------------------

feature_cols_of <- function(feature_data, metadata_cols) {
  #' numeric feature columns (POSIXct Time is not numeric, so it drops out by itself)
  num <- names(feature_data)[vapply(feature_data, is.numeric, logical(1))]
  setdiff(num, c(metadata_cols, "Activity", "ID", "Time", "win_id", "segment"))
}

fit_to_count <- function(synth, n_needed, fill_shortfall = TRUE) {
  #' FIX: make the synthetic set exactly n_needed rows.
  #' more candidates than needed -> random subset without replacement
  #' fewer -> keep all, top up by resampling them (if fill_shortfall), else return them as is
  if (is.null(synth) || nrow(synth) == 0 || n_needed <= 0) return(list(rows = NULL, n_unique = 0L))
  synth <- as.data.table(synth)
  n_have <- nrow(synth)
  if (n_have >= n_needed) {
    rows <- synth[sample.int(n_have, n_needed)]
    return(list(rows = rows, n_unique = n_needed))
  }
  if (!fill_shortfall) return(list(rows = synth, n_unique = n_have))
  rows <- rbind(synth, synth[sample.int(n_have, n_needed - n_have, replace = TRUE)])
  list(rows = rows, n_unique = n_have)
}

oversample_minority <- function(feature_data, target_class, n_needed){
  # literally just duplicate rows from the target class
  pool <- feature_data[feature_data$Activity == target_class]
  if (nrow(pool) == 0 || n_needed <= 0) return(NULL)
  pool[sample.int(nrow(pool), n_needed, replace = TRUE)]
}

overlap_minority <- function(raw_data, sample_rate, target_class, window_setting, overlap_percent) {
  #' FIX: windows are made within continuous segments only, and the windows that coincide
  #' with the original non-overlapping grid (offset a multiple of the window length) are left
  #' out, because those are copies of windows already in the training data.
  #' [GUESS] Excluding the coincident windows is my choice; set keep_originals below to TRUE
  #' to get the old behaviour.
  keep_originals <- FALSE
  spw  <- as.integer(window_setting * sample_rate)
  step <- max(1L, as.integer(round(spw * (1 - overlap_percent / 100))))

  data <- add_segments(raw_data)
  segs_with_target <- unique(data$segment[data$Activity == target_class])
  chunks <- split(data[segment %in% segs_with_target], by = "segment")

  feats <- lapply(chunks, function(chunk) {
    f <- process_features_per_chunk(chunk, features_type = c("timeseries", "statistical"),
                                    window_length = window_setting, sample_rate = sample_rate,
                                    overlap_percent = overlap_percent, available_axes = available_axes)
    if (nrow(f) == 0) return(NULL)
    offset <- (seq_len(nrow(f)) - 1L) * step
    if (!keep_originals) f <- f[offset %% spw != 0]
    f[Activity == target_class]
  })
  rbindlist(feats, fill = TRUE)
}

noise_minority <- function(feature_data, metadata_cols, target_class, n_needed, sigma_frac = 0.5) {
  #' random noise injection in feature space
  fc <- feature_cols_of(feature_data, metadata_cols)
  X_min <- as.matrix(feature_data[feature_data$Activity == target_class, ..fc])
  X_min <- X_min[stats::complete.cases(X_min), , drop = FALSE]
  if (nrow(X_min) == 0 || n_needed <= 0) return(NULL)

  base <- X_min[sample.int(nrow(X_min), n_needed, replace = TRUE), , drop = FALSE]
  sds <- if (nrow(X_min) > 1) matrixStats::colSds(X_min) else rep(0, ncol(X_min))
  sds[is.na(sds)] <- 0
  noise <- sweep(matrix(rnorm(length(base)), nrow = nrow(base)), 2, sds * sigma_frac, "*")

  out <- as.data.table(base + noise)
  out[, `:=`(Activity = target_class, ID = "Synth", Time = as.POSIXct(NA))]
  out
}

rotation_minority <- function(raw_data, target_class, n_needed, Hz, window_s, max_angle = 180,
                              rot_axis = NULL, axis_cols = c("X", "Y", "Z")) {
  #' rotate real raw windows by small random angles, then compute features
  if (n_needed <= 0) return(NULL)
  win_len <- as.integer(window_s * Hz)

  rot_mat <- function(axis, theta) { # Rodrigues rotation matrix
    axis <- axis / sqrt(sum(axis^2))
    K <- matrix(c(0, -axis[3], axis[2],
                  axis[3], 0, -axis[1],
                  -axis[2], axis[1], 0), 3, byrow = TRUE)
    diag(3) + sin(theta) * K + (1 - cos(theta)) * K %*% K
  }

  lab <- label_raw_windows(raw_data, Hz, window_s)
  src <- lab[!is.na(win) & win_label == target_class]
  if (nrow(src) == 0) { warning("No full windows for class '", target_class, "'"); return(NULL) }
  win_rows <- split(seq_len(nrow(src)), src$win)
  M <- as.matrix(src[, ..axis_cols])

  pick <- sample.int(length(win_rows), n_needed, replace = TRUE)
  rotated <- lapply(pick, function(p) {
    axis  <- if (is.null(rot_axis)) rnorm(3) else rot_axis
    theta <- runif(1, -max_angle, max_angle) * pi / 180
    M[win_rows[[p]], , drop = FALSE] %*% t(rot_mat(axis, theta))
  })
  synth_raw <- as.data.table(do.call(rbind, rotated))
  setnames(synth_raw, axis_cols)
  synth_raw[, `:=`(ID = "Synth", Activity = target_class,
                   Time = as.POSIXct("2000-01-01", tz = "UTC") + (seq_len(.N) - 1) / Hz)]

  process_features_per_chunk(synth_raw, features_type = c("timeseries", "statistical"),
                             window_length = window_s, sample_rate = Hz, overlap_percent = 0,
                             available_axes = axis_cols)
}

smote_minority <- function(feature_data, metadata_cols, target_class, n_needed, k = 5) {
  #' Native SMOTE on every numeric feature column 
  fc <- feature_cols_of(feature_data, metadata_cols)
  X_all <- as.matrix(feature_data[, ..fc])
  X_min <- as.matrix(feature_data[feature_data$Activity == target_class, ..fc])
  X_min <- X_min[stats::complete.cases(X_min), , drop = FALSE]
  n_min <- nrow(X_min)
  if (n_min < 2 || n_needed <= 0) return(NULL)

  s <- matrixStats::colSds(X_all, na.rm = TRUE); s[!is.finite(s) | s == 0] <- 1
  Z <- sweep(X_min, 2, s, "/")
  k_use <- min(k, n_min - 1)

  base_i <- sample.int(n_min, n_needed, replace = TRUE)
  # neighbours only for the rows actually used (keeps memory small when n_min is large)
  uniq <- unique(base_i)
  nn <- vector("list", n_min)
  for (i in uniq) {
    d <- colSums((t(Z) - Z[i, ])^2)
    d[i] <- Inf
    nn[[i]] <- order(d)[seq_len(k_use)]
  }
  nb_i <- vapply(base_i, function(i) nn[[i]][sample.int(k_use, 1)], integer(1))
  u <- runif(n_needed)
  synth <- X_min[base_i, , drop = FALSE] + u * (X_min[nb_i, , drop = FALSE] - X_min[base_i, , drop = FALSE])

  out <- as.data.table(synth)
  out[, `:=`(Activity = target_class, ID = "Synth", Time = as.POSIXct(NA))]
  out
}

window_warp_bout <- function(bout, signal_cols,
                             warp_range = c(0.8, 1.2),
                             window_range = c(0.2, 0.5)) {
  #' Apply local window warping to a continuous accelerometer bout.
  #' warp_range: temporal compression/stretching factor
  #' window_range: proportion of bout to warp
  #' NOTE (I need to connsider this): for long bouts only 20-50% of the bout
  #' is warped, so most windows cut from a warped bout are copies of real windows.
  n <- nrow(bout)
  if (n < 10) return(NULL)

  window_length <- sample(max(3, floor(n * window_range[1])):max(3, floor(n * window_range[2])), 1)
  window_length <- min(window_length, n)
  start <- sample(seq_len(n - window_length + 1), 1)
  end <- start + window_length - 1

  factor <- runif(1, warp_range[1], warp_range[2])
  new_length <- max(2, round(window_length * factor))
  warped <- copy(bout)

  for (col in signal_cols) {
    signal <- bout[[col]]
    warped_segment <- approx(x = seq_len(window_length), y = signal[start:end],
                             xout = seq(1, window_length, length.out = new_length))$y
    # FIX: signal[(end + 1):n] returned signal[n + 1] = NA (and repeated signal[n]) when the
    # warped window reached the end of the bout
    tail_part <- if (end < n) signal[(end + 1):n] else numeric(0)
    modified <- c(signal[seq_len(start - 1)], warped_segment, tail_part)
    warped[[col]] <- approx(x = seq_along(modified), y = modified,
                            xout = seq(1, length(modified), length.out = n))$y
  }
  warped
}

warp_minority <- function(raw_data, target_class, n_needed, Hz, window_setting = 1,
                          warp_range = c(0.8, 1.2), window_range = c(0.2, 0.5),
                          axis_cols = c("X", "Y", "Z"), max_tries = 20) {

  if (n_needed <= 0) return(NULL)
  spw <- as.integer(window_setting * Hz)
  data <- add_segments(raw_data)
  data[, run := cumsum(Activity != shift(Activity, fill = "") | segment != shift(segment, fill = -1L))]
  tgt <- data[Activity == target_class]
  bouts <- split(tgt, by = "run")
  bouts <- Filter(function(x) nrow(x) >= max(10, spw), bouts)
  if (length(bouts) == 0) return(NULL)

  out <- list(); n_made <- 0L; tries <- 0L
  while (n_made < n_needed && tries < max_tries) {
    tries <- tries + 1L
    picks <- sample.int(length(bouts), max(1L, n_needed - n_made), replace = TRUE)
    for (p in picks) {
      w <- window_warp_bout(bouts[[p]], signal_cols = axis_cols, warp_range = warp_range, window_range = window_range)
      if (is.null(w)) next
      f <- process_features_per_chunk(w, features_type = c("timeseries", "statistical"),
                                      window_length = window_setting, sample_rate = Hz,
                                      overlap_percent = 0, available_axes = axis_cols)
      if (nrow(f) == 0) next
      out[[length(out) + 1L]] <- f
      n_made <- n_made + nrow(f)
      if (n_made >= n_needed) break
    }
  }
  res <- rbindlist(out, fill = TRUE)
  if (nrow(res) == 0) return(NULL)
  res[, `:=`(Activity = target_class, ID = "Synth")]
  res
}


# main wrapper ------------------------------------------------------------
boost_training_data <- function(raw_data, metadata_cols, target_class, target_count, method, Hz,
                                window_setting = 1, fill_shortfall = TRUE, oracle_pool = NULL,
                                smote_min_n = 10){
  #' Boost the target class in the training data back up to target_count windows.
  #' raw_data: raw training data (already subsampled)
  #' target_count: windows of the target class wanted after boosting
  #' method: Nothing | Weighted | Oversample | Overlap<pct> | RandomNoise | Rotation | SMOTE |
  #'         Warp | Oracle | LabelNoise
  #' fill_shortfall: top up a method that can't make enough distinct windows (see fit_to_count)
  #' oracle_pool: feature rows of real held-back target windows (Oracle only)
  #' Returns list(boosted_data, synth_features, info); boosted_data is NULL when the method
  #' could not run, and info$status says why (the wrapper records it as an NA result).

  feature_data <- generate_features_master(raw_data, sample_rate = Hz, overlap_setting = 0, window_setting = window_setting)
  have <- sum(feature_data$Activity == target_class)
  n_needed <- max(0L, as.integer(target_count - have))
  info <- list(have = have, n_needed = n_needed, n_candidates = 0L, n_synth_unique = 0L, n_synth = 0L, status = "ok")

  candidates <- NULL
  if (method %in% c("Nothing", "Weighted")) {
    # no synthetic data
  } else if (method %in% c("Oversample")) {
    candidates <- oversample_minority(feature_data, target_class, n_needed)
  } else if (grepl("Overlap", method, fixed = TRUE)) {
    overlap_percent <- as.numeric(gsub("Overlap", "", method))
    candidates <- overlap_minority(raw_data, Hz, target_class, window_setting, overlap_percent)
  } else if (method == "RandomNoise") {
    candidates <- noise_minority(feature_data, metadata_cols, target_class, n_needed)
  } else if (method == "Rotation") {
    candidates <- rotation_minority(raw_data, target_class, n_needed, Hz, window_setting, max_angle = 5)
  } else if (method == "SMOTE") {
    if (have < smote_min_n) {
      message("Too few samples for smote")
      info$status <- "too_few_for_SMOTE"
      return(list(boosted_data = NULL, synth_features = NULL, info = info))
    }
    candidates <- smote_minority(feature_data, metadata_cols, target_class, n_needed, k = 5)
  } else if (method == "Warp") {
    candidates <- warp_minority(raw_data, target_class, n_needed, Hz, window_setting, warp_range = c(0.8, 1.2))
  } else if (method == "Oracle") {
    candidates <- oracle_pool
  } else if (method == "LabelNoise") {
    others <- feature_data[feature_data$Activity != target_class]
    if (nrow(others) > 0 && n_needed > 0) {
      candidates <- others[sample.int(nrow(others), min(n_needed, nrow(others)))]
      candidates[, Activity := target_class]
    }
  } else {
    stop("Unknown method: ", method)
  }

  info$n_candidates <- if (is.null(candidates)) 0L else nrow(candidates)
  fitted <- fit_to_count(candidates, n_needed, fill_shortfall)
  synth_features <- fitted$rows
  if (!is.null(synth_features)) synth_features[, ID := "Synth"]
  info$n_synth_unique <- fitted$n_unique
  info$n_synth <- if (is.null(synth_features)) 0L else nrow(synth_features)
  if (!method %in% c("Nothing", "Weighted") && n_needed > 0 && info$n_synth == 0) info$status <- "no_synthetic_rows"

  boosted_data <- rbindlist(list(feature_data, synth_features), use.names = TRUE, fill = TRUE)

  return(list(boosted_data = boosted_data, synth_features = synth_features, info = info))
}
