# Functions to actually run the experiment --------------------------------
# figuring out the prevalance of each class...
prev_tbl <- function(x, nm, lv) {
  tibble(class = lv,
         !!nm := as.numeric(prop.table(table(factor(x$Activity, levels = lv)))))
}

find_optimal_hyperparameters <- function(species, settings, dat){
  
  if (!file.exists(file.path("Data", species, "Hyperparameters.csv"))){
    # this function is to find the hyperparameters once and then reuse them for everything going foreward
    
    # clean the data and make a single RF
    output <- design_build_RF(dat$features, type, metadata_cols)
    
    hpo <- tibble::enframe(output$hyperparameters, name = "parameter", value = "value")
    fwrite(hpo, file.path("Data", species, "Hyperparameters.csv"))
  } else {
    print("loading previously calculated hyperparameters")
    hpo <- fread(file.path("Data", species, "Hyperparameters.csv"))
  }
  
  return(hpo)
}

na_result_row <- function(target_class, reason) {
  #' NEW: a placeholder row for a run that could not be done, so skipped runs stay visible in
  #' the results (as NA) instead of silently disappearing, which biased method means towards
  #' the easy (large-cut, common-class) cases for methods that skip more often.
  data.table(Behaviour = target_class, class = target_class, F1 = NA_real_, status = reason)
}

run_one_trial <- function(selected_raw, test_features, target_class, target_count, method,
                          sample_rate, metadata_cols, hyperparameters, oracle_pool = NULL) {
  #' NEW: one boost -> fit -> test run. Returns the metrics table (all classes) plus
  #' diagnostics, or an NA row with the reason when a step could not run.
  boosted <- boost_training_data(raw_data = selected_raw, metadata_cols, target_class, target_count,
                                 method = method, Hz = sample_rate, oracle_pool = oracle_pool)
  info <- boosted$info
  if (is.null(boosted$boosted_data)) return(cbind(na_result_row(target_class, info$status), as.data.table(info[setdiff(names(info), "status")])))
  
  output <- design_build_RF(data = boosted$boosted_data, weighted = (method == "Weighted"),
                            metadata_cols, hyperparameters)
  if (is.null(output)) return(cbind(na_result_row(target_class, "model_failed"), as.data.table(info[setdiff(names(info), "status")])))
  
  metrics <- test_model(type = "multiclass", output$RF_model, test_data = test_features, metadata_cols)
  if (is.null(metrics)) return(cbind(na_result_row(target_class, "test_failed"), as.data.table(info[setdiff(names(info), "status")])))
  
  cc <- output$class_counts
  as.data.table(metrics$metrics)[, `:=`(
    class = as.character(Behaviour),
    status = info$status,
    have = info$have, n_needed = info$n_needed, n_candidates = info$n_candidates,
    n_synth_unique = info$n_synth_unique, n_synth = info$n_synth,
    n_target_in_model = if (target_class %in% names(cc)) as.integer(cc[[target_class]]) else 0L,
    n_train_in_model = sum(cc),
    n_target_test = sum(test_features$Activity == target_class)
  )]
}

run_subsampling_trials <- function(species, sample_rate, raw_data, feats, hyperparameters, metadata_cols,
                                   boost_methods, cut_conditions, k, n_reps = 10, ID_groups = NULL,
                                   target_classes = NULL){
  #' Wrapper function for trials downsampling and then augmenting the target class
  #' species: key name
  #' sample_rate (int): Sampling frequency
  #' raw_data: raw data; feats: features of ALL the raw data (used for testing and target_count)
  #' hyperparameters: settings for the model
  #' boost_methods: Augmentation methods to trial
  #' cut_conditions: how many target-class WINDOWS to retain
  #' k: fold replications (must be 2 or more)
  #' n_reps (int): number of subsampling replicates per fold
  #' ID_groups: FIX - the shared fold table (make_fold_table); built here only if missing
  #' target_classes: optional subset of classes to use as targets (default: all)
  #'
  #' FIX: the SAME retained subset is now used for every method within a fold x rep x cut x
  #' class (seeded from those indices), so methods differ only by the augmentation, not by
  #' which windows happened to be kept. Previously every method drew its own random subset,
  #' which adds noise that can swamp small method differences.
  #' [GUESS] Output is now one file per cut x method as before, but each row carries status and
  #' the count diagnostics (n_synth_unique, n_target_in_model, ...).
  
  if (is.null(ID_groups)) ID_groups <- make_fold_table(species, raw_data, k = k)
  stopifnot(max(ID_groups$group) == k)
  grid <- expand.grid(subsample = cut_conditions, method = boost_methods, stringsAsFactors = FALSE)
  out_dir <- file.path("Output", species, "Trials") 
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  classes <- if (is.null(target_classes)) sort(unique(raw_data$Activity)) else target_classes
  
  all_metrics <- vector("list", nrow(grid))
  for (j in seq_len(nrow(grid))) {
    message(species, " | ", grid$subsample[j], " | ", grid$method[j])
    
    path <- file.path(out_dir, paste0(grid$subsample[j], "_", grid$method[j], ".csv"))
    if (file.exists(path)){
      message("This combination has been completed")
      all_metrics[[j]] <- fread(path)
      next
    }
    
    beh_metrics <- vector("list", length(classes))
    names(beh_metrics) <- classes
    for (bi in seq_along(classes)){
      behaviour <- classes[bi]
      message(behaviour)
      target_class <- behaviour
      fold_metrics <- vector("list", k * n_reps)
      idx <- 0L
      for (f in seq_len(k)){
        test_IDs <- ID_groups$ID[ID_groups$group == f]
        test_features <- feats %>% dplyr::filter(ID %in% test_IDs)
        train_raw <- raw_data %>% dplyr::filter(!ID %in% test_IDs)
        train_feats <- feats %>% dplyr::filter(!ID %in% test_IDs)
        train_lab <- label_raw_windows(train_raw, sample_rate) # window grid, computed once per fold
        
        # what I will be augmenting up to (recovery to same level as full training set);
        # same window grid as subset_target_data, so the units now match
        target_count <- sum(train_feats$Activity == target_class)
        
        for (r in seq_len(n_reps)){
          message("rep: ", r)
          idx <- idx + 1L
          tag <- data.table(prop = grid$subsample[j], Species = species, Activity = behaviour,
                            fold = f, replicate = r, method = grid$method[j], target_count = target_count)
          
          set.seed(1e6 + 1e4 * bi + 100 * f + r + match(grid$subsample[j], cut_conditions) * 1e3)
          selected_raw <- subset_target_data(train = train_raw, cut = grid$subsample[j], target_class,
                                             sample_rate = sample_rate, lab = train_lab)
          if (is.null(selected_raw)) {
            fold_metrics[[idx]] <- cbind(na_result_row(target_class, "cut_larger_than_available"), tag)
            next
          }
          set.seed(2e6 + 1e4 * bi + 100 * f + r + match(grid$method[j], boost_methods) * 1e3)
          
          oracle_pool <- NULL
          if (grid$method[j] == "Oracle") { # real target windows that were dropped by the cut
            kept_starts <- generate_features_master(selected_raw, sample_rate, 0, 1)[Activity == target_class, .(ID, Time)]
            oracle_pool <- as.data.table(train_feats)[Activity == target_class][!kept_starts, on = c("ID", "Time")]
          }
          
          res <- run_one_trial(selected_raw, test_features, target_class, target_count, grid$method[j],
                               sample_rate, metadata_cols, hyperparameters, oracle_pool)
          fold_metrics[[idx]] <- cbind(res, tag)
        }
      }
      beh_metrics[[behaviour]] <- rbindlist(fold_metrics, fill = TRUE)
    }
    
    all_metrics[[j]] <- rbindlist(beh_metrics, fill = TRUE)
    tmp <- paste0(path, ".tmp")
    fwrite(all_metrics[[j]], tmp)
    file.rename(tmp, path)
  }
  
  rbindlist(all_metrics, fill = TRUE)
}


run_benchmarking_trials <- function(species, features, hyperparameters, metadata_cols, k = 3,
                                    ID_groups = NULL, raw_data = NULL){
  #' Baseline: all training data, no subsampling.
  #' FIX: uses the shared fold table (was make_ID_groups(features), which shuffled the IDs in a
  #' different order from the trials and so gave different folds).
  #' FIX: Baseline is now UNWEIGHTED, like Nothing and all the augmentation methods (it was
  #' weighted, so Baseline vs Nothing mixed the effect of data loss with the effect of class
  #' weighting). A weighted baseline is also saved, as method "BaselineWeighted", to compare
  #' with the Weighted method.
  
  out_dir <- file.path("Output", species)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  if (file.exists(file.path(out_dir, "Baseline_performance.csv"))) return(NULL)
  
  if (is.null(ID_groups)) ID_groups <- make_fold_table(species, if (is.null(raw_data)) features else raw_data, k = k)
  
  fold_metrics <- list()
  for (f in seq_len(k)){
    test_IDs <- ID_groups$ID[ID_groups$group == f]
    test_features <- features %>% dplyr::filter(ID %in% test_IDs)
    train <- features %>% dplyr::filter(!ID %in% test_IDs)
    lv <- sort(unique(as.character(c(train$Activity, test_features$Activity))))
    prev <- prev_tbl(train, "train_prev", lv) %>% left_join(prev_tbl(test_features, "test_prev", lv), by = "class")
    
    for (w in c(FALSE, TRUE)) {
      set.seed(3e6 + f)
      output <- design_build_RF(data = train, weighted = w, metadata_cols, hyperparameters)
      if (is.null(output)) next
      metrics <- test_model(type = "multiclass", output$RF_model, test_data = test_features, metadata_cols)
      if (is.null(metrics)) next
      m <- if (w) "BaselineWeighted" else "Baseline"
      fold_metrics[[length(fold_metrics) + 1]] <- metrics$metrics %>%
        mutate(class = as.character(Behaviour)) %>%
        left_join(prev, by = "class") %>%
        mutate(prop = m, Species = species, Activity = m, fold = f, replicate = NA,
               method = m, status = "ok")
    }
  }
  
  results <- rbindlist(fold_metrics, fill = TRUE)
  fwrite(results, file.path(out_dir, "Baseline_performance.csv"))
  return(NULL)
}
