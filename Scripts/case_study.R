# In this case study I will try to salvage the minority class in real data --------

species <- "Gaschk_Quoll"
chosen_ID <- c("Wolfram", "Moon", "Snowshoe", "Grapes")

# Generate case study data -----------------------------------------------
if(!file.exists(file.path("CaseStudy", species, "Feature_labelled_data.csv"))){
  labelled_data <- fread(file.path("CaseStudy", species, "Formatted_labelled_data.csv"))
  
  # relabel this data to ecologically relevant grouped classes
  # plotTraceExamples(behaviours = c("Walking", "Running"), # unique(labelled_data$Activity),
  #                   data = labelled_data, individuals = 10, n_samples = 400, n_col =1)
  
  labelled_data <- labelled_data %>%
    mutate(
      Activity = case_when(
        Activity %in% c("Walking", "Vig Walking") ~ "Walking",
        Activity %in% c("Gallop", "Bounds") ~ "Running",
        Activity %in% c("Sitting", "Lying/Resting") ~ "Stationary",
        TRUE ~ Activity
      )
    )
  
  feature_data <- generate_features_master(labelled_data, sample_rate = 50, overlap_setting = 0, window_setting = 2)
  feature_data <- feature_data$features
  fwrite(feature_data, file.path("CaseStudy", species, "Feature_labelled_data.csv"))
} else {
  labelled_data <- fread(file.path("CaseStudy", species, "Formatted_labelled_data.csv"))
  feature_data <- fread(file.path("CaseStudy", species, "Feature_labelled_data.csv"))
}

# Prepare the unlabelled data ---------------------------------------------
if (!file.exists(file.path("CaseStudy", species, "Feature_unlabelled_data.csv"))){
  unlabelled_data <- fread(file.path("CaseStudy", species, "Formatted_unlabelled_data.csv"))
  unlab_feature_data <- generate_features_master(unlabelled_data, sample_rate = 50, overlap_setting = 0, window_setting = 2)
  unlab_feature_data <- unlab_feature_data$features
  fwrite(unlab_feature_data, file.path("CaseStudy", species, "Feature_unlabelled_data.csv"))
} else {
  unlab_feature_data <- fread(file.path("CaseStudy", species, "Feature_unlabelled_data.csv"))
}
# unlab_feature_data <- unlab_feature_data %>% dplyr::filter(ID %in% chosen_ID)

# Explore the minority class ----------------------------------------------
class_counts <- feature_data %>% dplyr::count(ID, Activity)
class_count_plot <- ggplot(class_counts, aes(x = Activity, y = n, fill = as.factor(ID))) +
  geom_col(position = "stack") +
  labs(x = NULL, y = "Count", fill = "ID") +
  my_theme() + 
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
ggsave(file.path("CaseStudy", species, "Class_counts.png"), class_count_plot)

# choose the class to detect
minority_class <- "Walking"
target_count <- feature_data %>% dplyr::filter(Activity %in% minority_class) %>% dplyr::count(Activity) %>% pull(n)

# Create the datasets to be used ------------------------------------------
# 1. All the walking data
all_data <- feature_data

# 2. Subsample to make it rare (going to quarter it)
walking_subsampled <- feature_data %>% dplyr::filter(Activity == minority_class) %>% 
  group_by(ID) %>% arrange(Time) %>% slice_head(prop = 0.10) %>% # chose chronologicval not random to mimic just seeing it less frequently
  ungroup()
subsampled_data <- bind_rows(
  feature_data %>% filter(Activity != minority_class),
  walking_subsampled
)

# 3. Reaugment it to increase back up to original count
walking_subsampled_raw <- labelled_data %>% dplyr::filter(Activity == minority_class) %>% 
  group_by(ID) %>% arrange(Time) %>% slice_head(prop = 0.10) %>% # chose chronologicval not random to mimic just seeing it less frequently
  ungroup()
subsampled_raw <- bind_rows(
  labelled_data %>% filter(Activity != minority_class),
  walking_subsampled_raw
)
# overlap
overlap_data <- boost_training_data(
  raw_data = subsampled_raw,
  feature_data = subsampled_data,
  metadata_cols, 
  target_class = minority_class, 
  target_count = target_count,
  method = "Overlap90",
  Hz = 50
)
overlap_data <- overlap_data$boosted_data

# SMOTE
SMOTE_data <- boost_training_data(
  raw_data = subsampled_raw,
  feature_data = subsampled_data,
  metadata_cols, 
  target_class = minority_class, 
  target_count = target_count,
  method = "SMOTE_between",
  Hz = 50
)
SMOTE_data <- SMOTE_data$boosted_data

# make a dictionary
data_dict <- list("Original" = all_data,
                  "Nothing" = subsampled_data,
                  "Overlap" = overlap_data#,
                  #"SMOTE_between" = SMOTE_data
                  )

# Build models from each of them ------------------------------------------
for (method in c("Original", "Nothing", "Overlap" )){ #}, "SMOTE_between")){
  print(method)
  
  # extract
  data <- data_dict[[method]]
  
  # tune
  output <- design_build_RF(data = data, weighted = FALSE, metadata_cols, hyperparameters = "default")
  saveRDS(output$RF_model, file.path("CaseStudy", species, paste0(method, "_model.rds")))
  
  # apply to the unlabelled data
  predictions <- predict(output$RF_model, data = unlab_feature_data)
  probabilities <- predictions$predictions
  predicted_classes <- factor(colnames(probabilities)[max.col(probabilities, ties.method = "first")],
                              levels = colnames(probabilities))
  metadata <- unlab_feature_data[, c("ID", "Time")]
  metadata <- cbind(metadata, predicted_classes)
  
  fwrite(metadata, file.path("CaseStudy", species, paste0(method, "_predictions.csv")))
}





# Compare the results -----------------------------------------------------

# Make behavioural budgets with the three methods
prediction_files <- list.files(paste0("CaseStudy/", species), pattern = "_predictions.csv", full.names = TRUE, recursive = TRUE)
predictions <- lapply(prediction_files, function(x){
  fread(x) %>% mutate(method = str_split(basename(x), "_", simplify = TRUE)[1])
})
# select a specific portion of the data to zoom in on
predictions <- bind_rows(predictions) %>%
  mutate(Date = as.Date(Time)) %>%
  select(-Date)


# define the colours specially so the non targets are desaturated
more_colours <- c(
  "firebrick3", "sienna3", "tomato", "coral", "darkorange2", "tan2", "goldenrod3", "yellow", 
   "rosybrown1", "lightpink1", "mistyrose3", "thistle", "lavender",
  "cornflowerblue")
class_levels <- sort(unique(predictions$predicted_classes)) 
named_cols <- setNames(more_colours[seq_along(class_levels)], class_levels)
make_cols <- function(all_cols, minority_class, amount = 0.7, lighten = 0.3) {
  dull <- desaturate(lighten(all_cols, lighten), amount)  # muted, paler
  names(dull) <- names(all_cols)
  dull[minority_class] <- all_cols[minority_class]
  dull
}
cols <- make_cols(named_cols, minority_class)

# make the plots averaged over days and IDs
budget <- bind_rows(predictions) %>%
  mutate(
    date = as.Date(Time),
    tod  = format(floor_date(Time, "30 minutes"), "%H:%M")
  ) %>%
  dplyr::count(method, ID, date, tod, predicted_classes) %>%
  complete(nesting(method, ID, date, tod), predicted_classes, fill = list(n = 0)) %>%
  group_by(method, ID, date, tod) %>%
  mutate(prop = n / sum(n)) %>%
  group_by(method, tod, predicted_classes) %>%
  summarise(prop = mean(prop), .groups = "drop") %>%
  mutate(tod = as.POSIXct(tod, format = "%H:%M", tz = "UTC"))

ggplot(budget, aes(x = tod, y = prop, fill = predicted_classes)) +
  geom_col(position = "stack", width = 30 * 60) +
  scale_fill_manual(values = cols) +
  scale_x_datetime(date_labels = "%H:%M", date_breaks = "3 hours") +
  labs(x = "Time of day", y = "Mean proportion", fill = "Activity") +
  my_theme() +
  facet_wrap(~method)


# compare the conditions
walking_budget <- budget %>% dplyr::filter(predicted_classes == "Walking")
ggplot(walking_budget, aes(x = bins, y = n, fill = method)) +
  geom_col() + 
  labs(x = NULL, y = "Count", fill = "Activity") +
  scale_fill_manual(values = more_colours) + 
  my_theme() + 
  facet_wrap(~method)
  







class_counts <- rbindlist(lapply(names(data_dict), function(method) {
  data_dict[[method]] %>%
    dplyr::count(Activity) %>%
    mutate(Method = method)
}))

ggplot(class_counts, aes(x = Activity, y = n, fill = Method)) +
  geom_col(position = "dodge") +
  theme_bw()

for (method in names(data_dict)) {
  
  data <- data_dict[[method]]
  
  cat("\n", method, "\n")
  print(table(data$Activity, useNA = "always"))
  print(levels(data$Activity))
  print(unique(data$Activity))
}






# Calculate continuous walking bout durations ----------------------------
walking_bouts <- predictions %>%
  arrange(method, ID, Time) %>%
  group_by(method, ID) %>%
  mutate(
    bout = data.table::rleid(predicted_classes)
  ) %>%
  group_by(method, ID, bout, predicted_classes) %>%
  summarise(
    start = min(Time),
    end = max(Time),
    duration = as.numeric(difftime(end, start, units = "secs")) + 2,
    .groups = "drop"
  ) %>%
  filter(predicted_classes == "Walking")

# Compare walking bout durations -----------------------------------------
ggplot(walking_bouts, aes(x = method, y = duration, fill = method)) +
  geom_boxplot(alpha = 0.7, outlier.shape = NA) +
  geom_jitter(width = 0.15, alpha = 0.5) +
  labs(
    x = NULL,
    y = "Continuous walking bout duration (seconds)"
  ) +
  scale_fill_manual(values = more_colours) +
  my_theme()
