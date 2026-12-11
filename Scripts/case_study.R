# In this case study I will try to salvage the minority class in real data
# and then assess the efficacy by looking at ecological metrics

# Set up ------------------------------------------------------------------
species <- "Gaschk_Quoll"
sample_rate <- 50
minority_class <- "Walking"

# define the colours specially so the target (which happens to be the last beh) 
# is bright blue and the others are tan/brown
quoll_colours <- c(
  "firebrick3", "tomato", "coral", "darkorange2", "sandybrown",
  "burlywood2", "darksalmon", "rosybrown2", "lightpink1", "lavenderblush3",
  "cornflowerblue"
)

methods_colours <- c(
  "Baseline" = "grey4",
  "Nothing" = "darkslategrey",
  "Weighted" = "firebrick3",
  "Oversample" = "coral",
  "Overlap50" = "goldenrod2", 
  "Overlap" = "aquamarine3", 
  "RandomNoise" = "darkcyan", 
  "Rotation" = "powderblue", 
  "SMOTE" = "plum", 
  "Decomposition" = "rosybrown1", 
  "DTW" = "lavenderblush2"
)

# Generate case study data -----------------------------------------------
if(!file.exists(file.path("CaseStudy", species, "Feature_relabelled_data.csv"))){
  labelled_data <- fread(file.path("CaseStudy", species, "Formatted_labelled_data.csv"))
  
  # relabel this data to ecologically relevant grouped classes
  # plotTraceExamples(behaviours = c("Walking", "Running"), # unique(labelled_data$Activity),
  #                   data = labelled_data, individuals = 10, n_samples = 400, n_col =1)
  
  relabelled_data <- labelled_data %>%
    mutate(
      Activity = case_when(
        Activity %in% c("Walking", "Vig Walking") ~ "Walking",
        Activity %in% c("Gallop", "Bounds") ~ "Running",
        Activity %in% c("Sitting", "Lying/Resting") ~ "Stationary",
        TRUE ~ Activity
      )
    )
  fwrite(relabelled_data, file.path("CaseStudy", species, "Formatted_relabelled_data.csv"))
  
} else {
  labelled_data <- fread(file.path("CaseStudy", species, "Formatted_relabelled_data.csv"))
}

feature_data <- generate_features_master(labelled_data, sample_rate, overlap_setting = 0, window_setting =1)

# Prepare the unlabelled data ---------------------------------------------
if (!file.exists(file.path("CaseStudy", species, "Feature_unlabelled_data.csv"))){
  unlabelled_data <- fread(file.path("CaseStudy", species, "Formatted_unlabelled_data.csv"))
  unlab_feature_data <- generate_features_master(unlabelled_data, sample_rate = 50, overlap_setting = 0, window_setting = 2)
  unlab_feature_data <- unlab_feature_data$features
  fwrite(unlab_feature_data, file.path("CaseStudy", species, "Feature_unlabelled_data.csv"))
} else {
  unlab_feature_data <- fread(file.path("CaseStudy", species, "Feature_unlabelled_data.csv"))
}

# Explore the minority class ----------------------------------------------
class_counts <- labelled_data %>% dplyr::count(ID, Activity) %>% mutate(mins = (n/sample_rate)/60)
class_count_plot <- ggplot(class_counts, aes(x = Activity, y = n, fill = as.factor(ID))) +
  geom_col(position = "stack") +
  labs(x = NULL, y = "Count", fill = "ID") +
  my_theme() + 
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
ggsave(file.path("CaseStudy", species, "Class_counts.png"), class_count_plot)

# how much I will be re-augmenting it up to
target_count <- feature_data %>% dplyr::filter(Activity %in% minority_class) %>% dplyr::count(Activity) %>% pull(n)

# Create the datasets to be used ------------------------------------------
# 1. All the walking data (baseline)
all_data <- feature_data

# 2. Subsample to make it rare (going to take the first 10% of it)
walking_subsampled_raw <- labelled_data %>% dplyr::filter(Activity == minority_class) %>% 
  group_by(ID) %>% arrange(Time) %>% slice_head(prop = 0.10) %>% # chose chronologicval not random to mimic just seeing it less frequently
  ungroup()
subsampled_raw <- bind_rows(
  labelled_data %>% filter(Activity != minority_class),
  walking_subsampled_raw
)
subsampled_data <- generate_features_master(subsampled_raw, sample_rate, overlap_setting = 0, window_setting =1)

# 3. Reaugment it to increase back up to original count
# overlap
overlap_data <- boost_training_data(
  raw_data = subsampled_raw,
  metadata_cols, 
  target_class = minority_class, 
  target_count = target_count,
  method = "Overlap90",
  Hz = 50
)
overlap_data <- overlap_data$boosted_data

# Random Noise
noise_data <- boost_training_data(
  raw_data = subsampled_raw,
  metadata_cols, 
  target_class = minority_class, 
  target_count = target_count,
  method = "RandomNoise",
  Hz = 50
)
noise_data <- noise_data$boosted_data

# Rotation
rotation_data <- boost_training_data(
  raw_data = subsampled_raw,
  metadata_cols, 
  target_class = minority_class, 
  target_count = target_count,
  method = "Rotation",
  Hz = 50
)
rotation_data <- rotation_data$boosted_data

# SMOTE
SMOTE_data <- boost_training_data(
  raw_data = subsampled_raw,
  metadata_cols, 
  target_class = minority_class, 
  target_count = target_count,
  method = "SMOTE",
  Hz = 50
)
SMOTE_data <- SMOTE_data$boosted_data

# check
all_data %>% dplyr::count(Activity)
subsampled_data %>% dplyr::count(Activity)
overlap_data %>% dplyr::count(Activity)
SMOTE_data  %>% dplyr::count(Activity)

# make a dictionary
data_dict <- list("Original" = all_data,
                  "Nothing" = subsampled_data,
                  "Overlap" = overlap_data,
                  "SMOTE" = SMOTE_data
                  )

# Build models from each of them ------------------------------------------
for (method in c("Original", "Nothing", "Overlap" , "SMOTE")){ 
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
prediction_files <- list.files(paste0("CaseStudy/", species), pattern = "_predictions.csv", full.names = TRUE, recursive = TRUE)
predictions <- lapply(prediction_files, function(x){
  fread(x) %>% mutate(method = str_split(basename(x), "_", simplify = TRUE)[1])
})
# select a specific portion of the data to zoom in on
predictions <- bind_rows(predictions)

# Behavioural budget ------------------------------------------------------
# make the plots averaged over days and IDs
budget <- predictions %>%
  mutate(
    date = as.Date(Time),
    tod  = format(floor_date(Time, "1 hour"), "%H:%M")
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
  scale_fill_manual(values = quoll_colours) +
  scale_x_datetime(date_labels = "%H:%M", date_breaks = "3 hours") +
  labs(x = "Time of day", y = "Mean proportion", fill = "Activity") +
  my_theme() +
  facet_wrap(~method)

# compare the conditions
walking_budget <- budget %>% dplyr::filter(predicted_classes == "Walking")
ggplot(walking_budget, aes(x = tod, y = prop)) +
  geom_col(fill = "cornflowerblue") +
  facet_wrap(~method) +
  labs(x = NULL, y = "Proportion") +
  my_theme() +
  theme(legend.position = "none")






budget <- predictions %>%
  mutate(
    date = as.Date(Time),
    tod  = format(floor_date(Time, "1 hour"), "%H:%M")
  ) %>%
  dplyr::count(method, ID, date, tod, predicted_classes) %>%
  complete(nesting(method, ID, date, tod), predicted_classes, fill = list(n = 0)) %>%
  group_by(method, ID, date, tod) %>%
  mutate(prop = n / sum(n)) %>%
  group_by(method, ID, tod, predicted_classes) %>%
  summarise(prop = mean(prop), .groups = "drop") %>%
  mutate(tod = as.POSIXct(tod, format = "%H:%M", tz = "UTC"))


walk <- budget %>%
  ungroup() %>%
  tidyr::complete(tidyr::nesting(ID, method, tod), predicted_classes,
                  fill = list(prop = 0)) %>%   # zeros only where data exist
  dplyr::filter(predicted_classes == "Walking")

paired <- walk %>%
  dplyr::filter(method != "Original") %>%
  inner_join(walk %>% dplyr::filter(method == "Original") %>%
               dplyr::select(ID, tod, ref = prop),
             by = c("ID", "tod"))

per_id <- paired %>%
  group_by(method, ID) %>%
  summarise(
    bias    = mean(prop - ref),   # change in amount of walking
    overlap = sum(pmin(prop / sum(prop), ref / sum(ref))),   # shape: 1 = identical
    rho     = cor(prop, ref, method = "spearman"),
    .groups = "drop"
  )

per_id %>%
  group_by(method) %>%
  summarise(across(c(bias, overlap, rho),
                   list(median = ~median(.x, na.rm = TRUE),
                        min = ~min(.x, na.rm = TRUE),
                        max = ~max(.x, na.rm = TRUE))))

# where in the day do they differ?
ggplot(paired, aes(x = tod, y = prop - ref, colour = method, fill = method)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_smooth(span = 0.25, linewidth = 1) +
  scale_colour_manual(values = methods_colours) + 
  scale_fill_manual(values = methods_colours) + 
  scale_x_datetime(date_labels = "%H:%M", date_breaks = "3 hours") +
  labs(x = NULL, y = "Difference in proportion walking (method - original)") +
  my_theme()



  

# Rank ordering -----------------------------------------------------------
# which of the individuals does the most of the target behaviour
rankings <- predictions %>%
  group_by(method, ID) %>%
  summarise(mins = sum(predicted_classes %in% minority_class) / 60,   # keeps zeros
            .groups = "drop") %>%
  group_by(method) %>%
  mutate(rank = rank(-mins, ties.method = "average")) %>%   # 1 = most
  ungroup()

# bump chart: flat lines = rank preserved
ggplot(rankings, aes(x = method, y = rank, group = ID, colour = ID)) +
  geom_line(linewidth = 1, alpha = 0.5) +
  geom_point(size = 3) +
  scale_y_reverse() +
  scale_colour_manual(values = more_colours) + 
  labs(x = NULL, y = "Rank (1 = most target behaviour)") +
  my_theme()

# individuals x methods
wide <- rankings %>%
  tidyr::pivot_wider(id_cols = ID, names_from = method, values_from = mins)
mat <- as.matrix(wide[, -1])

# pairwise agreement
round(cor(mat, method = "kendall", use = "pairwise.complete.obs"), 2)

  
