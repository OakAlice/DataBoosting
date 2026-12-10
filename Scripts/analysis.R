# Augmentation analysis ----------------------------------------------------
# Research question:
# Which augmentation methods best recover original classification
# performance at different retained-data proportions and class prevalences?

boost_methods <- c(
  "Baseline",
  "Nothing",
  "Weighted",
  "Oversample",
  "Overlap50",
  "Overlap90",
  "RandomNoise",
  "Rotation",
  "SMOTE"
  )


# Load in and prepare the data --------------------------------------------
files <- list.files(
  file.path("Output"),
  recursive = TRUE,
  full.names = TRUE
)
files <- files[grepl("Trials|Baseline_performance\\.csv$", files)]

results <- rbindlist(lapply(files, fread), fill = TRUE) %>%
  as_tibble() %>%
  filter(method == "Baseline" | Activity == Behaviour) %>% # just the targets
  select(method, Species, Behaviour, Prevalence, F1, prop, fold, replicate) %>% # keeping it simple for now
  filter(!replicate %in% c(2, 3, 4, 5)) %>%
  select(-replicate)


# BASELINES ----------------------------------------------------------------
# original performance prior to subsampling
baseline <- results %>%
  filter(method == "Baseline") %>%
  select(Species, Behaviour, fold, baseline_F1 = F1)
# Downsampled, but unaugmented performance
nothing <- results %>%
  filter(method == "Nothing") %>%
  select(Species, Behaviour, fold, prop, nothing_F1 = F1)

# COMBINE DATA ------------------------------------------------------------
# Match each augmentation result to its original baseline and corresponding Nothing result

full <- results %>%
  left_join(
    baseline,
    by = c("Species", "Behaviour", "fold"),
    relationship = "many-to-one"
  ) %>%
  left_join(
    nothing,
    by = c("Species", "Behaviour", "fold", "prop"),
    relationship = "many-to-one"
  ) %>%
  mutate(
    change_baseline = F1 - baseline_F1, # recovery of original performance
    change_nothing = F1 - nothing_F1, # improvement attributable to augmentation
    
    # Factors for analysis
    method = factor(method, levels = boost_methods),
    prop = factor(prop, levels = sort(unique(prop))),
    Behaviour = factor(Behaviour),
    Species = factor(Species),
    
    log_prev = log(Prevalence)
  ) 


# Visualise quickly -----------------------------------------------------
# recopvering performance -----------------------------------------------
prelim_recovery <- full %>%
  group_by(method, prop) %>%
  summarise(
    n = n(),
    mean_change = mean(change_baseline, na.rm = TRUE),
    sd = sd(change_baseline, na.rm = TRUE),
    se = sd / sqrt(n),
    .groups = "drop"
  )

ggplot(prelim_recovery, 
  aes(x = prop, y = mean_change, colour = method, group = method)) +
  geom_hline(yintercept = 0, linetype = "dashed") + # baseline
  geom_line(data = ~ dplyr::filter(.x, !method %in% c("Nothing", "Baseline")), linewidth = 0.75) +
  geom_point(data = ~ dplyr::filter(.x, !method %in% c("Nothing", "Baseline")), size = 3) +
  geom_errorbar(
    data = ~ dplyr::filter(.x, !method %in% c("Nothing", "Baseline")),
    aes(
      ymin = mean_change - 1.96 * se,
      ymax = mean_change + 1.96 * se
    ),
    width = 0.1, linewidth = 1
  ) +
  geom_point(
    data = ~ dplyr::filter(.x, method == "Nothing"),
    aes(x = prop, y = mean_change),
    inherit.aes = FALSE, shape = 8, colour = "black", size = 4
  ) +
  scale_colour_manual(values = methods_colours) +
  labs(
    x = "Windows retained",
    y = "Change in F1 relative to baseline"
  ) +
  my_theme()

# and performance over nothing -------------------------------------------
prelim_improve <- full %>%
  group_by(method, prop) %>%
  summarise(
    n = n(),
    mean_change = mean(change_nothing, na.rm = TRUE),
    sd = sd(change_nothing, na.rm = TRUE),
    se = sd / sqrt(n),
    .groups = "drop"
  ) %>%
  filter(!method == "Baseline")

ggplot(prelim_improve, 
       aes(x = prop, y = mean_change, colour = method, group = method)) +
  geom_hline(yintercept = 0, linetype = "dashed") + # baseline
  geom_line(data = ~ dplyr::filter(.x, method != "Nothing"), linewidth = 0.75) +
  geom_point(
    data = ~ dplyr::filter(.x, method != "Nothing"),
    size = 3
  ) +
  geom_errorbar(
    data = ~ dplyr::filter(.x, method != "Nothing"),
    aes(
      ymin = mean_change - 1.96 * se,
      ymax = mean_change + 1.96 * se
    ),
    width = 0.1, linewidth = 1
  ) +
  geom_point(
    data = ~ dplyr::filter(.x, method == "Nothing"),
    aes(x = prop, y = mean_change),
    inherit.aes = FALSE, shape = 8, colour = "black", size = 4
  ) +
  scale_colour_manual(values = methods_colours) +
  labs(
    x = "Windows retained",
    y = "Change in F1 relative to no augmentation"
  ) +
  my_theme()
