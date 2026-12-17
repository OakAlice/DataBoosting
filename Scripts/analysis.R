# Augmentation analysis ----------------------------------------------------
# Research question:
# Which augmentation methods best recover original classification
# performance at different retained-data proportions and class prevalences?

# FIX: Warp was missing here, so its rows became NA when method was made a factor
boost_methods <- c(
  "Baseline",
  "BaselineWeighted",
  "Nothing",
  "Weighted",
  "Oversample",
  "Overlap50",
  "Overlap90",
  "RandomNoise",
  "Rotation",
  "SMOTE",
  "Warp",
  "Oracle",     # positive control, only present if it was run
  "LabelNoise"  # negative control, only present if it was run
  )

pd = position_dodge(width = 0.5)

# Load in and prepare the data --------------------------------------------
files <- list.files(
  file.path("Output"),
  recursive = TRUE,
  full.names = TRUE
)
files <- files[grepl("Trials|Baseline_performance\\.csv$", files)]

all_rows <- rbindlist(lapply(files, fread), fill = TRUE) %>%
  as_tibble()
if (!"status" %in% names(all_rows)) all_rows$status <- "ok" # results from the old scripts
# NEW: a fold with no test windows of the target gives F1 = 0 for EVERY method (compute_metrics
# turns NA into 0), which shows up as fake ties. Mark those cells as not testable.
if ("n_target_test" %in% names(all_rows)) {
  all_rows <- all_rows %>%
    mutate(status = if_else(!is.na(n_target_test) & n_target_test == 0, "target_absent_from_test", status),
           F1 = if_else(status == "target_absent_from_test", NA_real_, F1))
}

# NEW: skipped runs are now saved as rows with F1 = NA and a status. Count them per method and
# cut, because a method that skips more often is averaged over an easier set of cases.
skipped_summary <- all_rows %>%
  filter(!method %in% c("Baseline", "BaselineWeighted"), Activity == Behaviour) %>%
  count(method, prop, status) %>%
  pivot_wider(names_from = status, values_from = n, values_fill = 0)
print(skipped_summary, n = Inf)

results <- all_rows %>%
  filter(method %in% c("Baseline", "BaselineWeighted") | Activity == Behaviour) %>% # just the targets
  select(method, Species, Behaviour, train_prev, F1, prop, fold, replicate, status) %>%
  filter(!replicate %in% c(2, 3, 4, 5)) %>%
  select(-replicate)

# NEW: only compare cells where EVERY method ran, otherwise methods are averaged over
# different sets of species x behaviour x cut x fold. Set to FALSE to keep all rows.
complete_cells_only <- TRUE
if (complete_cells_only) {
  trial_methods <- setdiff(intersect(boost_methods, unique(results$method)), c("Baseline", "BaselineWeighted"))
  ok_cells <- results %>%
    filter(method %in% trial_methods) %>%
    group_by(Species, Behaviour, prop, fold) %>%
    summarise(all_ok = all(!is.na(F1)) & n_distinct(method) == length(trial_methods), .groups = "drop") %>%
    filter(all_ok) %>% select(-all_ok)
  results <- bind_rows(
    results %>% filter(method %in% c("Baseline", "BaselineWeighted")),
    results %>% filter(!method %in% c("Baseline", "BaselineWeighted")) %>%
      semi_join(ok_cells, by = c("Species", "Behaviour", "prop", "fold"))
  )
}
results <- results %>% filter(!is.na(F1))

prev_results <- results %>% 
  filter(method == "Baseline") 
prev_plot <- ggplot(prev_results, aes(x = train_prev, y = F1)) + 
  geom_point(size = 3, colour = "darkslategrey") + 
  stat_smooth(
    method = "nls",
    formula = y ~ a - b * exp(-c * x),
    method.args = list(
      start = list(
        a = max(prev_results$F1),
        b = max(prev_results$F1) - min(prev_results$F1),
        c = 5
      )
    ),
    se = FALSE,
    colour = "coral", linewidth = 1
  ) +
  my_theme() + 
  labs(x = "Prevalence in training data", y = "F1")
ggsave("Manuscript/Figures/Prevalance_F1_plot.png", prev_plot)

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
    prop = factor(prop, levels = unique(c(sort(suppressWarnings(as.numeric(unique(prop[!prop %in% c("Baseline", "BaselineWeighted")])))), "Baseline", "BaselineWeighted"))),
    Behaviour = factor(Behaviour),
    species = factor(Species)
  ) 




# How much data is needed (no aug, just downsamp) ---------------------------
nothing <- full %>% 
  dplyr::filter(method == "Nothing") %>%
  group_by(prop) %>%  #species, Behaviour, 
  summarise(
    n = n(),
    mean_F1 = mean(F1, na.rm = TRUE),
    sd = sd(F1, na.rm = TRUE),
    se = sd / sqrt(n),
    .groups = "drop"
  ) 

nothing_performance_plot <- ggplot(nothing, 
       aes(x = prop, y = mean_F1)) +#, colour = Behaviour, group = Behaviour)) +
  geom_point(size = 3) +
  geom_errorbar(
    aes(ymin = mean_F1 - 1.96 * se, ymax = mean_F1 + 1.96 * se),
    width = 0.1, linewidth = 1
  ) +
  geom_path(linewidth = 1) +
  scale_colour_manual(values = more_colours) +
  labs(
    x = "Windows retained",
    y = "F1 score"
  ) +
  my_theme() #+ 
  #facet_wrap(~species)

ggsave("Manuscript/Figures/Nothing_Performance.png", nothing_performance_plot)


# recopvering performance -----------------------------------------------
prelim_recovery <- full %>%
  group_by(species, method, prop) %>%
  summarise(
    n = n(),
    mean_change = mean(change_baseline, na.rm = TRUE),
    sd = sd(change_baseline, na.rm = TRUE),
    se = sd / sqrt(n),
    .groups = "drop"
  )

recovery_plot_absolute <- ggplot(prelim_recovery, 
  aes(x = prop, y = mean_change, colour = method, group = method)) +
  geom_hline(yintercept = 0, linetype = "dashed") + # baseline
  # geom_line(data = ~ dplyr::filter(.x, !method %in% c("Nothing", "Baseline")), position = pd, linewidth = 0.75) +
  geom_point(data = ~ dplyr::filter(.x, !method %in% c("Nothing", "Baseline")), position = pd, size = 3) +
  geom_errorbar(
    data = ~ dplyr::filter(.x, !method %in% c("Nothing", "Baseline")),
    aes(ymin = mean_change - 1.96 * se, ymax = mean_change + 1.96 * se),
    width = 0.1, linewidth = 1, position = pd
  ) +
  geom_point(
    data = ~ dplyr::filter(.x, method == "Nothing"),
    aes(x = prop, y = mean_change),
    inherit.aes = FALSE, shape = 8, colour = "black", size = 4, position = pd
  ) +
  scale_colour_manual(values = methods_colours) +
  labs(
    x = "Windows retained",
    y = "Change in F1 relative to baseline"
  ) +
  my_theme() + 
  facet_wrap(~species)

ggsave("Manuscript/Figures/Recovery_Absolute.png", recovery_plot_absolute)


# Recovery abbpunting for the baselines ------------------------------------
means <- results |>
  summarise(F1 = mean(F1, na.rm = TRUE),
            .by = c(Species, Behaviour, method, prop))

keys <- c("Species", "Behaviour")

base <- means |>
  filter(method == "Baseline") |>
  select(all_of(keys), Baseline = F1)

nothing <- means |>
  filter(method == "Nothing") |>
  select(all_of(keys), prop, Nothing = F1)

scored <- means |>
  filter(!method %in% c("Baseline", "BaselineWeighted")) |>
  left_join(base, by = keys) |>
  left_join(nothing, by = c(keys, "prop")) |>
  mutate(gap = Baseline - Nothing,
         score = if_else(gap > 0.05, (F1 - Nothing) / gap, NA_real_))

scored_summary <- scored %>%
  group_by(prop, method) %>% 
  summarise(n = n(),
            mean_score = mean(score, na.rm = TRUE),
            sd = sd(score, na.rm = TRUE),
            se = sd / sqrt(n),
            .groups = "drop"
  )


recovery_plot_relative <- ggplot(scored_summary %>% dplyr::filter(!method == "Nothing"), 
       aes(x = prop, y = mean_score, colour = method)) + 
  geom_point(position = pd, size = 3) +
  geom_errorbar(
    aes(ymin = mean_score - 1.96 * se, ymax = mean_score + 1.96 * se),
    width = 0.1, linewidth = 1, position = pd
  ) +
  geom_hline(yintercept = 0, linetype = "dashed") + # nothing
  geom_hline(yintercept = 1, linetype = "dashed") + # baseline
  scale_colour_manual(values = methods_colours) +
  labs(
    x = "Windows retained",
    y = "Relative F1 recovery\n(0 = Nothing, 1 = Baseline)",
    colour = "Method"
  ) +
  my_theme()

ggsave("Manuscript/Figures/Recovery_Relative.png", recovery_plot_relative)



# Jaime, pull that up -----------------------------------------------------
# Reusing the code that Dave wrote with me last time
df <- scored %>%
  dplyr::filter(method != "Baseline", !is.na(score)) %>%
  mutate(method = relevel(factor(method), ref = "Nothing"),
         prop = factor(prop),
         run = interaction(Species, Behaviour, prop, drop = TRUE))


df1 <- filter(df, !method %in% c("Baseline", "Nothing")) %>%  
  mutate(method = fct_drop(method)) 

m1 <- glmmTMB(score ~ method + (1|Species/run), data = df1)
# summary(m1) # this is relative to one of the methods
m1.2 <- update(m1, ~. -1) #*** the `-1` removes the intercept
summary(m1.2)

emmeans::emmeans(m1.2, pairwise ~ method)

# DHARMa::simulateResiduals(m1.2, plot = TRUE)

group_preds <- predictions(m1.2,
                           re.form = NA) %>%   # Includes fixed + random effects
  as_tibble()

overall_plot <- ggplot(group_preds,
                       aes(x = method,
                           y = estimate,
                           colour = method)) +
  geom_errorbar(aes(ymin = conf.low,
                    ymax = conf.high),
                width = .05, linewidth = 1) +
  geom_point(size = 5) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "darkslategrey") +
  geom_hline(yintercept = 1, linetype = "dashed" , colour = "darkslategrey") +
  labs(x = "Method",
       y = "Estimated F1 recovery\n(0 = Nothing, 1 = Baseline)") +
  my_theme() +
  scale_colour_manual(values = methods_colours) +
  theme(legend.position = "none")

overall_plot
ggsave("Manuscript/Figures/Overall_Effects.png", overall_plot)

