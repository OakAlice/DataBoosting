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
  "SMOTE",
  "Warp",
  "RotateWarp"
  )

pd = position_dodge(width = 0.5)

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
  select(method, Species, Behaviour, train_prev, F1, Precision, Recall, Norm_AUC_PR, prop, fold, replicate) %>% # keeping it simple for now
  filter(!replicate %in% c(2, 3, 4, 5)) %>%
  select(-replicate)


results <- results %>% dplyr::filter(Species %in% c("Clemente_Impala", "Galea_Cat", "Gaschk_Quoll", "Kimber_Dingo", "Sparkes_Koala"))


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
  select(Species, Behaviour, fold, baseline_F1 = F1, baseline_Precision = Precision, baseline_Recall = Recall, baseline_AUC_PR = Norm_AUC_PR)
# Downsampled, but unaugmented performance
nothing <- results %>%
  filter(method == "Nothing") %>%
  select(Species, Behaviour, fold, prop, nothing_F1 = F1, nothing_Precision = Precision, nothing_Recall = Recall, nothing_AUC_PR = Norm_AUC_PR)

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
    change_F1_baseline = F1 - baseline_F1, # recovery of original performance
    change_F1_nothing = F1 - nothing_F1, # improvement attributable to augmentation
    
    change_precision_baseline = Precision - baseline_Precision,
    change_precision_nothing = Precision - nothing_Precision, 
    
    change_recall_baseline = Recall - baseline_Recall, 
    change_recall_nothing = Recall - nothing_Recall,
    
    change_PR_baseline = Norm_AUC_PR - baseline_AUC_PR,
    change_PR_nothing = Norm_AUC_PR - nothing_AUC_PR,
    
    # Factors for analysis
    method = factor(method, levels = boost_methods),
    prop = factor(prop, levels = sort(unique(prop))),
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
    se_F1 = sd / sqrt(n),
    
    mean_Precision = mean(Precision, na.rm = TRUE),
    sd = sd(Precision, na.rm = TRUE),
    se_Precision = sd / sqrt(n),
    
    mean_Recall = mean(Recall, na.rm = TRUE),
    sd = sd(Recall, na.rm = TRUE),
    se_Recall = sd / sqrt(n),
    
    mean_PR = mean(Norm_AUC_PR, na.rm = TRUE),
    sd = sd(Norm_AUC_PR, na.rm = TRUE),
    se_PR = sd / sqrt(n),
    
    .groups = "drop"
  ) 

nothing_performance_plot <- ggplot(nothing, 
       aes(x = prop, y = mean_F1)) +#, colour = Behaviour, group = Behaviour)) +
  geom_point(size = 3) +
  geom_errorbar(
    aes(ymin = mean_F1 - 1.96 * se_F1, ymax = mean_F1 + 1.96 * se_F1),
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
    across(
      starts_with("change_"),
      list(mean = ~ mean(.x, na.rm = TRUE),
           sd   = ~ sd(.x, na.rm = TRUE),
           se   = ~ sd(.x, na.rm = TRUE) / sqrt(sum(!is.na(.x)))),
      .names = "{.col}_{.fn}"
    ),
    .groups = "drop"
  )

recovery_plot_absolute <- ggplot(prelim_recovery, 
  aes(x = prop, y = change_F1_baseline_mean, colour = method, group = method)) +
  geom_hline(yintercept = 0, linetype = "dashed") + # baseline
  geom_point(data = ~ dplyr::filter(.x, !method %in% c("Nothing", "Baseline")), position = pd, size = 3) +
  geom_errorbar(
    data = ~ dplyr::filter(.x, !method %in% c("Nothing", "Baseline")),
    aes(ymin = change_F1_baseline_mean - 1.96 * change_F1_baseline_se, ymax = change_F1_baseline_mean + 1.96 * change_F1_baseline_se),
    width = 0.1, linewidth = 1, position = pd
  ) +
  geom_point(
    data = ~ dplyr::filter(.x, method == "Nothing"),
    aes(x = prop, y = change_F1_baseline_mean),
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
  filter(method != "Baseline") |>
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
  # dplyr::filter(prop %in% c(10, 100, 1000)) %>%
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



# Rankings ----------------------------------------------------------------
# Rank each behaviour by which was the best method and then see if any of them come out on top
rankings <- full %>%
  group_by(Species, Behaviour, prop, method) %>%
  summarise(change = mean(change_F1_nothing, na.rm = TRUE), .groups = "drop") %>%
  filter(!is.na(change)) %>%
  group_by(Species, Behaviour, prop) %>%
  filter(n_distinct(change) > 1) %>%   # drop cases where all methods tie
  mutate(rank = min_rank(desc(change))) %>%
  ungroup()

overall <- rankings %>%
  group_by(method) %>%
  summarise(mean_rank   = mean(rank),
            median_rank = median(rank),
            prop_best   = mean(rank == 1),
            worst_rank  = max(rank),
            n_cases     = n()) %>%
  arrange(mean_rank)

ranking_plot <- rankings %>%
  dplyr::count(method, rank) %>%
  group_by(method) %>%
  mutate(share = n / sum(n)) %>%
  ungroup() %>%
  mutate(method = factor(method, levels = rev(as.character(overall$method)))) %>%
  ggplot(aes(x = factor(rank), y = method, fill = share)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = scales::percent(share, accuracy = 1),
                colour = share > 0.5 * max(share)),
            size = 3, show.legend = FALSE) +
  scale_fill_viridis_c(labels = scales::percent) +
  scale_colour_manual(values = c("FALSE" = "white", "TRUE" = "black")) +
  labs(x = "Rank (1 = best)", y = NULL, fill = "Share of cases") +
  my_theme() +
  theme(panel.grid = element_blank())
ggsave("Manuscript/Figures/Rankings.png", ranking_plot)


