# All the configirations and settings for this analysis -------------------
# learnt to do this from pranav's workflows. Way better than what I had before lol

pacman::p_load(
  tidyverse, 
  data.table,
  caret,
  future,
  future.apply,
  tsfeatures,
  rBayesianOptimization,
  ranger,
  smotefamily,
  dtwclust,
  matrixStats,
  uwot,
  cluster,
  glmmTMB,
  emmeans,
  marginaleffects,
  colorspace,
  vegan
)

# Plotting ----------------------------------------------------------------
my_theme <- function() {
  theme_minimal(base_size = 10, base_family = "serif") +
    theme(
      panel.border = element_rect(color = "black", linewidth = 1.5, fill = NA),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      plot.background  = element_rect(fill = "transparent", colour = NA),
      panel.background = element_rect(fill = "transparent", colour = NA),
      axis.line = element_line(color = "black"),
      axis.ticks = element_line(color = "black"),
      axis.title = element_text(size = 20),
      axis.text = element_text(size = 10) 
    )
}

more_colours <- c(
  "firebrick3", "tomato", "coral", "tan2", "goldenrod2", "khaki2", 
  "springgreen3", "seagreen", "darkcyan", "aquamarine3", "palegreen3",
  "skyblue4", "deepskyblue3", "cornflowerblue", "powderblue", "royalblue4", "slateblue2", "lightslateblue", "lightcyan4",
  "purple4", "orchid3", "plum", "thistle",
  "deeppink3", "hotpink", "lightpink1",
  "mistyrose3", "lavenderblush2", "seashell2"
)

methods_colours <- c(
  "Baseline" = "grey4",
  "Nothing" = "darkslategrey",
  "Weighted" = "firebrick3",
  "Oversample" = "coral",
  "Overlap50" = "goldenrod2", 
  "Overlap90" = "aquamarine3", 
  "RandomNoise" = "darkcyan", 
  "Rotation" = "powderblue", 
  "SMOTE" = "plum", 
  "Warp" = "slateblue2",              # FIX: Warp had no colour
  "BaselineWeighted" = "grey50",      # NEW: weighted baseline (compare with Weighted)
  "Oracle" = "black",                 # NEW: positive control (real held-back windows)
  "LabelNoise" = "deeppink3",         # NEW: negative control (other classes relabelled)
  "Decomposition" = "rosybrown1", 
  "DTW" = "lavenderblush2"
  )

# Functions -----------------------------------------------------------------
source("Scripts/helpers.R")
source("Scripts/choosing_target_class.R")
source("Scripts/experiment_wrappers.R")
source("Scripts/generate_features.R")
source("Scripts/boost_training_data.R")
source("Scripts/model_optimisation.R")
source("Scripts/performance_testing.R")
# source("Scripts/analysis.R")

# variables ----------------------------------------------------------------
set.seed(1000)

settings <- fread("Data/DatasetCharacteristics.csv")

boost_methods <- c("Nothing",
                   "Weighted",
                   "Oversample",
                   "Overlap50",
                   "Overlap90",
                   "RandomNoise",
                   "Rotation",
                   "SMOTE",
                   "Warp"
)

all_species <- c("Clemente_Impala", "Dickinson_Goat", "Dickinson_Ibex", "Dunford_Cat", "Galea_Cat", "Gaschk_Quoll", "HarveyCaroll_Pangolin", "Kimber_Dingo", "Ladds_Seal", "Marcato_Dog", "Mauny_Goat", "Smit_Cat", "Sparkes_Koala", "Unused", "Vehkaoja_Dog", "Yu_Duck")


available_axes <- c("X", "Y", "Z")
metadata_cols <- c("Activity", "ID", "Time", "win_id")
target_col <- "Activity"
type <- "multiclass"
cut_conditions <- c(1, 10, 100, 1000, 2000) # target-class WINDOWS retained (was rounded clock seconds)
# NEW: diagnostic controls; add to boost_methods to check the evaluation can see a difference
control_methods <- c("Oracle", "LabelNoise")
