# Experiments understanding augmentation ----------------------------------

# Set up ------------------------------------------------------------------
# setwd("C:/Users/oaw001/OneDrive - University of the Sunshine Coast/04.DataBoosting")
setwd("C:/Users/PC/OneDrive - University of the Sunshine Coast/04.DataBoosting")
source("Scripts/config.R") # file with all the config infomation for the analysis

# reset_everything() # deletes everything except the raw data to clean dir for a fresh run

# species <- "Sparkes_Koala"
for (species in all_species){
  
  # Generate the base features ----------------------------------------------
  raw_data <- fread(file.path("Data", species, "Formatted_raw_data.csv"))
  
  # Fit a RF to all the data once -------------------------------------------
  # hyperparameters <- find_optimal_hyperparameters(species, settings, dat)
  hyperparameters <- "default" # fast option... note that optimisation no longer works with the code changes Ive made anyway
  
  # Benchmarking ------------------------------------------------------------
  # just getting the standard performance of this dataset
  feats <- generate_features_master(raw_data, sample_rate = settings$Hz[settings$Species == species],
                                    overlap_setting = 0, window_setting =1)
  run_benchmarking_trials(species, features = feats, hyperparameters, metadata_cols,
                          k = 3 # this is the number of test data folds -- must be 2 or more fr code to work
                          )

  # Subsampling trials -----------------------------------------------------
  boost_methods <- c("Nothing", "Overlap90")
  cut_conditions <- c(10, 1000)
  run_subsampling_trials(species,
                      sample_rate = settings$Hz[settings$Species == species],
                      raw_data,
                      hyperparameters, metadata_cols, boost_methods, cut_conditions,
                      k = 3, # this is the number of test data folds -- must be 2 or more fr code to work
                      n_reps = 1) # this is how many reps within each fold (have set to 1 for now)
}

# go to the analysis.R file to visualise and run stats etc.
# go to the case_study.R to see this used in an ecological application
