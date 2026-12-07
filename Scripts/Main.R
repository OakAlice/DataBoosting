# Experiments understanding augmentation ----------------------------------

# Set up ------------------------------------------------------------------
# setwd("C:/Users/oaw001/OneDrive - University of the Sunshine Coast/04.DataBoosting")
setwd("C:/Users/PC/OneDrive - University of the Sunshine Coast/04.DataBoosting")
source("Scripts/config.R") # file with all the config infomation for the analysis

# reset_everything() # deletes everything except the raw data to clean dir for a fresh run

for (species in all_species){
  
  # Generate the base features ----------------------------------------------
  dat <- prepare_species_data(species, Hz = settings$Hz[settings$Species == species])

  # Fit a RF to all the data once -------------------------------------------
  # hyperparameters <- find_optimal_hyperparameters(species, settings, dat)
  hyperparameters <- "default" # fast option... note that optimisation no longer works with the code changes Ive made anyway
  
  # Benchmarking ------------------------------------------------------------
  # just getting the standard performance of this dataset
  run_benchmarking_trials(species, features = dat$features, hyperparameters, metadata_cols,
                          k = 3 # this is the number of test data folds -- must be 2 or more fr code to work
                          )

  # Subsampling trials -----------------------------------------------------
  run_subsampling_trials(species,
                      Hz = settings$Hz[settings$Species == species],
                      raw_data = dat$raw,
                      features = dat$features,
                      hyperparameters, metadata_cols, boost_methods, cut_conditions, stratification,
                      k = 3, # this is the number of test data folds -- must be 2 or more fr code to work
                      n_reps = 1) # this is how many reps within each fold (~5-10 replicates ideal)
}

# go to the analysis.R file to visualise and run stats etc.
# go to the case_study.R to see this used in an ecological application

