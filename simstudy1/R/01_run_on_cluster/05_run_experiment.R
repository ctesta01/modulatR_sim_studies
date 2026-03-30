# R/05_run_experiment.R

library(here)

# setup specific to a job in a job-array
args <- commandArgs(trailingOnly = TRUE)
job_id <- as.integer(args[1])

source(here("simstudy1/R/01_run_on_cluster/00_dependencies.R"))

# set up parallelization
#
# All of the job-specific configuration needs to be done _after_ setting
# up parallelization.
n_workers <- availableCores()

message(paste0("available cores detected: ", n_workers))

switch(Sys.info()[['sysname']],
       Windows = { plan(multisession, workers = n_workers) },
       Darwin = { plan(multisession, workers = n_workers) },
       Linux = { plan(multicore, workers = n_workers) }
)

# set up the simulation to run
source(here("simstudy1/R/01_run_on_cluster/01_job_array_config.R"))
source(here("simstudy1/R/01_run_on_cluster/02_dgp.R"))
source(here("simstudy1/R/01_run_on_cluster/03_methods.R"))
source(here("simstudy1/R/01_run_on_cluster/04_experiment.R"))

# Each task writes into its own directory to avoid collisions
out_dir <- file.path(here("simstudy1/results"), "sim_results", sprintf("job_%04d", job_id))
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# our experiment is defined in 04_experiment.R
fit_results <- fit_experiment(experiment, n_reps = n_reps_job,
                              # !!! very important that any functions the dgps or methods rely on
                              # is added to future.globals so that they are shared across
                              # future parallel threads
                              future.globals = c(
                                'LMTPData',
                                'mtp_additive_shift',
                                'repeat_policy_over_time',
                                'identity_policy',
                                'LMTPNuisanceFactory',
                                'LMTPFluctuationSubmodel',
                                'make_lmtp_tl_task',
                                'lmtp_delta_contrast',
                                'truth_vec',
                                'TL_Task'))

# save our simulation results
saveRDS(
  list(
    job_id = job_id,
    n_reps_job = n_reps_job,
    fit_results = fit_results
  ),
  file = file.path(out_dir, "fit_results.rds")
)

# this is where cluster work can end
