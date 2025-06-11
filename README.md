# "Tired & Uninformed: Sleep restriction effects on the seeking of instrumental information"

## Data & Scripts:


Data files (see `data` folder):
* `/participant_files`: Contains all individual participants testing data in .json format
* `all-configurations.csv`: Contains trial data for all 9520 IIST configurations originally generated
* `pre_KSS.csv`: Qualtrics data for Karolinska Sleepiness Scale administered prior to each testing session
* `pt_demographic.csv`: Contains demographic data, as well as first assigned condition for each participant
* `t0-2.csv`: All trial sets selected for the IIST administered within the study. T0 are practice trials (administered during practice phase prior to active trials). T1-2 corresponds with versions 1 and 2 of the IIST. 

Scripts and what they do (see *scripts* folder):
* `1a_data_prep.R`: Reads individual participant .json files and merges into one data table
* `1b_data_merging.R`: Reads configuration data (e.g., EVI, entropy...) from original list of 9520 IIST configurations
* `2a_analyses_trial_accuracy.R`: Contains `lmer` model for trial accuracy analyses
* `2b_analyses_brms.R`: Contains `brms` model for analyses on information-seeking frequency
* `2c_analyses_coherence.R`: Contains Poisson GLMM model for exploratory coherence analyses

*  `3a_plotting.R`: Contains `ggplot2` code to obtain graphs reported in the original manuscript. Run only after the analyses scripts.

## For your convenience

You may load previously cleaned data for all participants: `output/all_trial_data.Rdata`
You may load results of previously run `brms` models: `output/brms_models.RData`




