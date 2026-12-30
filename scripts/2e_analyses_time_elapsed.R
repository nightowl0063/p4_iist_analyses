# 2e_analyses_time_elapsed.R  |  
# The brms model here was conducted in response to a reviewer request,
# and in the revised manuscript, superseded the original model without elapsed_time.
#
# Inputs
#   data/participant_files/R###_WR.json, R###_SR.json (also checks data/ and root)
#   2b's m1.sample.brms or brm_data, or output/brms_models.RData, or
#   IST_data_exAC / output/all_trial_data.RData from 1b.
#   1c's KSS.dt, or data/pre_KSS.csv and data/pt_demographic.csv.
# With only raw JSONs, this runs timing checks and summaries. No group inference.
# Requires a working CmdStan installation for the Bayesian sensitivity analysis.
# Load in -----------------------------------------------------------------

library(data.table)
library(dplyr)
library(jsonlite)
library(here)

library(lme4)
library(lmerTest)
library(emmeans)

library(brms)
library(cmdstanr)
library(bayestestR)

library(ggplot2)

options(scipen = 10)


# Create output directory -------------------------------------------------
out <- here("output", "2e_time_elapsed")
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Load original sampling model --------------------------------------------
load(here("output", "brms_models.RData"))

## Extract the exact dataset used in the main sampling model
main_data <- as.data.table(copy(m1.sample.brms$data))

glimpse(main_data)

# Recover trial IDs if absent from saved model data -----------------------

if (!"trial_id" %in% names(main_data)) {
  
  load(here("output", "all_trial_data.RData"))
  
  prepared_data <- as.data.table(na.omit(IST_data_exAC))
  
  ## Verify rows correspond to original sampling model
  for (v in c("PtID", "condition", "session", "ptSampled", "EVI_scaled", "offer_scaled", "IUT.total", "nCovered")) {
    stopifnot(identical(as.character(main_data[[v]]),as.character(prepared_data[[v]])))
  }
  
  main_data[, trial_id := prepared_data$trial_id]
}

# Inspect analytical sample ----------------------------------------------

main_data[, PtID := as.character(PtID)]
main_data[, condition := as.character(condition)]
main_data[, trial_id := as.integer(as.character(trial_id))]

## Unique participant-session combinations
eligible_sessions <- unique(main_data[, .(PtID, condition, session)])

## Check participant and trial counts
uniqueN(main_data$PtID)
nrow(main_data)
nrow(eligible_sessions)

## Check number of participants in each condition-session combination
eligible_sessions[, .N, by = .(condition, session)]

## Check number of sessions contributed by each participant
eligible_sessions[, .N, by = PtID]

## Check participant IDs
sort(unique(main_data$PtID))

## Confirm consistency with original analytical sample
stopifnot(nrow(main_data) == nobs(m1.sample.brms),!"R005" %in% main_data$PtID,!anyDuplicated(main_data, by = c("PtID", "condition", "trial_id")),
  !anyDuplicated(eligible_sessions, by = c("PtID", "condition")), !anyDuplicated(eligible_sessions, by = c("PtID", "session"))
)

# Extract timing information ----------------------------------------------

## Create list to store timing information
timing_list <- vector("list", nrow(eligible_sessions))

## Loop through eligible participant-sessions
for (i in 1:nrow(eligible_sessions)) {
  
  ## Identify participant and condition
  pt_x <- eligible_sessions$PtID[i]
  cond_x <- eligible_sessions$condition[i]
  
  filename <- paste0(pt_x, "_", cond_x, ".json")
  
  ## Check possible file locations
  paths <- c(here("data", "participant_files", filename),
             here("data", filename),
             here(filename))
  
  paths <- paths[file.exists(paths)]
  
  ## Prevent accidental omission of eligible sessions
  if (length(paths) != 1) {
    stop(paste("Missing or duplicate JSON file:", filename))
  }
  
  ## Read JSON
  raw_x <- jsonlite::fromJSON(paths[1])
  
  ## Identify test trials
  test_idx <- which(raw_x$block == "test")
  
  ## Verify expected task structure
  if (length(test_idx) != 70 ||test_idx[1] <= 1 ||any(diff(test_idx) != 1) || raw_x$block[test_idx[1] - 1] != "instructions") {
    stop(paste("Unexpected test block structure:", filename))
  }
  
  ## Extract timestamp immediately preceding test block
  ## and timestamps at the end of each test trial
  timestamps <- raw_x$time_elapsed[c(test_idx[1] - 1, test_idx)]
  
  ## Convert milliseconds to seconds
  timestamps <- timestamps / 1000
  
  ## Check timestamps and attention-check counts
  stopifnot(
    all(is.finite(timestamps)),
    all(diff(timestamps) > 0),
    sum(raw_x$attCheck[test_idx]) == 6
  )
  
  ## Create participant-session timing dataframe
  timing_x <- data.table(PtID = pt_x,
    condition = cond_x, trial_id = raw_x$trial_id[test_idx], attCheck = raw_x$attCheck[test_idx], sampled_raw = raw_x$ptSampled[test_idx],
    ## Duration of each individual trial
    trial_duration = diff(timestamps),
    ## Time elapsed at the beginning of each trial
    elapsed_time = head(timestamps, -1) - timestamps[1]
  )
  
  ## Store timing dataframe
  timing_list[[i]] <- timing_x
  
  message(paste("Processed:", filename))
}


## Combine timing data
timing_data <- rbindlist(timing_list)

## Inspect dataframe
glimpse(timing_data)

## Verify unique trial identifiers
stopifnot(!anyDuplicated(timing_data,by = c("PtID", "condition", "trial_id")))


# Inspect example participant ---------------------------------------------

timing_data[PtID == "R003" & condition == "WR"]
timing_data[PtID == "R003" & condition == "SR"]

# Calculate total task duration -------------------------------------------

## Includes attention-check trials
## Excludes instructions, comprehension checks and practice trials

duration_data <- timing_data[, .(
  n_trials = .N,
  task_duration = sum(trial_duration),
  task_duration_min = sum(trial_duration) / 60,
  mean_trial_duration = mean(trial_duration),
  median_trial_duration = median(trial_duration),
  max_trial_duration = max(trial_duration)
  
), by = .(PtID, condition)]


## Add session information
duration_data <- merge(eligible_sessions, duration_data,
                       by = c("PtID", "condition"),
                       all.x = TRUE)


## Factorise condition and session
duration_data[, condition := factor(condition, levels = c("WR", "SR"))]
duration_data[, session := factor(session, levels = c("first", "second"))]

## Check dataset
glimpse(duration_data)
setorder(duration_data, PtID, session)
print(duration_data)


## Verify participant-session counts
stopifnot(
  nrow(duration_data) == nrow(eligible_sessions),
  !anyNA(duration_data$task_duration),
  all(duration_data$n_trials == 70)
)

## Check example participant
duration_data[PtID == "R003"]



# Descriptive statistics --------------------------------------------------

## Overall descriptives by condition
duration_data[, .(N = .N,Mean = mean(task_duration_min),SD = sd(task_duration_min), Median = median(task_duration_min), IQR = IQR(task_duration_min), 
                  Min = min(task_duration_min), Max = max(task_duration_min) ), by = condition]

## Descriptives by condition and session
duration_descriptives <- duration_data[, .( N = .N, Mean = mean(task_duration_min), SD = sd(task_duration_min), 
                                            Median = median(task_duration_min), IQR = IQR(task_duration_min), Min = min(task_duration_min), 
                                            Max = max(task_duration_min)), 
                                       by = .(condition, session)]

print(duration_descriptives)

# Inspect distribution of task duration -----------------------------------

hist(duration_data$task_duration_min, breaks = 15, main = "Distribution of task completion time", xlab = "Task duration (minutes)")
hist(log(duration_data$task_duration), breaks = 15, main = "Distribution of log-transformed task duration", xlab = "Log task duration")


## Boxplot by condition and session
ggplot(duration_data, aes(x = session,y = task_duration_min,fill = condition)) +
  geom_boxplot(alpha = 0.6, outlier.shape = NA) +
  geom_point(aes(colour = condition), position = position_jitterdodge( jitter.width = 0.15,dodge.width = 0.75), alpha = 0.6) +
  labs( x = "Testing session", y = "Task completion time (minutes)" ) +
  theme_classic()


# Inspect unusually long trials -------------------------------------------

summary(timing_data$trial_duration)
quantile(timing_data$trial_duration, probs = c(.50, .75, .90, .95, .99, 1))

## Ten longest trials
timing_data[order(-trial_duration)][1:10]

## Flag trials exceeding 60 seconds for inspection
long_trials <- timing_data[trial_duration > 60]

print(long_trials)
long_trials[, .N, by = .(PtID, condition)]

## Inspect longest sessions
duration_data[order(-task_duration)][1:10]

# Save descriptive data ---------------------------------------------------

fwrite(duration_descriptives, file.path(out, "duration_descriptives.csv"))
fwrite(duration_data, file.path(out, "duration_data.csv"))
fwrite(timing_data,file.path(out, "timing_data.csv"))
fwrite(long_trials,file.path(out, "long_trials.csv"))


#//////////////////////////////////////////////////////////////////////////
# ANALYSIS 1: Task completion time ----------------------------------------
#//////////////////////////////////////////////////////////////////////////

m1.duration <- lmer(log(task_duration) ~ 1 +condition * session +(1 | PtID), data = duration_data,REML = TRUE,na.action = na.fail)

## Model summary
summary(m1.duration)

anova(m1.duration)

confint(m1.duration, method = "Wald")

## Check singularity
isSingular(m1.duration)

# Assumption checks -------------------------------------------------------

## Residuals against fitted values
plot(m1.duration)


## Normality of residuals
qqnorm(resid(m1.duration))
qqline(resid(m1.duration))


## Distribution of residuals
hist(resid(m1.duration),
     breaks = 15)


# Estimated marginal means ------------------------------------------------

m1.duration.emm <- emmeans(m1.duration,~ condition | session,lmer.df = "satterthwaite")

## Ensure correct back-transformation
m1.duration.emm <- update(m1.duration.emm,tran = "log")
## Estimated geometric means in seconds
summary(m1.duration.emm,type = "response")


# Pairwise comparisons ----------------------------------------------------

## SR relative to WR, separately for each session
m1.duration.contrasts <- contrast(m1.duration.emm,method = list("SR / WR" = c(-1, 1)),ratios = TRUE)

## Back-transformed duration ratios
duration_ratios <- summary(m1.duration.contrasts,type = "response", infer = c(TRUE, TRUE) )

print(duration_ratios)


# Save model and contrasts ------------------------------------------------

saveRDS(m1.duration,file.path(out, "m1.duration.rds")) 
fwrite(as.data.table(duration_ratios), file.path(out, "duration_ratios.csv"))


# ANALYSIS 2: Subjective sleepiness ---------------------------------------

## Check KSS data
glimpse(KSS.dt)


## Extract relevant variables
KSS_merge <- KSS.dt[, .(PtID = as.character(PT_ID),condition = as.character(condition), KSS = as.numeric(KSS))]

## Verify one KSS observation per participant-condition
stopifnot(!anyDuplicated(KSS_merge, by = c("PtID", "condition")))

## Merge with task duration data
duration_KSS <- merge(
  duration_data,
  KSS_merge,
  by = c("PtID", "condition"),
  all.x = TRUE
)

## Inspect missing KSS observations
duration_KSS[is.na(KSS)]

## Confirm merging has not duplicated observations
stopifnot(nrow(duration_KSS) == nrow(duration_data))

## Remove observations missing KSS
duration_KSS <- duration_KSS[!is.na(KSS)]

## Check remaining sample
uniqueN(duration_KSS$PtID)
nrow(duration_KSS)
duration_KSS[, .N, by = .(condition, session)]
summary(duration_KSS$KSS)
stopifnot(all(duration_KSS$KSS %in% 1:9))


# Visualise association between KSS and duration --------------------------

ggplot(duration_KSS, aes(x = KSS,  y = task_duration_min)) +
  geom_point(aes(colour = condition), alpha = 0.7, size = 2) + 
  geom_smooth(method = "lm", colour = "black", se = TRUE) +
  labs( x = "Subjective sleepiness (KSS)", y = "Task completion time (minutes)") +
  theme_classic()


# Fit KSS model ----------------------------------------------------------

m2.duration.KSS <- lmer(log(task_duration) ~ 1 +  KSS + session + (1 | PtID), data = duration_KSS, 
                        REML = TRUE, na.action = na.fail )


## Model summary
summary(m2.duration.KSS)
anova(m2.duration.KSS)
confint(m2.duration.KSS, method = "Wald")

## Percentage change in duration per unit increase in KSS
100 * (exp(lme4::fixef(m2.duration.KSS)["KSS"]) - 1)

## Check singularity
isSingular(m2.duration.KSS)

## Assumption checks
plot(m2.duration.KSS)
qqnorm(resid(m2.duration.KSS))
qqline(resid(m2.duration.KSS))

## Save model
saveRDS(m2.duration.KSS, file.path(out, "m2.duration.KSS.rds"))


# Separate within- and between-participant KSS effects --------------------

## Count available KSS observations
duration_KSS[, n_sessions := .N, by = PtID]

## Retain participants with both KSS observations
duration_KSS_paired <- copy( duration_KSS[n_sessions == 2] )

## Calculate participant-level mean KSS
duration_KSS_paired[, KSS_mean := mean(KSS), by = PtID]


## Calculate deviation from participant's own mean
duration_KSS_paired[, KSS_within := KSS - KSS_mean]

## Inspect variables
duration_KSS_paired[, .(PtID, condition, session,  KSS, KSS_mean, KSS_within)]

## Check sample size
uniqueN(duration_KSS_paired$PtID)


# Fit within-between KSS model -------------------------------------------

m3.duration.KSS <- lmer(log(task_duration) ~ 1 + KSS_within + KSS_mean + session +  (1 | PtID), data = duration_KSS_paired,REML = TRUE, na.action = na.fail)

## Model summary
summary(m3.duration.KSS)
anova(m3.duration.KSS)
confint(m3.duration.KSS, method = "Wald")

## Percentage changes in completion time
100*(exp(lme4::fixef(m3.duration.KSS)) - 1)

## Singularity
isSingular(m3.duration.KSS)

## Assumption checks
plot(m3.duration.KSS)
qqnorm(resid(m3.duration.KSS))
qqline(resid(m3.duration.KSS))

## Save model
saveRDS(m3.duration.KSS, file.path(out, "m3.duration.KSS.rds"))


# Analysis 3: Time-on-task effects ----------------------------------------

## Merge original sampling data with timing variables
sampling_time <- merge( main_data, timing_data[, .( PtID, condition, trial_id, elapsed_time, trial_duration, sampled_raw, attCheck_raw = attCheck)],
  by = c("PtID", "condition", "trial_id"), all.x = TRUE, sort = FALSE
)


## Verify observations correspond to original model
stopifnot( nrow(sampling_time) == nrow(main_data),!anyNA(sampling_time$elapsed_time), all(sampling_time$attCheck_raw == 0), all(sampling_time$ptSampled == sampling_time$sampled_raw) )


## Restore factor reference categories
sampling_time[, condition := factor( condition, levels = c("WR", "SR"))]
sampling_time[, session := factor(session, levels = c("first", "second"))]

## Order data
setorder(sampling_time, PtID, session, trial_id)

## Check analytical sample
uniqueN(sampling_time$PtID)
nrow(sampling_time)
sampling_time[, .N, by = .(condition, session)]

## Inspect elapsed time
summary(sampling_time$elapsed_time)

# Centre elapsed time within participant-session --------------------------

sampling_time[, elapsed_time_centred := elapsed_time - mean(elapsed_time), by = .(PtID, condition)]

## Calculate common SD
elapsed_time_SD <- sd(sampling_time$elapsed_time_centred)
elapsed_time_SD

## Scale elapsed time
sampling_time[, elapsed_time_scaled := elapsed_time_centred / elapsed_time_SD]

## Check scaling
summary(sampling_time$elapsed_time_scaled)
mean(sampling_time$elapsed_time_scaled)
sd(sampling_time$elapsed_time_scaled)

## Confirm zero means within participant-session
sampling_time[, mean(elapsed_time_scaled), by = .(PtID, condition)]

## Save analytical data
fwrite(sampling_time, file.path(out, "sampling_time_data.csv"))

# Set CmdStan path --------------------------------------------------------

system_cmdstan_path <- c(
  "C:/Users/aarka/Documents/.cmdstan/cmdstan-2.32.0",
  "C:/Users/jeryl/.cmdstan/cmdstan-2.36.0",
  "C:/Users/jeryl/.cmdstan/cmdstan-2.40.0"
  )

for (path in system_cmdstan_path) {
  if (file.exists(path)) {
    set_cmdstan_path(path)
  }
}


# Inspect available priors -----------------------------------------------

get_prior(
  
  formula = ptSampled ~ 1 +
    
    EVI_scaled + offer_scaled + condition +
    
    condition:session +
    condition:offer_scaled +
    condition:EVI_scaled +
    
    IUT.total + nCovered +
    session + session:offer_scaled +
    
    elapsed_time_scaled +
    condition:elapsed_time_scaled +
    session:elapsed_time_scaled +
    
    (1 + EVI_scaled + offer_scaled + condition | PtID),
  
  data = sampling_time,
  
  family = bernoulli()
)


# Fit Bayesian sampling model with elapsed time --------------------------

m1.sample.time.brms <- brm(
  data = sampling_time,
  formula = ptSampled ~ 1 + 
    ## Original main effects
    EVI_scaled + offer_scaled + condition +
    ## Original interactions
    condition:session + condition:offer_scaled + condition:EVI_scaled +
    
    ## Original control covariates
    IUT.total +  nCovered + session + session:offer_scaled +

    ## Additional time-on-task predictors
    elapsed_time_scaled + condition:elapsed_time_scaled + session:elapsed_time_scaled +
    
    ## Original random effects
    (1 + EVI_scaled + offer_scaled + condition | PtID),
  
  family = bernoulli(),
  prior = c(
    
    ## Original main effects
    prior(normal(0, 1), coef = "EVI_scaled"),
    prior(normal(0, 1), coef = "offer_scaled"),
    prior(normal(0, 1), coef = "conditionSR"),
    prior(normal(0, 1), coef = "IUT.total"),
    prior(normal(0, 1), coef = "nCovered"),
    prior(normal(0, 1), coef = "sessionsecond"),
    
    ## Original interactions
    prior(normal(0, 1), coef = "EVI_scaled:conditionSR"),
    prior(normal(0, 1), coef = "offer_scaled:conditionSR"),
    prior(normal(0, 1), coef = "offer_scaled:sessionsecond"),
    prior(normal(0, 1), coef = "conditionSR:sessionsecond"),
    
    ## Time-on-task predictors
    prior(normal(0, 1), coef = "elapsed_time_scaled"),
    prior(normal(0, 1), coef = "conditionSR:elapsed_time_scaled"),
    prior(normal(0, 1), coef = "sessionsecond:elapsed_time_scaled"),
    
    ## Intercept
    prior(normal(0, 5), class = "Intercept"),
    
    ## Random effects
    prior(exponential(1), class = "sd"),
    prior(lkj(2), class = "cor")
  ),
  
  warmup = 1000,  iter = 4000, chains = 4,  cores = 4,
  init = "random", seed = 123456789, control = list(adapt_delta = .99), 
  backend = "cmdstanr",  file = file.path(out, "m1.sample.time.brms"),
  file_refit = "on_change"
)

beepr::beep("coin") ## alert when finished

# Model summary 
summary(m1.sample.time.brms)
sjPlot::tab_model(m1.sample.time.brms, show.se = TRUE)

## Check model sample size
nobs(m1.sample.brms)
nobs(m1.sample.time.brms)

stopifnot(nobs(m1.sample.brms) == nobs(m1.sample.time.brms))

## Fixed effects
brms::fixef(m1.sample.time.brms)

## Posterior draws
m1.time.posterior <- as_draws_df(m1.sample.time.brms)

## 95% HDIs
bayestestR::hdi(m1.sample.time.brms,  effects = "fixed", ci = .95)

## Bayesian R-squared
performance::r2(m1.sample.time.brms)

## Posterior predictive checks
pp_check(m1.sample.time.brms)
pp_check(m1.sample.time.brms, type = "bars", ndraws = 100)
pp_check( m1.sample.time.brms, type = "stat", stat = "mean", ndraws = 2000)

## Check divergent transitions
nuts_time <- nuts_params(m1.sample.time.brms)

sum(nuts_time$Value[ nuts_time$Parameter == "divergent__" ])

## Save additional copy of fitted model
save(m1.sample.time.brms,  file = file.path(out, "brms_time_models.RData"))


# Compare fixed-effect estimates ------------------------------------------

## Original model
original_fixed <- as.data.table(brms::fixef(m1.sample.brms),keep.rownames = "Parameter")

## Time-adjusted model
time_fixed <- as.data.table(brms::fixef(m1.sample.time.brms),keep.rownames = "Parameter")

## Combine estimates
fixed_comparison <- merge(original_fixed,time_fixed, by = "Parameter", all = TRUE,  suffixes = c("_original", "_time") )

## Inspect estimates
print(fixed_comparison)

## Focus on estimates relevant to reviewer
fixed_comparison[grepl("condition|session|elapsed", Parameter) ] 

## Export comparison
fwrite(fixed_comparison, file.path(out, "fixed_effect_comparison.csv"))

# Estimated marginal means ------------------------------------------------

m1.time.emmeans <- emmeans(m1.sample.time.brms, ~ condition*session, at = list(elapsed_time_scaled = 0),type = "response" )

## Estimated sampling probabilities
summary(m1.time.emmeans, type = "response") ## Pairwise comparisons
pairs(m1.time.emmeans, type = "response")

## Compare against original model
m1.original.emmeans <- emmeans(m1.sample.brms, ~ condition * session,  type = "response")
summary(m1.original.emmeans, type = "response")
pairs(m1.original.emmeans, type = "response")

# Estimated time-on-task slopes -------------------------------------------

time_trends <- emtrends(m1.sample.time.brms,~ condition * session, var = "elapsed_time_scaled")

## Estimated slopes on log-odds scale
summary(time_trends)

## Pairwise comparisons of slopes
pairs(time_trends)


# Visualise predicted sampling trajectories -------------------------------

time_predictions <- emmeans( m1.sample.time.brms,  ~ elapsed_time_scaled | condition * session, 
                             at = list( elapsed_time_scaled = seq(-1, 1, by = 0.1)), type = "response")


time_predictions_df <- as.data.frame( summary(time_predictions, type = "response"))


## Inspect column names before plotting
names(time_predictions_df)


ggplot(time_predictions_df, aes(x = elapsed_time_scaled ,y = response, colour = condition,fill = condition)) +
  geom_line(linewidth = 1) +
  geom_ribbon( aes(ymin = lower.HPD, ymax = upper.HPD), alpha = 0.15,colour = NA ) +
  facet_wrap(~ session) +
  labs( x = "Elapsed time (within-session centred, SD units)", y = "Predicted probability of sampling", colour = "Condition", fill = "Condition") +
  theme_classic()


# CHECK PARTICIPANT EXCLUSIONS --------------------------------------------

## Number of participants and observations
length(unique(m1.sample.time.brms$data$PtID))
length(unique(m_coins_brms$data$PtID))
length(unique(m_optimal_brms_1$data$PtID))

nobs(m1.sample.time.brms)
nobs(m_coins_brms)
nobs(m_optimal_brms_1)

## Check whether R005 was included
"R005" %in% m1.sample.time.brms$data$PtID
"R005" %in% m_coins_brms$data$PtID
"R005" %in% m_optimal_brms_1$data$PtID

## Identify participants included in supplementary but not main analyses
setdiff(unique(m_coins_brms$data$PtID),
        unique(m1.sample.time.brms$data$PtID))

setdiff(unique(m_optimal_brms_1$data$PtID),
        unique(m1.sample.time.brms$data$PtID))