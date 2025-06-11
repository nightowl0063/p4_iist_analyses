# Load in -----------------------------------------------------------------

require(emmeans)
require(data.table)
require(tidyr)
require(dplyr)
require(lme4)
require(lmerTest)

# Subset coherence trials -------------------------------------------------

IST_data_coh <- IST_data_exAC[coherence == 1 & PtID != "R005"]

## Organise coherence trials
setorder(IST_data_coh, PtID, nCovered, nCellsReveal,  offer)

#  Flag coherence violations ----------------------------------------------

## Coherence Violation Rule:
## For any two trials within the same set,
## If trial A has a lower offer than trial B, 
## and the participant did not sample on A but did sample on B
## this is a coherence violation. 

## Each participant does 2 sets of 3 coherence trials during each testing session.
## We create a `trial_set` variable that denotes these separate sets

## Ensure each trial set has a unique ID
IST_data_coh[, trial_set := .GRP, by = .(PtID, condition, nCovered, nCellsReveal,  nGoldStart)]

## Prepare results list
results <- list()

# Loop over each coherence trial set
for (ts in unique(IST_data_coh$trial_set)) {
  subset <- IST_data_coh[trial_set == ts]
  
  if (nrow(subset) != 3) next  # skip malformed sets
  
  offers <- subset$offer
  samples <- subset$ptSampled
  ptid <- subset$PtID[1]
  cond <- subset$condition[1]
  
  violation_count <- 0
  pairs <- combn(1:3, 2)
  
  for (k in 1:ncol(pairs)) {
    i <- pairs[1, k]
    j <- pairs[2, k]
    
    if (offers[i] < offers[j] && samples[i] == 0 && samples[j] == 1) {
      violation_count <- violation_count + 1
    } else if (offers[j] < offers[i] && samples[j] == 0 && samples[i] == 1) {
      violation_count <- violation_count + 1
    }
  }
  
  results[[length(results) + 1]] <- list(
    PtID = ptid,
    condition = cond,
    trial_set = ts,
    violations = violation_count
  )
}

# Combine all trial set–level results
violations <- rbindlist(results)

## Add `session` column to violations datatable
violations[, session:= as.character()]
for (row_x in 1:nrow(violations)){
  violations[row_x, "session"] <- unique(IST_data_coh[PtID == violations[row_x]$PtID & condition == violations[row_x]$condition]$session)
}

violations[, session:=factor(session, levels = c("first", "second"), labels = c("first", "second"))]

## Sum violations per session
violations <- violations[, sum(violations), by = .(PtID, condition, session)]
names(violations)[4] <- "violations"



#  Add proportion of trials sampled ---------------------------------------
for (id_x in unique(violations$PtID)){
  for (cond_x in unique(violations[PtID == id_x]$condition)){
    proportion_sampled <- IST_data_exAC[PtID == id_x & condition == cond_x & coherence == 1, sum(ptSampled)/12, by = .(PtID, condition)]$V1
    violations[PtID == id_x & condition == cond_x, propSampled := proportion_sampled]
    rm(proportion_sampled)
  }
}



# Coherence models --------------------------------------------------------

## Since only 1 participant has >1 violations, we opt to use a binomial GLMM
## otherwise, a poisson GLMM would be used. 
## Linear mixed models are not ideal given violation counts are discrete and range only 0-3

## Create violation flag column
violations[, violation_flag := as.integer(violations > 0)]
violations[, propSampled.abs := abs(propSampled-.5)]
violations[, delta := abs((propSampled-mean(propSampled))/sd(propSampled))]

## Poisson model (outcome = number of violations per coherence trial set)
m1.coh.poisson <- glmer(violations ~ condition * session + (1 | PtID),
                   data = violations,
                   family = poisson)
m2.coh.poisson <- glmer(violations ~ condition * session  + propSampled + (1 | PtID),
                   data = violations,
                   family = poisson)
m3.coh.poisson <- glmer(violations ~ condition * session  + delta + (1| PtID),
                   data = violations,
                   family = poisson)

anova(m1.coh.poisson, m2.coh.poisson, m3.coh.poisson)
summary(m1.coh.poisson)
summary(m2.coh.poisson)
summary(m3.coh.poisson)

confint(m3.coh.poisson, method = "Wald")
sjPlot::tab_model(m3.coh.poisson)

# Marginal means for m1 to 3 ----------------------------------------------------------

## Run emmeans for m1
m1.coh.emmeans <- emmeans(m1.coh.poisson, ~ condition * session, type = "response")
m1.coh.emmeans

## Pairwise comparisons for m1
pairs(m1.coh.emmeans,  type = "response",  adjust = "bonferroni")

## Run emmeans for m2
m2.coh.emmeans <- emmeans(m2.coh.poisson, ~ condition * session, type = "response")
m2.coh.emmeans

## Pairwise comparisons for m2
pairs(m2.coh.emmeans,  type = "response",  adjust = "bonferroni")


## Run emmeans for m3
m3.coh.emmeans <- emmeans(m3.coh.poisson, ~ condition * session, type = "response")
m3.coh.emmeans

## Pairwise comparisons for m3
pairs(m3.coh.emmeans,  type = "response", adjust = "bonferroni")

