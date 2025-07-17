# Load in -----------------------------------------------------------------

## Data wrangling and analyses
library(data.table)
library(dplyr)
library(lme4)
require(emmeans)
require(reghelper)

## Assumption checks
library(performance) # Check collinearity
library(DHARMa)      # Check residuals
library(MuMIn)       # required for r.squaredGLMM() function

## Visualisation
require(ggeffects)
library(ggplot2)
require(visreg)
require(plotrix)

options(scipen=10)
# Read data ---------------------------------------------------------------
source(here::here("scripts", "1a_data_merging.R"))

# Show variable names
glimpse(IST_data)

# Read in original configurations df
configurations_df <- as.data.table(read.csv(here::here("data","all-configurations.csv")))


# Calculate Expected Information for `configurations_df` ------------------

## Grab indices to loop through
n_gold_start    <- configurations_df$n_gold_start  %>% unique()
n_rocks_start   <- configurations_df$n_rocks_start %>% sort() %>% unique()
n_gold_revealed <- configurations_df$n_gold_reveal %>% unique()
n_total_cells   <- 15
n_covered       <- configurations_df$n_covered %>% unique()
cells_to_reveal <- configurations_df$cells_to_reveal %>% unique()

## Reset EI column if already exists
if ("EI" %in% names(configurations_df)){
  configurations_df[, EI:= NULL]
  configurations_df[, EI:= as.numeric()]
} else {
  configurations_df[, EI:= as.numeric()]
}

## Calculate Expected Information values
for (gold_x in n_gold_start){
  for(rock_x in n_rocks_start){
    for (covered_x in n_covered){
      for (reveal_x in cells_to_reveal){
        ## Subset trials with similar prior configurations
        temp <- configurations_df[n_gold_start == gold_x & n_rocks_start == rock_x & 
                                    n_covered == covered_x & cells_to_reveal == reveal_x]
        if(nrow(temp)!=0){
          infoChange_list  <- distinct(temp, n_gold_reveal, infoChange)$infoChange # gather list of information content values
          binom_pr_gold    <- dbinom(0:reveal_x , size = reveal_x , prob = .5)     # calculate binom probs of each n gold revealed
          
          # Calculate EI for this particular configuration
          EI <- 0  # Container for Expected Information
          for (gold_revealed in 0:reveal_x){
            weighted_infoChange <- infoChange_list[gold_revealed + 1] * binom_pr_gold[gold_revealed + 1] 
            EI <- EI + weighted_infoChange
          }
          
          # Add EI value to configurations_df
          configurations_df[n_gold_start==gold_x & n_rocks_start==rock_x & n_covered==covered_x & cells_to_reveal==reveal_x]$EI <-EI
          
          # # Print visual confirmation
          # message(paste("N gold: ", gold_x))
          # message(paste("N rock: ", rock_x))
          # message(paste("Cells to reveal: ", reveal_x))
          # message(paste("Expected Information: ", EI))
          # message("----------------------------------")
        }
      }
    }    
  }}


# Add trial data to IST_data -----------------------------------------------

## Append configuration number IST_data
IST_data <- IST_data[!is.na(trial_id)]
for (row_ix in 1:nrow(IST_data)){
  nCovered     <- IST_data[row_ix, nCovered]
  nCellsReveal <- IST_data[row_ix, nCellsReveal]
  amtOffer     <- IST_data[row_ix, offer]
  nGoldStart   <- IST_data[row_ix, nGoldStart]
  nRockStart   <- IST_data[row_ix, nRockStart]
  nGoldReveal  <- IST_data[row_ix, nGoldReveal]
  config_x    <- configurations_df[
    cells_to_reveal == nCellsReveal &
      n_covered == nCovered &
      offer == amtOffer &
      n_gold_start == nGoldStart &
      n_rocks_start == nRockStart &
      n_gold_reveal == nGoldReveal,
    config_no
  ] 
  # print(row_ix)
  IST_data[row_ix, config_no:= config_x]
  
  # Print visual confirmation
  # message(paste("Appending configuration no:", config_x))
}

## Append entropy_pre/post, infoChange/Value and EVI to IST_data

for (row_ix in 1:nrow(IST_data)){
  config_x     <- IST_data[row_ix, config_no]
  IST_data[config_no==config_x, "entropy_pre":=configurations_df[config_no==config_x, entropy_pre]]
  IST_data[config_no==config_x, "entropy_post":=configurations_df[config_no==config_x, entropy_post]]
  IST_data[config_no==config_x, "infoChange":=configurations_df[config_no==config_x, infoChange]]
  IST_data[config_no==config_x, "infoValue":=configurations_df[config_no==config_x, infoValue]]
  IST_data[config_no==config_x, "EVI":=configurations_df[config_no==config_x, EVI]]
  IST_data[config_no==config_x, "EI" := configurations_df[config_no == config_x, EI]]
  
  # Print visual confirmation
  # message(paste("Writing data for configuration no.", config_x))
}


## Add variable column denoting if trial is max uncertainty
IST_data[,maxUncertainty:=as.factor(ifelse(entropy_pre == 1, 1, 0))]

# Append PT demographic information ---------------------------------------

demographics <- read.csv(here::here("data", "pt_demographic.csv")) %>% as.data.table()

## Create age and sex columns
IST_data[,age:=as.numeric()]
IST_data[,sex:=as.integer()]  ## Sex will be 0 for M, 1 for F

for (pt_x in unique(IST_data$PtID)){
  IST_data[PtID == pt_x]$age <- demographics[PtID == pt_x]$age
  IST_data[PtID == pt_x]$sex <- ifelse(demographics[PtID == pt_x]$sex == "F", 1, 0)
}

## Factorise sex variable
IST_data$sex <- factor(IST_data$sex, levels = 0:1, labels = c("M", "F"))

# Add session variable ----------------------------------------------------
## Denotes whether participant is doing task for the first or second time.
## 0 = first session, 1 = second session

IST_data[,session:=as.integer()]

## Loop and record session variable
for(pt_x in unique(IST_data$PtID)){
  first_condition <- demographics[PtID == pt_x, first_condition]
  for (cond_x in unique(IST_data[PtID == pt_x]$condition)){
    if(cond_x == first_condition){
      IST_data[PtID == pt_x & condition == cond_x, session:=0]
    } else{
      IST_data[PtID == pt_x & condition == cond_x, session:=1]
    }
  }
}

## Factorise session variable
IST_data$session <- factor(IST_data$session, levels = 0:1, labels = c("first", "second"))


## Previously, during creation of one of the trial sets (t2), the coherence column was not 
## marked correctly. Hence, we retrospectively mark them in here
t2_set <- as.data.table(read.csv(here::here("data", "t2_set.csv")))
setorder(t2_set, n_covered, n_gold_start, cells_to_reveal, offer)
t2_coh_configs <- t2_set[trial_no %in% c(8, 58, 27, 5, 46, 53,   38, 7, 41, 16, 57, 10)]$config_no

IST_data[config_no %in% t2_coh_configs, "coherence"] <- 1
IST_data[is.na(coherence), coherence := 0]

# Attention check ---------------------------------------------------------

IST_data_AC <- IST_data[attCheck == 1] 
IST_data_AC[,abnormResp := ifelse(offer == 0 & ptSampled == 0, 1 , ifelse((nGoldStart >= 8 | nRockStart >= 8) & ptSampled == 1, 1, 0 ))]

## Check for no. abnorm responses > 3
IST_data_AC[, sum(abnormResp), by = .(PtID , condition)]


# Demographic descriptives ------------------------------------------------

demo.descript <- distinct(IST_data, PtID, age, sex)
table(demo.descript$sex)
mean(demo.descript$age)
sd(demo.descript$age)


table(demo.descript[PtID!="R005"]$sex)
mean(demo.descript$age)
sd(demo.descript$age)

# Personality questionnaire data ------------------------------------------

pers.dt <- read.csv(here::here("data", "personality_questionnaires_scored.csv")) %>% as.data.table()

## Check that pers.dt$PT_ID is labelled correctly
pers.dt$PT_ID

## Add IUT.total to IST data
IST_data[, IUT.total := as.numeric()]
for (id_x in unique(IST_data_exAC$PtID)){
  IST_data_exAC[PtID == id_x, "IUT.total"] <- pers.dt[PT_ID == id_x, "IUT.total" ]  
}

# Additional data wrangling and inspection for models ---------------------

# ## Check mean offer values accepted when trials are max uncertainty vs when they're not
# IST_data_exAC[maxUncertainty== 1 & ptSampled == 1, offer] %>% mean()
# IST_data_exAC[maxUncertainty== 0 & ptSampled == 1, offer] %>% mean()
# 
# ## Scale variables for models
IST_data_exAC[,c("EI_scaled", "EVI_scaled", "offer_scaled", "trial_id_scaled", "entropy_scaled"):=
               .(scale(EI), scale(EVI), scale(offer), scale(trial_id), scale(entropy_pre))]

# Factorise condition properly such that order is WR, SR
IST_data_exAC$condition <- IST_data_exAC$condition %>% as.factor()
IST_data_exAC$condition <- factor(IST_data_exAC$condition , levels = c("WR", "SR"), labels = c("WR","SR"))

# # Create costDiscrepancy and costDiscrepancy_scaled variables
# IST_data_exAC[,costDiscrepancy:=offer-EVI]
# IST_data_exAC[,costDiscrepancy_scaled := scale(costDiscrepancy)]
# 
# ## Create datatable with unique stimuli (not repeated by PtID)
# stimuli.unique <- distinct(IST_data_exAC, config_no, .keep_all = T)
# 
# ## Check correlations between trial variables
# plot(stimuli.unique$entropy_pre, stimuli.unique$EI)                               ## Correlated
# cor.test(stimuli.unique$entropy_scaled, stimuli.unique$EI_scaled, method = "pearson")
# 
# plot(stimuli.unique$entropy_scaled, stimuli.unique$EVI_scaled)                    ## Correlated
# cor.test(stimuli.unique$entropy_scaled, stimuli.unique$EVI_scaled, method = "pearson")
# 
# plot(stimuli.unique$entropy_scaled, stimuli.unique$offer_scaled) 
# cor.test(stimuli.unique$entropy_scaled, stimuli.unique$offer_scaled, method = "pearson")
# 
# plot(stimuli.unique$offer_scaled, stimuli.unique$EI_scaled)                       ## Not correlated
# cor.test(stimuli.unique$offer_scaled, stimuli.unique$EI_scaled, method = "pearson")
# 
# plot(stimuli.unique$entropy_scaled, stimuli.unique$costDiscrepancy_scaled )       ## Correlated
# cor.test(stimuli.unique$entropy_scaled, stimuli.unique$costDiscrepancy_scaled, method = "pearson")
# 
# plot(stimuli.unique$offer, stimuli.unique$EVI)                                    ## Correlated
# cor.test(stimuli.unique$offer_scaled, stimuli.unique$EVI_scaled, method = "pearson")
# 
# plot(stimuli.unique$nCovered, stimuli.unique$EVI)                                 ## Not Correlated
# cor.test(stimuli.unique$nCovered, stimuli.unique$EVI_scaled, method = "pearson")
# 
# plot(stimuli.unique$nCovered, stimuli.unique$EI)                                  ## Correlated
# cor.test(stimuli.unique$nCovered, stimuli.unique$EI_scaled, method = "pearson")
# 

## Save IST data exAC
save(IST_data_exAC, file = "output/all_trial_data.RData")
