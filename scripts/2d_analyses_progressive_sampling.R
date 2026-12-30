# Load in -----------------------------------------------------------------

require(emmeans)
require(data.table)
require(tidyr)
require(dplyr)
require(lme4)
require(lmerTest)


# Create copy of IST_data_exAC --------------------------------------------
## With bins of 8 trials each


IST_binned <- copy(IST_data_exAC)

## Create bins of 16 trials each
IST_binned[,trial_bin:=as.integer()]
counter   <- 0
bin_count <- 1

for (trial_x in unique(IST_binned$trial_id)){
  counter <- counter + 1
  IST_binned[trial_id == trial_x, trial_bin := bin_count]
  
  if (counter == 16){
    counter   <- 0
    bin_count <- bin_count + 1
  }
}

# Aggregate sampling rates across each bin, by PtID & condition -----------

IST_binned.sample <- IST_binned[,mean(ptSampled), by = .(PtID, condition, session, trial_bin)]
names(IST_binned.sample)[names(IST_binned.sample)=="V1"] <- "propSampled"


# Model to analyse sampling rates across bins -----------------------------

m1.prog.sample <- lmer(propSampled ~ 1 + trial_bin*condition + trial_bin*session +  (1 |PtID), data = IST_binned.sample)
m2.prog.sample <- lmer(propSampled ~ 1 + trial_bin*condition + trial_bin*session +  (1 + condition |PtID), data = IST_binned.sample)

summary(m1.prog.sample)
