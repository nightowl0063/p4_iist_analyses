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
# source(here::here("scripts", "data_merging.R"))
source(here::here("scripts", "data_prep.R"))


# EVI models with nCovered included ---------------------------------------


m1.sample <- glmer(ptSampled ~ 1 + EVI_scaled + offer_scaled + condition + nCovered + session*offer_scaled + (1|PtID),
                   data = IST_data_exAC, family = binomial(link = "logit"))

m2.sample <- glmer(ptSampled ~ 1 + EVI_scaled + offer_scaled*condition + nCovered + session*offer_scaled + (1|PtID),
                   data = IST_data_exAC, family = binomial(link = "logit"))

m3.sample <- glmer(ptSampled ~ 1 + EVI_scaled*condition + offer_scaled + nCovered + session*offer_scaled + (1|PtID),
                   data = IST_data_exAC, family = binomial(link = "logit"))

m4.sample  <- glmer(ptSampled ~ 1 + EVI_scaled + offer_scaled + nCovered*condition + session*offer_scaled + (1|PtID),
                    data = IST_data_exAC, family = binomial(link = "logit"))


anova(m1.sample, m2.sample, m3.sample)
summary(m1.sample)


# Random effects ----------------------------------------------------------


## Interaction main effects do not sig. improve model.
## Next step: Test increasingly complex random effects structure

### Models that don't converge or singularity issues: m1e, m1g, m1h, m1i
### Based off AIC/BIC, m1f wins

m1a.sample <- glmer(ptSampled ~ 1 + EVI_scaled + condition + nCovered + session*offer_scaled + (1 + EVI_scaled|PtID),
                    data = IST_data_exAC, family = binomial(link = "logit"))

m1b.sample <- glmer(ptSampled ~ 1 + EVI_scaled + condition + nCovered + session*offer_scaled +
                      (1 +  offer_scaled|PtID),
                    data = IST_data_exAC, family = binomial(link = "logit"))

m1c.sample <- glmer(ptSampled ~ 1 + EVI_scaled + condition + nCovered + session*offer_scaled +
                      (1 +  condition|PtID),
                    data = IST_data_exAC, family = binomial(link = "logit"))

m1d.sample <- glmer(ptSampled ~ 1 + EVI_scaled + condition + nCovered + session*offer_scaled +
                      (1 +  EVI_scaled + condition|PtID),
                    data = IST_data_exAC, family = binomial(link = "logit"))

# m1e.sample <- glmer(ptSampled ~ 1 + EVI_scaled + condition + nCovered + session*offer_scaled +
#                       (1 +  EVI_scaled + nCovered|PtID),
#                     data = IST_data_exAC, family = binomial(link = "logit"))

m1f.sample <- glmer(ptSampled ~ 1 + EVI_scaled + condition + nCovered + session*offer_scaled +
                      (1 +  EVI_scaled + condition + offer_scaled|PtID),
                    data = IST_data_exAC, family = binomial(link = "logit"))

# m1g.sample <- glmer(ptSampled ~ 1 + EVI_scaled + condition + nCovered + session*offer_scaled +
#                       (1 +  EVI_scaled + condition + nCovered|PtID),
#                     data = IST_data_exAC, family = binomial(link = "logit"))

# m1h.sample <- glmer(ptSampled ~ 1 + EVI_scaled + condition + nCovered + session*offer_scaled +
#                       (1 +  EVI_scaled + condition + offer_scaled + session |PtID),
#                     data = IST_data_exAC, family = binomial(link = "logit"))

# m1i.sample <- glmer(ptSampled ~ 1 + EVI_scaled + condition + nCovered + session*offer_scaled +
#                       (1 +  EVI_scaled + condition + offer_scaled*session |PtID),
#                     data = IST_data_exAC, family = binomial(link = "logit"))

anova(m1.sample, m1a.sample, m1b.sample, m1c.sample, m1d.sample, m1f.sample) # m1f is the best
summary(m1d.sample)



# Model diagnostics and output --------------------------------------------



## Get r squared
performance::r2(m1f.sample)

## Check residuals
sim_output <- simulateResiduals(m1f.sample, plot = F); plotQQunif(sim_output); plotResiduals(sim_output)
sim_output <- simulateResiduals(m1d.sample, plot = F); plotQQunif(sim_output); plotResiduals(sim_output)

## Problem here is that m1f.sample shows significant KS test on QQ plots (residuals deviate from uniformity), could be indicative of:
## - Random effect poorly supported by data
## - Overfitting

## Reverting to m1a.sample
sim_output <- simulateResiduals(m1a.sample, plot = F); plotQQunif(sim_output); plotResiduals(sim_output)

## m1a.sample does not show non-normal residuals

## Check multicollinearity
check_collinearity(m1d.sample)

## View model summary
summary(m1f.sample)
sjPlot::tab_model(m1f.sample, show.se = T)



# Models with Intolerance to Uncertainty scores ---------------------------

## Models that don't converge: m2, m4, m5

m1.sample.iut <- glmer(ptSampled ~ 1 + EVI_scaled + offer_scaled + condition + nCovered + session + IUT.total + session:offer_scaled + (1|PtID),
                   data = IST_data_exAC, family = binomial(link = "logit"))

# m2.sample.iut <- glmer(ptSampled ~ 1 + EVI_scaled + offer_scaled*condition + nCovered +session + IUT.total +  session:offer_scaled + (1|PtID),
                   # data = IST_data_exAC, family = binomial(link = "logit"))

m3.sample.iut <- glmer(ptSampled ~ 1 + EVI_scaled*condition + offer_scaled + nCovered +session + IUT.total + session:offer_scaled + (1|PtID),
                   data = IST_data_exAC, family = binomial(link = "logit"))

m4.sample.iut  <- glmer(ptSampled ~ 1 + EVI_scaled + offer_scaled + nCovered*condition +session + IUT.total + session:offer_scaled + (1|PtID),
                    data = IST_data_exAC, family = binomial(link = "logit"))

# m5.sample.iut  <- glmer(ptSampled ~ 1 + EVI_scaled + offer_scaled + nCovered +session + condition*IUT.total + session:offer_scaled + (1|PtID),
#                     data = IST_data_exAC, family = binomial(link = "logit"))

anova( m1.sample.iut, m3.sample.iut, m4.sample.iut) # m1.sample.iut is best

summary(m1.sample.iut)


## Random effect models
## Models that don't converge: m1a, m1b, m1d, m1e
## No point adding even more complex RE terms, since these single-RE models don't even converge...

# m1a.sample.iut <- glmer(ptSampled ~ 1 + EVI_scaled + condition + nCovered + IUT.total +session*offer_scaled + (1 + EVI_scaled|PtID),
#                     data = IST_data_exAC, family = binomial(link = "logit"))
 
# m1b.sample.iut <- glmer(ptSampled ~ 1 + EVI_scaled + condition + nCovered + IUT.total +session*offer_scaled +
#                       (1 +  offer_scaled|PtID),
#                     data = IST_data_exAC, family = binomial(link = "logit"))

m1c.sample.iut <- glmer(ptSampled ~ 1 + EVI_scaled + condition + nCovered + IUT.total +session*offer_scaled +
                      (1 +  condition|PtID),
                    data = IST_data_exAC, family = binomial(link = "logit"))

# m1d.sample.iut <- glmer(ptSampled ~ 1 + EVI_scaled + condition + nCovered + IUT.total +session*offer_scaled +
#                       (1 +  EVI_scaled + condition|PtID),
#                     data = IST_data_exAC, family = binomial(link = "logit"))


# m1e.sample.iut <- glmer(ptSampled ~ 1 + EVI_scaled + condition + nCovered + IUT.total +session*offer_scaled +
#                           (1 +  condition + nCovered|PtID),
#                         data = IST_data_exAC, family = binomial(link = "logit"))

anova(m1.sample.iut, m1c.sample.iut)

## Check residuals
sim_output <- simulateResiduals(m1c.sample.iut, plot = F); plotQQunif(sim_output); plotResiduals(sim_output)
summary(m1c.sample.iut)
sjPlot::tab_model(m1c.sample.iut, show.se = T)


# Drop 1 (R005) analyses w/o IUT --------------------------------------------------

## Models that don't converge: m4


m1.sample.drop <- glmer(ptSampled ~ 1 + EVI_scaled + offer_scaled + condition + nCovered + session + session:offer_scaled + (1|PtID),
                   data = IST_data_exAC[PtID != 'R005'], family = binomial(link = "logit"))

m2.sample.drop <- glmer(ptSampled ~ 1 + EVI_scaled + offer_scaled*condition + nCovered +session + session:offer_scaled + (1|PtID),
                   data = IST_data_exAC[PtID != 'R005'], family = binomial(link = "logit"))

m3.sample.drop <- glmer(ptSampled ~ 1 + EVI_scaled*condition + offer_scaled + nCovered +session + session:offer_scaled + (1|PtID),
                   data = IST_data_exAC[PtID != 'R005'], family = binomial(link = "logit"))

m4.sample.drop  <- glmer(ptSampled ~ 1 + EVI_scaled + offer_scaled + nCovered*condition +session + session:offer_scaled + (1|PtID),
                    data = IST_data_exAC[PtID != 'R005'], family = binomial(link = "logit"))


anova(m1.sample.drop, m2.sample.drop, m3.sample.drop)
summary(m1.sample.drop)


# Random effects ----------------------------------------------------------


## Interaction main effects do not sig. improve model.
## Next step: Test increasingly complex random effects structure

### Models that don't converge or singularity issues: m1e, m1g, m1h, m1i
### Based off AIC/BIC, m1f wins

m1a.sample.drop<- glmer(ptSampled ~ 1 + EVI_scaled + condition + nCovered + session*offer_scaled + (1 + EVI_scaled|PtID),
                    data = IST_data_exAC[PtID != "R005"], family = binomial(link = "logit"))


m1b.sample.drop<- glmer(ptSampled ~ 1 + EVI_scaled + condition + nCovered + session*offer_scaled +
                      (1 +  offer_scaled|PtID),
                    data = IST_data_exAC[PtID != "R005"], family = binomial(link = "logit"))

m1c.sample.drop<- glmer(ptSampled ~ 1 + EVI_scaled + condition + nCovered + session*offer_scaled +
                      (1 +  condition|PtID),
                    data = IST_data_exAC[PtID != "R005"], family = binomial(link = "logit"))

m1d.sample.drop<- glmer(ptSampled ~ 1 + EVI_scaled + condition + nCovered + session*offer_scaled +
                      (1 +  EVI_scaled + condition|PtID),
                    data = IST_data_exAC[PtID != "R005"], family = binomial(link = "logit"))

# m1e.sample.drop<- glmer(ptSampled ~ 1 + EVI_scaled + condition + nCovered + session*offer_scaled +
#                       (1 +  EVI_scaled + nCovered|PtID),
#                     data = IST_data_exAC[PtID != "R005"], family = binomial(link = "logit"))

m1f.sample.drop<- glmer(ptSampled ~ 1 + EVI_scaled + condition + nCovered + session*offer_scaled +
                      (1 +  EVI_scaled + condition + offer_scaled|PtID),
                    data = IST_data_exAC[PtID != "R005"], family = binomial(link = "logit"))

# m1g.sample.drop<- glmer(ptSampled ~ 1 + EVI_scaled + condition + nCovered + session*offer_scaled +
#                       (1 +  EVI_scaled + condition + nCovered|PtID),
#                     data = IST_data_exAC[PtID != "R005"], family = binomial(link = "logit"))

# m1h.sample.drop<- glmer(ptSampled ~ 1 + EVI_scaled + condition + nCovered + session*offer_scaled +
#                       (1 +  EVI_scaled + condition + offer_scaled + session |PtID),
#                     data = IST_data_exAC[PtID != "R005"], family = binomial(link = "logit"))
# 
# m1i.sample.drop<- glmer(ptSampled ~ 1 + EVI_scaled + condition + nCovered + session*offer_scaled +
#                       (1 +  EVI_scaled + condition + offer_scaled*session |PtID),
#                     data = IST_data_exAC[PtID != "R005"], family = binomial(link = "logit"))

anova(m1a.sample.drop, m1b.sample.drop, m1c.sample.drop, m1d.sample.drop, m1f.sample.drop) # m1f is the best
anova(m1a.sample.drop, m1b.sample.drop, m1c.sample.drop, m1d.sample.drop) # m1f is the best
summary(m1f.sample.drop)


# Model diagnostics (Drop 1) ----------------------------------------------

## Get r squared
performance::r2(m1f.sample)

## Check residuals
sim_output <- simulateResiduals(m1f.sample.drop, plot = F); plotQQunif(sim_output); plotResiduals(sim_output)
sim_output <- simulateResiduals(m1d.sample.drop, plot = F); plotQQunif(sim_output); plotResiduals(sim_output)

summary(m1d.sample.drop)
sjPlot::tab_model(m1d.sample.drop, show.se = T)
