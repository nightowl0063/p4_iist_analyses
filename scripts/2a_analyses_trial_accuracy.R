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

# !! Note: Run data merging script beforehand !!

# Descriptives ------------------------------------------------------------

# Create ptCorrect column
IST_data_exAC[,ptCorrect:=as.integer()]

for (pt_x in unique(IST_data_exAC$PtID)){
  temp <- IST_data_exAC[PtID == pt_x]
  isCorrect <- c()
  for(row_x in 1:nrow(temp)){
    if (temp[row_x, trial_id]== 1){
      if (temp[row_x, coins] - 100 > 0){
        isCorrect <- c(isCorrect, 1)
      } else{
        isCorrect <-c(isCorrect, 0)
      }
    } else{
      if(temp[row_x, coins] - temp[(row_x-1), coins] > 0 ){
        isCorrect <- c(isCorrect, 1)
      } else {
        isCorrect <- c(isCorrect, 0)
      }
    }
  }
  IST_data_exAC[PtID==pt_x, 'ptCorrect'] <- isCorrect
}

## Check mean accuracy
avg_correct <- IST_data_exAC[PtID != "R005", .(mean(ptCorrect), sd(ptCorrect)), by = .(PtID, condition)]
names(avg_correct) <- c("PtID", "condition", "meanCorrect", "sdCorrect")

### Mean accuracy for WR condition
mean(avg_correct[condition == "WR"]$meanCorrect)
sd(avg_correct[condition == "WR"]$meanCorrect)
### Mean accuracy for SR condition
mean(avg_correct[condition == "SR"]$meanCorrect)
sd(avg_correct[condition == "SR"]$meanCorrect)
### Mean accuracy across both conditions
mean(avg_correct$meanCorrect)
sd(avg_correct$meanCorrect)

# Models ------------------------------------------------------------------

## Models with singular fit issues : m1a, m1b, m1c
m1.accuracy <- glmer(ptCorrect ~ 1 + condition + session + (1|PtID), data = IST_data_exAC[PtID!="R005"], family = binomial(link = "logit"))
m2.accuracy <- glmer(ptCorrect ~ 1 + condition * session + (1|PtID), data = IST_data_exAC[PtID!="R005"], family = binomial(link = "logit"))

## Model comparison: no significant interaction effect
anova(m1.accuracy, m2.accuracy)

# m1a.accuracy <- glmer(ptCorrect ~ 1 + condition + session + (1 + condition|PtID), data = IST_data_exAC, family = binomial(link = "logit"))
# m1b.accuracy <- glmer(ptCorrect ~ 1 + condition + session + (1 + session|PtID), data = IST_data_exAC, family = binomial(link = "logit"))

summary(m1.accuracy)
sjPlot::tab_model(m1.accuracy)
performance::r2(m1.accuracy)
confint(m1.accuracy, method = "Wald")


## Check normality of residuals
sim_output <- simulateResiduals(m1.accuracy, plot = F); plotQQunif(sim_output); plotResiduals(sim_output)

## m1a.sample does not show non-normal residuals

## Check multicollinearity
check_collinearity(m1.accuracy)
