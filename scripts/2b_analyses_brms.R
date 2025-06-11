# Load in -----------------------------------------------------------------

## Packages for modelling/data wrangling
require(dplyr)
require(data.table)
require(brms)
require(bayestestR)
require(cmdstanr)
require(emmeans)

## Packages for plotting
require(ggplot2)
require(ggsignif)
require(ggpubr)
require(extrafont)

## Set cmdstan path according to machine used
system_cmdstan_path <- c("C:/Users/aarka/Documents/.cmdstan/cmdstan-2.32.0", 
                         "C:/Users/jeryl/.cmdstan/cmdstan-2.36.0")
for (path in system_cmdstan_path){
  if (file.exists(path)){
    set_cmdstan_path(path)
  }
}

# !! Note: Run data merging script beforehand !!

# Prep the data for brms --------------------------------------------------

brm_data <- na.omit(IST_data_exAC)


# Fit model ---------------------------------------------------------------

## VARIABLES OF INTEREST ##
## Task variables: EVI_scaled, offer_scaled
## Testing session variables: condition
## Interactions: condition:offer_scaled, condition:EVI_scaled
## Covariates (to control for, not of primary interest): IUT.total, nCovered, session, session:offer_scaled

## Random effects of interest correspond to variables of interest

#/////////////////
# MODEL 1 #
#////////////////

get_prior(
  formula = ptSampled ~ 1 + 
    EVI_scaled + offer_scaled + condition +
    condition:offer_scaled + condition:EVI_scaled +
    IUT.total + nCovered + session + session:offer_scaled +
    (1 + EVI_scaled + offer_scaled + condition| PtID),
  data = brm_data,
  family = bernoulli()
)

if (TRUE){
  m1.sample.brms <- brm(data = brm_data,
                      formula = ptSampled ~ 1 + 
                        EVI_scaled + offer_scaled + condition +                             ## Main effects
                        condition:session + condition:offer_scaled + condition:EVI_scaled + ## Interactions of interest
                        IUT.total + nCovered + session + session:offer_scaled +             ## Control covariates 
                        (1 + EVI_scaled + offer_scaled + condition| PtID),                  ## Random effects
                      family = bernoulli(),
                      
                      prior = c(
                        # Main effects
                        prior(normal(0, 1), coef = "EVI_scaled"),
                        prior(normal(0, 1), coef = "offer_scaled"),
                        prior(normal(0, 1), coef = "conditionSR"),
                        prior(normal(0, 1), coef = "IUT.total"),
                        prior(normal(0, 1), coef = "nCovered"),
                        prior(normal(0, 1), coef = "sessionsecond"),
                        
                        # Interactions
                        prior(normal(0, 1), coef = "EVI_scaled:conditionSR"),
                        prior(normal(0, 1), coef = "offer_scaled:conditionSR"),
                        prior(normal(0, 1), coef = "offer_scaled:sessionsecond"),
                        
                        # Intercept
                        prior(normal(0, 5), class = "Intercept"),
                        
                        # Random effects
                        prior(exponential(1), class = "sd"),
                        prior(lkj(2), class = "cor")
                      ),
                      
                      warmup = 1000,
                      iter = 4000,
                      chains = 4,
                      init = "random",
                      cores = 4,
                      control = list(adapt_delta = .99),
                      backend = "cmdstanr"
                      )
  
  beepr::beep('coin')
}

## Get summary and sjPlot table
summary(m1.sample.brms)
sjPlot::tab_model(m1.sample.brms, show.se = T)
performance::r2(m1.sample.brms) ## Get marginal/conditional R2

##  Compute 95% HDI for fixed effects
m1.posterior <- as_draws_df(m1.sample.brms)
bayestestR::hdi(m1.posterior, effects = "fixed", ci = .95)


#/////////////////////////////////////////////////////////////////
# MODEL 2 #
## Model with random effects of important interactions
#////////////////////////////////////////////////////////////////

if (TRUE){
  m2.sample.brms <- brm(data = brm_data,
                       formula = ptSampled ~ 1 + 
                         EVI_scaled + offer_scaled + condition +                             ## Main effects
                         condition:session + condition:offer_scaled + condition:EVI_scaled + ## Interactions of interest
                         IUT.total + nCovered + session + session:offer_scaled +             ## Control covariates 
                         (1 + EVI_scaled + offer_scaled + condition + condition:session + condition:offer_scaled + condition:EVI_scaled | PtID),                  ## Random effects
                       family = bernoulli(),
                       
                       prior = c(
                         # Main effects
                         prior(normal(0, 1), coef = "EVI_scaled"),
                         prior(normal(0, 1), coef = "offer_scaled"),
                         prior(normal(0, 1), coef = "conditionSR"),
                         prior(normal(0, 1), coef = "IUT.total"),
                         prior(normal(0, 1), coef = "nCovered"),
                         prior(normal(0, 1), coef = "sessionsecond"),
                         
                         # Interactions
                         prior(normal(0, 1), coef = "EVI_scaled:conditionSR"),
                         prior(normal(0, 1), coef = "offer_scaled:conditionSR"),
                         prior(normal(0, 1), coef = "offer_scaled:sessionsecond"),
                         
                         # Intercept
                         prior(normal(0, 5), class = "Intercept"),
                         
                         # Random effects
                         prior(exponential(1), class = "sd"),
                         prior(lkj(2), class = "cor")
                       ),
                       
                       warmup = 1000,
                       iter = 4000,
                       chains = 4,
                       init = "random",
                       cores = 4,
                       control = list(adapt_delta = .99),
                       backend = "cmdstanr"
  )
  
  beepr::beep('coin')
}

## Get summary and sjPlot table
summary(m2.sample.brms)
sjPlot::tab_model(m2.sample.brms, show.se = T)

# Model comparisons -------------------------------------------------------

waic1 <- waic(m1.sample.brms)
waic2 <- waic(m2.sample.brms)
loo_compare(waic1, waic2)

## Note: These comparisons using WAICs show both models are statistically 
## equivalent. For the sake of parsimony, we interpret model 1 without the
## random effects of interaction terms.

# Save brms models into Rdata ---------------------------------------------

save(m1.sample.brms, file = "output/brms_models.RData")

# GET MARGINAL MEANS VIA EMMEANS ------------------------------------------

## Interaction of interest is the significant condition x session interaction

## Get estimated marginal means (on response scale i.e., probability)
m1.emmeans <- emmeans(m1.sample.brms, ~ condition * session, type = "response")
summary(m1.emmeans, type = "response")

## Get pariwise comparisons
pairs(m1.emmeans, type = "response")
