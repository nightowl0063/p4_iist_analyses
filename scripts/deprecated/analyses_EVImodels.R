
# EVI models --------------------------------------------------------------


m1.sample <- glmer(ptSampled ~ 1 + EVI_scaled + offer_scaled + condition + session:offer_scaled + (1|PtID),
                   data = IST_data_exAC, family = binomial(link = "logit"))

m2.sample <- glmer(ptSampled ~ 1 + EVI_scaled + offer_scaled*condition + session:offer_scaled + (1|PtID),
                   data = IST_data_exAC, family = binomial(link = "logit"))

m3.sample <- glmer(ptSampled ~ 1 + EVI_scaled*condition + offer_scaled + session:offer_scaled + (1|PtID),
                   data = IST_data_exAC, family = binomial(link = "logit"))


anova(m1.sample, m2.sample, m3.sample) # Best model is m1.sample
summary(m1.sample)

## Interaction main effects do not sig. improve model.
## Next step: Test increasingly complex random effects structure

### Models that don't converge or singularity issues: m1b
### Based off AIC/BIC, m1f beats m1a/m1c/m1d/m1e

m1a.sample <- glmer(ptSampled ~ 1 + EVI_scaled + condition + session*offer_scaled + (1 + EVI_scaled|PtID),
                    data = IST_data_exAC, family = binomial(link = "logit"))
 
# m1b.sample <- glmer(ptSampled ~ 1 + EVI_scaled + condition + session*offer_scaled +
#                       (1 +  offer_scaled|PtID),
#                     data = IST_data_exAC, family = binomial(link = "logit"))

m1c.sample <- glmer(ptSampled ~ 1 + EVI_scaled + condition + session*offer_scaled +
                      (1 +  condition|PtID),
                    data = IST_data_exAC, family = binomial(link = "logit"))

m1d.sample <- glmer(ptSampled ~ 1 + EVI_scaled + condition + session*offer_scaled +
                      (1 +  EVI_scaled + condition|PtID),
                    data = IST_data_exAC, family = binomial(link = "logit"))

m1e.sample <- glmer(ptSampled ~ 1 + EVI_scaled + condition + session*offer_scaled +
                      (1 +  EVI_scaled + condition + offer_scaled|PtID),
                    data = IST_data_exAC, family = binomial(link = "logit"))

anova(m1a.sample, m1c.sample, m1d.sample, m1e.sample) # m1e is the best
summary(m1e.sample)


# Model diagnostics and output --------------------------------------------


## Get r squared
r.squaredGLMM(m1f.sample)

## Check residuals
sim_output <- simulateResiduals(m1f.sample, plot = F); plotQQunif(sim_output); plotResiduals(sim_output)

## Check multicollinearity
check_collinearity(m1f.sample)

## View model summary
sjPlot::tab_model(m1f.sample, show.se = T)


# Marginal means ----------------------------------------------------------

m1f.emm <- emmeans(m1f.sample, specs= ~offer_scaled*condition*session, at = list(offer_scaled=c(-1.2, 0, 1.2)), type = "link")
m1f.contrast <- emmeans(m1f.sample, pairwise ~ condition|offer_scaled, at = list(offer_scaled=c(-1, 0, 1)), type = "link", adjust = "bonferroni")
summary(m1f.contrast)
confint(m1f.contrast, method = "Wald")

m1a.sample.a <- glmer(ptSampled ~ 1 + EI_scaled + condition + session*offer_scaled + (1 + EI_scaled|PtID),
                      data = IST_data_exAC[offer_scaled <=-1], family = binomial(link = "logit"))
m1a.sample.b <- glmer(ptSampled ~ 1 + EI_scaled + condition*offer_scaled + session*offer_scaled + (1 + EI_scaled|PtID),
                      data = IST_data_exAC[offer_scaled >-1 & offer_scaled < 1], family = binomial(link = "logit"))
m1a.sample.c <- glmer(ptSampled ~ 1 + EI_scaled + condition + session*offer_scaled + (1 + EI_scaled|PtID),
                      data = IST_data_exAC[offer_scaled >=1], family = binomial(link = "logit"))


