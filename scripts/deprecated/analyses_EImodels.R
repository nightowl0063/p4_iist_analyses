
## ++++++++++++++++++++++++++++++++++++++++++
## Expected information models

m1.sample.EI<- glmer(ptSampled ~ 1 + EI_scaled + offer_scaled + condition + session + (1|PtID),
                   data = IST_data_exAC, family = binomial(link = "logit"))
m2.sample.EI<- glmer(ptSampled ~ 1 + EI_scaled + offer_scaled + condition + session*offer_scaled + (1|PtID),
                   data = IST_data_exAC, family = binomial(link = "logit"))
m3.sample.EI<- glmer(ptSampled ~ 1 + EI_scaled + offer_scaled*condition + session*offer_scaled + (1|PtID),
                   data = IST_data_exAC, family = binomial(link = "logit"))
m4.sample.EI<- glmer(ptSampled ~ 1 + EI_scaled*condition + offer_scaled + session*offer_scaled + (1|PtID),
                   data = IST_data_exAC, family = binomial(link = "logit"))

anova(m1.sample.EI, m2.sample.EI, m3.sample.EI, m4.sample.EI) # Best model is m1.sample.EI
summary(m1.sample.EI)



## Test increasingly complex random effects structure
### Models that don't converge or w singularity issues have been commented out: m1b, m1d
### Model comparisons show m1a beats m1c, m1d beats m1a

m1a.sample.EI<- glmer(ptSampled ~ 1 + EI_scaled + condition + session*offer_scaled + (1 + EI_scaled|PtID),
                    data = IST_data_exAC, family = binomial(link = "logit"))

# m1b.sample.EI<- glmer(ptSampled ~ 1 + EI_scaled + condition + session*offer_scaled +
#                       (1 + EI_scaled + offer_scaled|PtID),
#                     data = IST_data_exAC, family = binomial(link = "logit"))

m1c.sample.EI<- glmer(ptSampled ~ 1 + EI_scaled + condition + session*offer_scaled +
                      (1 +  offer_scaled|PtID),
                    data = IST_data_exAC, family = binomial(link = "logit"))

m1d.sample.EI<- glmer(ptSampled ~ 1 + EI_scaled + condition + session*offer_scaled +
                      (1 +  EI_scaled + condition|PtID),
                    data = IST_data_exAC, family = binomial(link = "logit"))

# m1g.sample.EI<- glmer(ptSampled ~ 1 + EI_scaled + condition + session*offer_scaled +
#                       (1 + session*offer_scaled|PtID),
#                     data = IST_data_exAC, family = binomial(link = "logit"))

anova(m1a.sample.EI, m1d.sample.EI) # m1d is the best
summary(m1d.sample)

# Model diagnostics and output --------------------------------------------


## Get r squared
r.squaredGLMM(m3a.sample)

## Check residuals
sim_output <- simulateResiduals(m3a.sample, plot = F); plotQQunif(sim_output); plotResiduals(sim_output)

## Check multicollinearity
check_collinearity(m3a.sample)

## View model summary
sjPlot::tab_model(m3a.sample, show.se = T)


# Marginal means ----------------------------------------------------------

m3a.emm <- emmeans(m3a.sample, specs= ~offer_scaled*condition*session, at = list(offer_scaled=c(-1.2, 0, 1.2)), type = "link")
m3a.contrast <- emmeans(m3a.sample, pairwise ~ condition|offer_scaled, at = list(offer_scaled=c(-1, 0, 1)), type = "link", adjust = "bonferroni")
summary(m3a.contrast)
confint(m3a.contrast, method = "Wald")

m3a.sample.a <- glmer(ptSampled ~ 1 + EI_scaled + condition + session*offer_scaled + (1 + EI_scaled|PtID),
                      data = IST_data_exAC[offer_scaled <=-1], family = binomial(link = "logit"))
m3a.sample.b <- glmer(ptSampled ~ 1 + EI_scaled + condition*offer_scaled + session*offer_scaled + (1 + EI_scaled|PtID),
                      data = IST_data_exAC[offer_scaled >-1 & offer_scaled < 1], family = binomial(link = "logit"))
m3a.sample.c <- glmer(ptSampled ~ 1 + EI_scaled + condition + session*offer_scaled + (1 + EI_scaled|PtID),
                      data = IST_data_exAC[offer_scaled >=1], family = binomial(link = "logit"))