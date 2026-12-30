# Comparison of the original brms main model and the 
# subsequent model including elapsed time
# Model comparison --------------------------------------------------------

library(brms)
library(loo)
library(data.table)
library(here)

## Load fitted models
load(here("output", "brms_models.RData"))
m1.sample.time.brms <- readRDS(here("output", "2e_time_elapsed", "m1.sample.time.brms.rds"))

## Inspect model formulas
formula(m1.sample.brms)
formula(m1.sample.time.brms)

## Extract model data
data.original <- as.data.table(copy(m1.sample.brms$data))
data.time <- as.data.table(copy(m1.sample.time.brms$data))

## Check observation counts
nrow(data.original)
nrow(data.time)

## Inspect participant-session ordering
head(unique(data.original[, .(PtID, condition, session)]), 10)
head(unique(data.time[, .(PtID, condition, session)]), 10)

## Extract variables shared across both models
shared_vars <- c("PtID", "condition", "session", "ptSampled",
                 "EVI_scaled", "offer_scaled", "IUT.total", "nCovered")

check.original <- data.original[, ..shared_vars]
check.time <- data.time[, ..shared_vars]

## Standardise categorical variable classes
check.original[, PtID := as.character(PtID)]
check.original[, condition := as.character(condition)]
check.original[, session := as.character(session)]

check.time[, PtID := as.character(PtID)]
check.time[, condition := as.character(condition)]
check.time[, session := as.character(session)]

## Verify identical observations irrespective of row ordering
fsetequal(check.original, check.time, all = TRUE)

## Identify discrepancies, if any
fsetdiff(check.original, check.time, all = TRUE)
fsetdiff(check.time, check.original, all = TRUE)

## Stop if analytical datasets differ
stopifnot(fsetequal(check.original, check.time, all = TRUE))

## Use identically ordered evaluation data for both models
comparison_data <- as.data.frame(m1.sample.time.brms$data)


# WAIC comparison ---------------------------------------------------------

## Calculate WAIC
waic.original <- waic(m1.sample.brms, newdata = comparison_data)
waic.time <- waic(m1.sample.time.brms, newdata = comparison_data)

## Inspect estimates
print(waic.original)
print(waic.time)

## Compare models
waic.comparison <- loo_compare(list(Original = waic.original,
                                    Time_adjusted = waic.time))

print(waic.comparison, simplify = FALSE)

## Calculate WAIC difference (positive values favour time-adjusted model)
delta.waic <- waic.original$estimates["waic", "Estimate"] -
  waic.time$estimates["waic", "Estimate"]

delta.waic


# PSIS-LOO comparison -----------------------------------------------------

## Calculate PSIS-LOO
loo.original <- loo(m1.sample.brms, newdata = comparison_data, cores = 4)
loo.time <- loo(m1.sample.time.brms, newdata = comparison_data, cores = 4)

## Inspect estimates
print(loo.original)
print(loo.time)

## Compare models
loo.comparison <- loo_compare(list(Original = loo.original,
                                   Time_adjusted = loo.time))

print(loo.comparison, simplify = FALSE)

## Calculate LOOIC difference (positive values favour time-adjusted model)
delta.looic <- loo.original$estimates["looic", "Estimate"] -
  loo.time$estimates["looic", "Estimate"]

delta.looic


# Pareto k diagnostics ----------------------------------------------------

## Inspect diagnostic tables
pareto_k_table(loo.original)
pareto_k_table(loo.time)

## Extract Pareto k values
k.original <- pareto_k_values(loo.original)
k.time <- pareto_k_values(loo.time)

## Maximum Pareto k
max(k.original)
max(k.time)

## Number of observations exceeding k = 0.7
sum(k.original > 0.7)
sum(k.time > 0.7)

## Identify influential observations
comparison_data[which(k.original > 0.7), ]
comparison_data[which(k.time > 0.7), ]

## Visual inspection
plot(loo.original, diagnostic = "k")
plot(loo.time, diagnostic = "k")


# Summarise model comparisons ---------------------------------------------

model.comparison <- data.table(
  Model = c("Original", "Time-adjusted"),
  WAIC = c(waic.original$estimates["waic", "Estimate"],
           waic.time$estimates["waic", "Estimate"]),
  p_WAIC = c(waic.original$estimates["p_waic", "Estimate"],
             waic.time$estimates["p_waic", "Estimate"]),
  LOOIC = c(loo.original$estimates["looic", "Estimate"],
            loo.time$estimates["looic", "Estimate"]),
  p_LOO = c(loo.original$estimates["p_loo", "Estimate"],
            loo.time$estimates["p_loo", "Estimate"]),
  ELPD_LOO = c(loo.original$estimates["elpd_loo", "Estimate"],
               loo.time$estimates["elpd_loo", "Estimate"]),
  Max_Pareto_k = c(max(k.original), max(k.time)),
  N_Pareto_k_above_0.7 = c(sum(k.original > 0.7), sum(k.time > 0.7))
)

print(model.comparison)


# Save results ------------------------------------------------------------

save(waic.original, waic.time, waic.comparison,
     loo.original, loo.time, loo.comparison,
     delta.waic, delta.looic, model.comparison,
     file = here("output", "2e_time_elapsed", "model_comparisons.RData"))

fwrite(model.comparison,
       here("output", "2e_time_elapsed", "model_comparison.csv"))

beepr::beep("coin")