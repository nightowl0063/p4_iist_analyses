# Load in -----------------------------------------------------------------

library(data.table)
library(brms)
library(cmdstanr)

# Prepare the analysis sample ---------------------------------------------

if (!exists("IST_data_exAC")) load("output/all_trial_data.RData")

out <- "output/4a_economic"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

tol <- 1e-8

## Exclude R005 and retain relevant variables
## Attention-check trials already excluded in IST_data_exAC
economic_data <- as.data.table(IST_data_exAC)[PtID != "R005",
                                              .(PtID = as.character(PtID), condition, session, trial_id,
                                                coins, ptSampled, EVI, offer)]

## Set reference categories
economic_data[, condition := factor(condition, levels = c("WR", "SR"))]
economic_data[, session := factor(session, levels = c("first", "second"))]

contrasts(economic_data$condition) <- contr.treatment(c("WR", "SR"))
contrasts(economic_data$session) <- contr.treatment(c("first", "second"))

## Check participant and trial counts
session_counts <- economic_data[, .N, by = .(PtID, condition, session)]

print(session_counts[, .(sessions = .N, trials = sum(N)),
                     by = .(condition, session)])

stopifnot(!anyNA(economic_data[, .(PtID, condition, session, trial_id,
                                   ptSampled, EVI, offer)]),
          uniqueN(economic_data$PtID) == 35L,
          nrow(session_counts) == 67L,
          all(session_counts$N == 64L),
          all(economic_data$ptSampled %in% 0:1),
          !anyDuplicated(economic_data, by = c("PtID", "session", "trial_id")))

## Check against participants included in main analysis
if (!exists("m1.sample.time.brms") &&
    file.exists("output/2e_time_elapsed/m1.sample.time.brms.rds")) {
  m1.sample.time.brms <- readRDS("output/2e_time_elapsed/m1.sample.time.brms.rds")
}

if (exists("m1.sample.time.brms")) {
  main_counts <- as.data.table(m1.sample.time.brms$data)[,
                                                         .N, by = .(PtID, condition, session)]
  
  main_counts[, PtID := as.character(PtID)]
  main_counts[, condition := factor(condition, levels = c("WR", "SR"))]
  main_counts[, session := factor(session, levels = c("first", "second"))]
  
  stopifnot(fsetequal(session_counts, main_counts))
}

# Prepare data for economic analyses --------------------------------------

## Final in-game coin balances
total_coins_data <- economic_data[trial_id == 70,
                                  .(PtID, condition, session, coins)]

stopifnot(nrow(total_coins_data) == nrow(session_counts),
          all(is.finite(total_coins_data$coins)))

## Calculate net EVI using unstandardised EVI and sampling costs
analysis_data <- economic_data[, .(PtID, condition, session, trial_id,
                                   ptSampled, net_evi = EVI - offer)]

stopifnot(all(is.finite(analysis_data$net_evi)))

## Check and exclude trials involving economic indifference
print(analysis_data[, .(ties_excluded = sum(abs(net_evi) <= tol))])

analysis_data <- analysis_data[abs(net_evi) > tol]

## Absolute magnitude and direction of net EVI
analysis_data[, abs_net_evi := abs(net_evi)]
analysis_data[, net_evi_positive := as.integer(net_evi > 0)]

## Optimal choice = sample when net EVI positive, decline when negative
analysis_data[, optimal_choice := as.integer(ptSampled == net_evi_positive)]


# 1. FINAL IN-GAME COIN BALANCES ------------------------------------------

m_coins_brms <- brm(
  formula = coins ~ condition * session + (1 | PtID),
  data = total_coins_data,
  family = gaussian(),
  
  prior = c(
    prior(normal(0, 150), class = "b"),
    prior(normal(2300, 500), class = "Intercept"),
    prior(exponential(0.01), class = "sd"),
    prior(exponential(0.01), class = "sigma")
  ),
  
  chains = 4,
  iter = 4000,
  warmup = 1000,
  cores = 4,
  seed = 4101,
  backend = "cmdstanr",
  control = list(adapt_delta = .99)
)

## Model summary
print(summary(m_coins_brms))

## Save model
saveRDS(m_coins_brms, file.path(out, "m_coins_brms.rds"))


# 2. ECONOMIC OPTIMALITY OF SAMPLING DECISIONS ----------------------------

m_optimal_brms_1 <- brm(
  formula = optimal_choice ~ condition * session +
    abs_net_evi + net_evi_positive +
    (1 + condition | PtID),
  data = analysis_data,
  family = bernoulli(link = "logit"),
  
  prior = c(
    prior(normal(0, 1), class = "b"),
    prior(student_t(3, 0, 2.5), class = "Intercept"),
    prior(exponential(1), class = "sd"),
    prior(lkj(2), class = "cor")
  ),
  
  chains = 4,
  iter = 4000,
  warmup = 1000,
  cores = 4,
  seed = 4102,
  backend = "cmdstanr",
  control = list(adapt_delta = .99)
)

## Model summary
print(summary(m_optimal_brms_1))

## Save model
saveRDS(m_optimal_brms_1, file.path(out, "m_optimal_brms_1.rds"))


# 3. POSTERIOR CONTRASTS --------------------------------------------------

## Extract posterior draws
coin_draws <- fixef(m_coins_brms, summary = FALSE)
optimal_draws <- fixef(m_optimal_brms_1, summary = FALSE)

## Final coin balances: SR minus WR
coin_first <- coin_draws[, "conditionSR"]
coin_second <- coin_first + coin_draws[, "conditionSR:sessionsecond"]

## Optimal sampling: SR minus WR (log odds)
optimal_first <- optimal_draws[, "conditionSR"]
optimal_second <- optimal_first + optimal_draws[, "conditionSR:sessionsecond"]

## Combine posterior draws
contrast_draws <- rbind(
  data.table(outcome = "Final balance (coins)",
             first = coin_first, second = coin_second),
  data.table(outcome = "Optimal choice (log odds)",
             first = optimal_first, second = optimal_second)
)

## Overall SR minus WR, averaged equally across sessions
contrast_draws[, overall := (first + second) / 2]

## SR-first minus WR-first participant groups
## Reverse the sign for session 2 due to crossover design
contrast_draws[, order_first := first]
contrast_draws[, order_second := -second]

## Reshape for summarising posterior contrasts
long_draws <- melt(contrast_draws,
                   id.vars = "outcome",
                   variable.name = "contrast",
                   value.name = "estimate",
                   variable.factor = FALSE)

## Posterior medians, 95% credible intervals and posterior probabilities
economic_contrasts <- long_draws[, .(
  median = median(estimate),
  lower_CrI = quantile(estimate, .025, names = FALSE),
  upper_CrI = quantile(estimate, .975, names = FALSE),
  Pr_positive = mean(estimate > 0)
), by = .(outcome, contrast)]

## Label comparisons
economic_contrasts[, comparison := fifelse(
  contrast %in% c("order_first", "order_second"),
  "SR-first minus WR-first", "SR minus WR"
)]

economic_contrasts[, contrast := sub("^order_", "", contrast)]

setcolorder(economic_contrasts, c("outcome", "comparison", "contrast"))

## Display and save results
print(economic_contrasts)

fwrite(economic_contrasts, file.path(out, "economic_contrasts.csv"))