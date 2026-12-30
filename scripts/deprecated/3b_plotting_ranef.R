
# Load in -----------------------------------------------------------------


library(lme4)
library(tibble)
library(ggplot2)
library(dplyr)



# For m1f -----------------------------------------------------------------


# Extract random effects (just for PtID)
re_list <- ranef(m1f.sample)$PtID


# Log odds plot

if ("conditionSR" %in% colnames(re_list)) {
  re_condition <- tibble(
    PtID = rownames(re_list),
    condition_slope = re_list[, "conditionSR"]
  )
  

  
  # Plot it
  ggplot(re_condition, aes(x = reorder(PtID, condition_slope), y = condition_slope)) +
    geom_col(fill = "steelblue") +
    geom_hline(yintercept = 0, linetype = "dashed", colour = "red") +
    coord_flip() +
    labs(
      title = "Subject-Specific Slopes for Sleep Restriction (conditionSR)",
      x = "Participant ID",
      y = "Random Slope for conditionSR"
    ) +
    theme_minimal()
} else {
  message("No random slope for conditionSR found in the model.")
}

# Odds ratio plot
if ("conditionSR" %in% colnames(re_list)) {
  re_condition <- tibble(
    PtID = rownames(re_list),
    condition_logodds = re_list[, "conditionSR"],
    condition_OR = exp(re_list[, "conditionSR"])  # exponentiate to get odds ratio
  )
  
  # Plot
  ggplot(re_condition, aes(x = reorder(PtID, condition_OR), y = condition_OR)) +
    geom_col(fill = "steelblue") +
    geom_hline(yintercept = 1, linetype = "dashed", colour = "red") +
    coord_flip() +
    labs(
      title = "Sampling Odds for Sleep Restricted, relative to Well-Rested Condition",
      x = "Participant ID",
      y = "Odds Ratio"
    ) +
    theme_minimal()
} else {
  message("No random slope for conditionSR found in the model.")
}



# for IUT model -----------------------------------------------------------


# Extract random effects (just for PtID)
re_list <- ranef(m1c.sample.iut)$PtID


# Log odds plot

if ("conditionSR" %in% colnames(re_list)) {
  re_condition <- tibble(
    PtID = rownames(re_list),
    condition_slope = re_list[, "conditionSR"]
  )
  
  
  
  # Plot it
  ggplot(re_condition, aes(x = reorder(PtID, condition_slope), y = condition_slope)) +
    geom_col(fill = "steelblue") +
    geom_hline(yintercept = 0, linetype = "dashed", colour = "red") +
    coord_flip() +
    labs(
      title = "Subject-Specific Slopes for Sleep Restriction (conditionSR)",
      x = "Participant ID",
      y = "Random Slope for conditionSR"
    ) +
    theme_minimal()
} else {
  message("No random slope for conditionSR found in the model.")
}

# Odds ratio plot
if ("conditionSR" %in% colnames(re_list)) {
  re_condition <- tibble(
    PtID = rownames(re_list),
    condition_logodds = re_list[, "conditionSR"],
    condition_OR = exp(re_list[, "conditionSR"])  # exponentiate to get odds ratio
  )
  
  # Plot
  ggplot(re_condition, aes(x = reorder(PtID, condition_OR), y = condition_OR)) +
    geom_col(fill = "steelblue") +
    geom_hline(yintercept = 1, linetype = "dashed", colour = "red") +
    coord_flip() +
    labs(
      title = "Sampling Odds for Sleep Restricted, relative to Well-Rested Condition",
      x = "Participant ID",
      y = "Odds Ratio"
    ) +
    theme_minimal()
} else {
  message("No random slope for conditionSR found in the model.")
}


