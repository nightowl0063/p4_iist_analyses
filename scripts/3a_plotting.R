# Load in -----------------------------------------------------------------

require(ggplot2)   
require(ggeffects)
require(extrafont)
require(data.table)

# font_import() # Only run if installed new fonts (TTF files)
# fonttable()   # See all available fonts
loadfonts()     # Load all extra fonts

# MARGINAL MEANS PLOT (BRMS MODEL) ----------------------------------------

## Ensure condition and session are factors (if not already)
# IST_data_exAC$condition <- factor(IST_data_exAC$condition, labels = c("WR", "SR"), levels = c("WR", "SR"))
# IST_data_exAC$session <- factor(IST_data_exAC$session, labels = c("first", "second"), levels = c("first", "second"))

## Convert to data frame for plotting
m1.emmeans.dt <- as.data.table(m1.emmeans)


## Bar plot: Probability of sampling in each condition/session
m1.emmeans.plot <- ggplot(m1.emmeans.dt, aes(x = session, y = response, fill = condition)) +
  geom_bar(stat = "identity", position = position_dodge(width = .6), width = .5, linewidth = .8, colour = "black") +
  geom_errorbar(aes(ymin = lower.HPD, ymax = upper.HPD), position = position_dodge(0.6), width = 0.2, size = .8) +
  labs(
    # title = "Predicted Probability of Sampling by Condition and Session",
    x = "Session",
    y = "Probability of Sampling",
    fill = "Condition"
  ) +
  scale_x_discrete(labels = c("First", "Second")) + 
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, .1)) +
  scale_fill_manual(values = c("WR" = "#A2AEBB", "SR" = "#D42421"),
                    labels = c("WR", "SR")) +
  # ggpubr::theme_pubr() +
  # cowplot::theme_cowplot()+
  see::theme_modern() + 
  theme(plot.title = element_text(family = "Averia Serif Libre", size = 18),
        plot.subtitle = element_text(family = "Averia Serif Libre", size = 12),
        axis.title.x = element_text(family = "Averia Serif Libre", size = 15),
        axis.title.y = element_text(family = "Averia Serif Libre", size = 15),
        legend.title = element_text(family = "Averia Serif Libre", size = 14),
        legend.text = element_text(family = "Averia Serif Libre Light", size = 12),
  ) 

m1.emmeans.plot + 
  ggsignif::geom_signif(
    annotations = c("*", "*", "*", "*"),
    y_position = c(0.90,  .95 ,1.00, .90),
    xmin =       c(0.85,  0.85,1.15, 1.85),
    xmax =       c(1.15,  1.85,2.15, 2.15),
    tip_length = .03,
    textsize = 5,
    size = .8
  ) 

# COHERENCE ANALYSIS ------------------------------------------------------

## Plot marginal means for condition x session interaction in coherence analysis
## Convert to a data frame for plotting
m3.coh.emmeans.dt <- as.data.table(m3.coh.emmeans)

# Plot
m3.coh.plot <- ggplot(m3.coh.emmeans.dt, aes(x = session, y = rate, fill = condition)) +
  geom_bar(stat = "identity", position = position_dodge(width = .6), width = .5, linewidth = .8, colour = "black") +
  geom_errorbar(aes(ymin = rate - SE, ymax = rate + SE), width = 0.2, position = position_dodge(width = .6), linewidth = .8) +
  labs(
    # title = "Number of Coherence Violations by Condition and Session",
    x = "Session",
    y = "Predicted Number of Violations",
    fill = "Condition"
  ) +
  scale_fill_manual(values = c("WR" = "#A2AEBB", "SR" = "#D42421"), labels = c("WR", "SR"))+
  # scale_fill_brewer(palette = "Dark2") +
  scale_x_discrete(labels = c("First", "Second")) +
  scale_y_continuous(limits = c(0, 2), breaks = seq(0, 2, .1)) +
  see::theme_modern() + 
  theme(plot.title = element_text(family = "Averia Serif Libre", size = 18),
        plot.subtitle = element_text(family = "Averia Serif Libre", size = 12),
        axis.title.x = element_text(family = "Averia Serif Libre", size = 15),
        axis.title.y = element_text(family = "Averia Serif Libre", size = 15),
        legend.title = element_text(family = "Averia Serif Libre", size = 14),
        legend.text = element_text(family = "Averia Serif Libre Light", size = 12),
  ) 

m3.coh.plot +   
  ggsignif::geom_signif(
    annotations = c("*", "*"),
    y_position = c(1.6, 1.7),
    xmin = c(0.85, .85),
    xmax = c(1.15, 1.85),
    tip_length = .03,
    textsize = 5,
    size = .8
) 
 
