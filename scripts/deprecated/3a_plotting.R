# Load in

require(ggplot2)   
require(ggeffects)
require(extrafont)

# font_import() # Only run if installed new fonts (TTF files)
# fonttable()   # See all available fonts
loadfonts()     # Load all extra fonts

## README:
## Best model from analyses (preliminary): m3a.sample


# Cost by condition plot -------------------------------------------------

## Create plot
m3a.plot<- plot(
  ggpredict(m3a.sample, terms = c("offer_scaled", "condition"), type = "re"),
  colors = "social", use.theme = F, alpha = .08, line.size = 1.2, residuals = F
)

## Edit aesthetics
m3a.plot +  hrbrthemes::theme_ipsum() + 
  labs( title="Predicted probabilities of sampling information", 
        subtitle="Cost by Condition interaction",
        x="Cost amount (standard deviations)", y = "Probability of sampling", 
        color = "Condition" ) + 
  scale_color_manual(values = c("#2e3532", "#f50021"))+
  theme(plot.title = element_text(family = "Averia Serif Libre", size = 16),
        plot.subtitle = element_text(family = "Averia Serif Libre", size = 12),
        axis.title.x = element_text(family = "Averia Serif Libre", size = 12),
        axis.title.y = element_text(family = "Averia Serif Libre", size = 12),
        legend.title = element_text(family = "Averia Serif Libre", size = 12))

## Alternate way of plotting using ggemmeans
m3a.plot <- ggemmeans(m3a.sample, terms = c("offer_scaled","condition")) %>% plot(ci.style = "dot")+
  geom_line (linewidth = 1)

m3a.plot +  hrbrthemes::theme_ipsum() + 
  labs( title="Predicted probabilities of sampling information", 
        subtitle="Cost by Condition interaction",
        x="Cost amount (standard deviations)", y = "Probability of sampling", 
        color = "Condition" ) + 
  theme(plot.title = element_text(family = "Averia Serif Libre", size = 16),
        plot.subtitle = element_text(family = "Averia Serif Libre", size = 12),
        axis.title.x = element_text(family = "Averia Serif Libre", size = 12),
        legend.title = element_text(family = "Averia Serif Libre", size = 12),
        legend.text = element_text(family = "Averia Serif Libre", size = 11))+
  scale_color_manual(values = c("slategray", "violetred4"))+
  scale_fill_manual(values = c("slategray", "violetred4")) +
  scale_alpha_manual((values = c(1, .8)))+
  geom_vline(xintercept = c(-1, 0, 1), linetype = "dotted", alpha = .8, color = "red")


# Cost by session plot ---------------------------------------------------

## Create plot
m3a.plot.session<- plot(
  ggpredict(m3a.sample, terms = c("offer_scaled", "session"), type = "re"),
  colors = "metro", use.theme = F, alpha = .08, line.size = 1.2, residuals = F, ci.style = "dash"
)


## Edit aesthetics
m3a.plot.session +  hrbrthemes::theme_ipsum() + 
  labs( title="Predicted probabilities of sampling information", 
        subtitle="Cost by Session interaction",
        x="Cost amount (standard deviations)", y = "Probability of sampling", 
        color = "session" ) + 
  theme(plot.title = element_text(family = "Averia Serif Libre", size = 16),
        plot.subtitle = element_text(family = "Averia Serif Libre", size = 12),
        axis.title.x = element_text(family = "Averia Serif Libre", size = 12),
        axis.title.y = element_text(family = "Averia Serif Libre", size = 12),
        legend.title = element_text(family = "Averia Serif Libre", size = 12))

## Alternate way of plotting using ggemmeans
m3a.plot.session <- ggemmeans(m3a.sample, terms = c("offer_scaled","session")) %>% plot(ci.style = "dot")+
  geom_line (linewidth = 1)

m3a.plot.session + hrbrthemes::theme_ipsum() + 
  labs( title="Predicted probabilities of sampling information", 
        subtitle="Cost by Session interaction",
        x="Cost amount (standard deviations)", y = "Probability of sampling", 
        color = "Session" ) + 
  theme(plot.title = element_text(family = "Averia Serif Libre", size = 16),
        plot.subtitle = element_text(family = "Averia Serif Libre", size = 12),
        axis.title.x = element_text(family = "Averia Serif Libre", size = 12),
        axis.title.y = element_text(family = "Averia Serif Libre", size = 12),
        legend.title = element_text(family = "Averia Serif Libre", size = 12),
        legend.text = element_text(family = "Averia Serif Libre", size = 11))+
  scale_color_manual(values = c("black", "chocolate")) +
  scale_fill_manual(values = c("black", "chocolate")) +
  scale_alpha_manual((values = c(1, .8)))


