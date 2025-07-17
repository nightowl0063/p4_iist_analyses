require(data.table)
require(dplyr)
require(lme4)
require(lmerTest)
require(DHARMa)

# Read KSS data
KSS.dt <- as.data.table(read.csv(here::here("data", "pre_KSS.csv")))

# Remove redundant variables
KSS.dt <- KSS.dt[, c("StartDate", "PT_ID", "KSS")]

# Drop R005 as they did not complete the IUS, hence excluded from all analyses in this paper
KSS.dt <- KSS.dt[PT_ID != "R005"]

# Clean up KSS data -------------------------------------------------------

## Use row 3 onward 
KSS.dt <- KSS.dt[3:nrow(KSS.dt),]

## Replace all lowercase "r"s with uppercase
KSS.dt[, PT_ID := gsub("^r", "R", PT_ID)]

## Convert StartDate to POSIXct object with just the date.
KSS.dt[, StartDate := as.POSIXct(StartDate, format = "%d/%m/%Y %H:%M")]
KSS.dt[, StartDate := as.Date(StartDate)]

## If participant has duplicate KSS records within the same session, remove the second one.
KSS.dt <- KSS.dt[!duplicated(KSS.dt[, .(PT_ID, StartDate)])]

## Loop through and print any participant ID with less than 2 sessions
for (id_x in unique(KSS.dt$PT_ID)){
  if(nrow(KSS.dt[PT_ID == id_x]) < 2) {
    message(cat("Participant", id_x, "has completed less than 2 sessions"))
  }
} 

## NOTE: R059 did not do pre KSS, even though they completed the cognitive testing session. 

# Additional data wrangling ----------------------------------------------

## Add first condition to KSS.dt
demographics <- as.data.table(read.csv(here::here("data", "pt_demographic.csv")))
for (id_x in unique(KSS.dt$PT_ID)){
  KSS.dt[PT_ID == id_x, "first_condition"] <- demographics[PtID == id_x]$first_condition
}

## Create condition column
KSS.dt[, condition := as.character()]

## Sort datatable by date
setorder(KSS.dt, StartDate)

## Loop through and add condition value, based on participant's first condition and date of KSS entry
for (id_x in unique(KSS.dt$PT_ID)){
  first_condition <- demographics[PtID == id_x]$first_condition
  second_condition <- ifelse(first_condition == "WR", "SR", "WR")
  
  KSS.dt[PT_ID == id_x, condition := fifelse(.I == .I[1], first_condition, fifelse(.I == .I[2], second_condition, "blank")), by = PT_ID]
}

## Coerce KSS to numeric
KSS.dt[, KSS:=as.numeric(KSS)]

## Factorise condition such that order is WR, and then SR
KSS.dt[, condition:=factor(condition, labels = c("WR", "SR"), levels = c("WR", "SR"))]

# KSS models --------------------------------------------------------------

m.KSS <- lmer(log(KSS) ~ (1 + condition + (1 |PT_ID)), data = KSS.dt)

summary(m.KSS)
sjPlot::tab_model(m.KSS)
confint(m.KSS, method = "Wald")
# Check residuals
sim_output <- simulateResiduals(m.KSS, plot = F); plotQQunif(sim_output); plotResiduals(sim_output)



# Get descriptive statistics
KSS.dt[condition == "WR"]$KSS %>% mean()
KSS.dt[condition == "WR"]$KSS %>% sd()
KSS.dt[condition == "SR"]$KSS %>% mean()
KSS.dt[condition == "SR"]$KSS %>% sd()
