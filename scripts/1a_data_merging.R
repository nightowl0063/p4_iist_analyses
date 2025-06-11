# Load packages
require(data.table)
require(dplyr)
require(jsonlite)


filename_list <- list.files(here::here("data", "participant_files"), pattern = "*.json")

# Create master datatable to catch all data
IST_data <- data.table()

for (filename in filename_list){
  json.x <- read_json(path = here::here("data", "participant_files", filename))
  ## Record pt id
  pt.x <- substr(filename, 1, 4)
  
  ## Record condition
  cond.x <- substr(filename, 6, 7)
  
  # Create empty datatable to catch all of current session's data
  data.x <- data.table()
  
  ## Read participant's trial data
  for (i in 1:length(json.x)){
    if('block' %in% names(json.x[[i]])){
      if(json.x[[i]]$block == "test"){
        row.x <- c( pt.x, cond.x, json.x[[i]][1:19]) %>% as.data.table(na.rm=F)
        names(row.x)[1:2] <- c("PtID", "condition")
        data.x <- rbind(data.x, row.x)
      }
    }
  }
  
  # Append participant's data to main datatable
  IST_data <-rbind(IST_data, data.x, fill = T)
}

## Print visual confirmation
message(cat("Total number of unique participants:", length(unique(IST_data$PtID))))
for (i in unique(IST_data$PtID)){
  if (!"WR" %in% unique(IST_data[PtID == i, condition])){
    message(cat("Participant", i, "has not completed WR testing."))
  }
  if (!"SR" %in% unique(IST_data[PtID == i, condition])){
    message(cat("Participant", i, "has not completed SR testing."))
  }
  
}


## Clear global environment of redundant variables
rm(data.x);rm(json.x);rm(row.x);rm(cond.x);rm(filename);rm(filename_list);rm(i);rm(pt.x)
