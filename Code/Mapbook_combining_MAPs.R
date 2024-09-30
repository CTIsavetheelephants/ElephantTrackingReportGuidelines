
# Needed functions and R objects for producing the maps
source("Code/Mapping_setup.R")

# Now source the mapping scripts
source("Code/average_speedMAP.R")
source("Code/day-night_tracksMAP.R")
#source("Code/ele_in_studyareaMAP.R")
source("Code/points_by_seasonMAP.R")
source("Code/seasonal_mcpMAP.R")
source("Code/speed_segmentsMAP.R")
source("Code/utilization_distributionMAP.R")

##---------------------------------------------------------------------------
##---------------------------------------------------------------------------
# COMBINED MAPBOOK - **change number in brackets to generate multipanel map
# for other individuals

for (i in 1:n_ele) {
  
  ggall_1 <- ggarrange(daynight_tracksMAP[[i]],
                       utilization_distributionMAP[[i]], 
                       speed_segmentsMAP[[i]],
                       average_speedMAP[[i]],
                       seasonal_mcpMAP[[i]],
                       points_by_seasonMAP[[i]],
                       ncol = 2, nrow = 3)  + bgcolor("white") 
  
  ggsave(filename = paste("Data/", ele_names[[i]], "_mapbook.png"), ggall_1, height = 8, width = 7, dpi = 320)
                             
}


# Study area
source("Code/ele_in_studyareaMAP.R")

# Change number of brackets to produce a map for each individual, and add lines for additional elephants
ggall_2 <- ggarrange(ele_in_studyareaMAP[[1]],
                          ele_in_studyareaMAP[[2]],
                          ele_in_studyareaMAP[[3]],
                          ele_in_studyareaMAP[[4]],
                          ele_in_studyareaMAP[[5]],
                          ele_in_studyareaMAP[[6]],
                          ele_in_studyareaMAP[[7]],
                          ele_in_studyareaMAP[[8]],
                          ele_in_studyareaMAP[[9]],
                          ncol = 2, nrow = 5)  + bgcolor("white") 


# Change file name as appropriate
ggsave(filename = "Data/All_elephants_studyarea.png", ggall_2, height = 11, width = 8, dpi = 320)

