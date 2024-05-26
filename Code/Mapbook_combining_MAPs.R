
# Needed functions and R objects for producing the maps
source("Code/Mapping_setup.R")

# Now source the mapping scripts
source("Code/average_speedMAP.R")
source("Code/day-night_tracksMAP.R")
source("Code/ele_in_studyareaMAP.R")
source("Code/points_by_seasonMAP.R")
source("Code/seasonal_mcpMAP.R")
source("Code/speed_segmentsMAP.R")
source("Code/utilization_distributionMAP.R")

##---------------------------------------------------------------------------
##---------------------------------------------------------------------------
# COMBINED MAPBOOK - **change number in brackets to generate multipanel map
# for other individuals

for (i in 1:n_ele) {
  
  tmapall_1 <- tmap_arrange(daynight_tracksMAP[[i]],
                            utilization_distributionMAP[[i]], 
                            speed_segmentsMAP[[i]],
                            average_speedMAP[[i]],
                            seasonal_mcpMAP[[i]],
                            points_by_seasonMAP[[i]],
                            ncol = 2, nrow = 3, asp = NA)
  
  tmap_save(tmapall_1, paste0("Data/", ele_names[[i]], "_mapbook.png", collapse = ""), height = 8, width = 7)
                            
}


# Study area
source("Code/ele_in_studyareaMAP.R")

# Change number of brackets to produce a map for each individual, and add lines for additional elephants
tmapall_2 <- tmap_arrange(ele_in_studyareaMAP[[1]],
                          ele_in_studyareaMAP[[2]],
                          ele_in_studyareaMAP[[3]],
                          ele_in_studyareaMAP[[4]],
                          ele_in_studyareaMAP[[5]],
                          ele_in_studyareaMAP[[6]],
                          ele_in_studyareaMAP[[7]],
                          ele_in_studyareaMAP[[8]],
                          ele_in_studyareaMAP[[9]],
                          ncol = 3, nrow = 3, asp = NA)


# Change file name as appropriate
tmap_save(tmapall_2, "Data/All_elephants_studyarea.png", height = 8, width = 7)
