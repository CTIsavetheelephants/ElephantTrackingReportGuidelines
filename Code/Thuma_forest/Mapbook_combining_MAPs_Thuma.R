
# Needed functions and R objects for producing the maps
source("Code/Mapping_setup_Thuma.R")

# Now source the mapping scripts
source("Code/average_speedMAP_Thuma.R")
source("Code/day-night_tracksMAP_Thuma.R")
source("Code/ele_in_studyareaMAP_Thuma.R")
source("Code/points_by_seasonMAP_Thuma.R")
source("Code/seasonal_mcpMAP_Thuma.R")
source("Code/speed_segmentsMAP_Thuma.R")
source("Code/utilization_distributionMAP_Thuma.R")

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
  
  tmap_save(tmapall_1, paste0("Data/Mapbooks/", ele_names[[i]], "_mapbook.png", collapse = ""), height = 8, width = 7)
  
}


# Study area
source("Code/ele_in_studyareaMAP_Thuma.R")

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

tmap_save(tmapall_2, "Data/Mapbooks/All_elephants_studyarea_thuma.png", height = 8, width = 7)


