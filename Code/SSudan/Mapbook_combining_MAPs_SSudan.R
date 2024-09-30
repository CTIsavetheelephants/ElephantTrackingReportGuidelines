
# Needed functions and R objects for producing the maps
source("Code/SSudan/Mapping_setup_SSudan.R")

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
  
  ggsave(filename = paste("Data/Mapbooks/SSudan/", ele_names[[i]], "_mapbook.png"), ggall_1, height = 8, width = 7, dpi = 320)

}


