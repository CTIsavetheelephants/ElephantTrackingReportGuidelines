##===========================================================================##
## MAPBOOK — COMBINING MAPS INTO MULTI-PANEL OUTPUT
##
## Run this script after sourcing Mapping_setup.R and all individual map
## scripts. It produces two outputs per run:
##   1. A 6-panel mapbook PNG for each individual elephant
##   2. A study-area overview PNG showing all individuals in one figure
##===========================================================================##

source("Code/Mapping_setup.R")

source("Code/average_speedMAP.R")
source("Code/day-night_tracksMAP.R")
source("Code/points_by_seasonMAP.R")
source("Code/seasonal_mcpMAP.R")
source("Code/speed_segmentsMAP.R")
source("Code/utilization_distributionMAP.R")
source("Code/ele_in_studyareaMAP.R")

##===========================================================================##
## INDIVIDUAL MAPBOOKS
##===========================================================================##

for (i in seq_len(n_ele)) {

  mapbook <- ggarrange(
    daynight_tracksMAP[[i]],
    utilization_distributionMAP[[i]],
    speed_segmentsMAP[[i]],
    average_speedMAP[[i]],
    seasonal_mcpMAP[[i]],
    points_by_seasonMAP[[i]],
    ncol = 2, nrow = 3
  ) + bgcolor("white")

  ggsave(
    filename = paste0("Outputs/", ele_names[[i]], "_mapbook.png"),
    plot     = mapbook,
    height   = 10, width = 9, dpi = 320
  )

}

##===========================================================================##
## STUDY AREA OVERVIEW — ALL INDIVIDUALS
##===========================================================================##

# Arrange all individual study-area maps into one figure.
# ncol = 2; nrow adjusts automatically to fit all individuals.
study_area_panels <- lapply(seq_len(n_ele), function(i) ele_in_studyareaMAP[[i]])

overview <- do.call(
  ggarrange,
  c(study_area_panels, list(ncol = 2, nrow = ceiling(n_ele / 2)))
) + bgcolor("white")

ggsave(
  filename = "Outputs/All_elephants_studyarea.png",
  plot     = overview,
  height   = 11, width = 8, dpi = 320
)
