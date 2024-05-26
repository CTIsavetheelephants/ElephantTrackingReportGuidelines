library(ggplot2)
library(gganimate)
library(tidyverse)
theme_set(theme_bw())

# Load movement dataset - **change dataset file path name to location on your computer
ele_dataset <- read.csv("Data/SSudan_all_elephants.csv", header = TRUE)
head(ele_dataset)

ele_dataset <- ele_dataset %>% 
  mutate(timestamp_gmt = as.POSIXct(Fixtime, format = "%Y-%m-%d %H:%M:%S", tz = "GMT")) %>%
  mutate(timestamp_eat = with_tz(timestamp_gmt, "Africa/Nairobi"))
 
p <- ggplot(
  ele_dataset, 
  aes(x = X, y=Y, colour = ID)
) +
  geom_point(show.legend = FALSE, alpha = 0.7, size = 3) +
  labs(x = "X", y = "Y")
p

p + transition_time(timestamp_eat) +
  labs(title = "Fixtime: {frame_time}") +
  shadow_wake(wake_length = 0.3, alpha = FALSE)
