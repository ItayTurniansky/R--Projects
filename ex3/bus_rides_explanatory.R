# Dependencies
library(ggplot2)
library(plotly)
library(tidyverse)

# Command Line Arguments
args <- commandArgs(trailingOnly = TRUE)
inputFilePath <- args[1]
outputFilePath <- args[2]

# Read CSV
busesTable <- read.csv(inputFilePath, header = TRUE, sep = ",")

# Filter Galil Golan Valleys region
galil_data <- busesTable %>%
  filter(Metropolin == "גולן גליל ועמקים") %>%
  filter(!is.na(AVGCommutersPerRide.Weekly.)) %>%
  select(AgencyName, AVGCommutersPerRide.Weekly.)

# Plot the boxplot
p <- ggplot(galil_data, aes(x = AgencyName, y = AVGCommutersPerRide.Weekly.)) +
  geom_boxplot(fill = "#a6cee3", color = "black", outlier.color = "red") +
  stat_summary(fun = median, geom = "point", shape = 20, size = 2, color = "black") +
  labs(
    title = "Distribution of Avg Riders per Ride by Bus Company (Galil Region)",
    x = "Bus Company",
    y = "Avg Riders per Ride"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.background = element_rect(fill = "white", color = NA),  
    plot.background = element_rect(fill = "white", color = NA)  
  )

ggsave(outputFilePath, plot = p, width = 10, height = 6, dpi = 300)


