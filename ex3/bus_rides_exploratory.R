# Dependencies
library(ggplot2)
library(plotly)
library(tidyverse)
library(htmlwidgets)

# Command Line Arguments
args <- commandArgs(trailingOnly = TRUE)
inputFilePath <- args[1]
outputFilePath <- args[2]

# Read CSV
busesTable <- read.csv(inputFilePath, header = TRUE, sep = ",")

# Filter valid rows and translate region names
buses_long <- busesTable %>%
  filter(!is.na(AVGCommutersPerRide.Weekly.) & AVGCommutersPerRide.Weekly. > 0) %>%
  mutate(RegionNameEnglish = case_when(
    Metropolin == "בין מחוזי" ~ "Inter Region",
    Metropolin == "גולן גליל ועמקים" ~ "Golan Galil and Valleys",
    Metropolin == "גוש דן" ~ "Gush Dan",
    Metropolin == "הדרום" ~ "South",
    Metropolin == "י-ם" ~ "Jerusalem",
    Metropolin == "מזרח ירושלים" ~ "East Jerusalem",
    Metropolin == "מטרופולין חיפה" ~ "Haifa Metropolin",
    Metropolin == "מרכז" ~ "Center",
    TRUE ~ "Other"
  ))

# Group summarize and order by geographical location
bubble_data <- buses_long %>%
  group_by(AgencyName, RegionNameEnglish) %>%
  summarise(
    AvgCost = round(mean(OperatingCostPerPassenger, na.rm = TRUE), 2),
    AvgRouteLength = round(mean(RouteLength, na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  mutate(
    RegionNameEnglish = fct_relevel(
      RegionNameEnglish,
      c("Golan Galil and Valleys", "Haifa Metropolin", "Jerusalem",
        "East Jerusalem", "Center", "Gush Dan", "South", "Inter Region")
    )
  )

# Plot the bubble plot
p <- ggplot(bubble_data, aes(
  x = AgencyName,
  y = RegionNameEnglish,
  size = AvgRouteLength,
  color = AvgCost,
  text = paste(
    "Company:", AgencyName,
    "<br>Region:", RegionNameEnglish,
    "<br>Avg Cost: ₪", AvgCost,
    "<br>Avg Route Length:", AvgRouteLength, "km"
  )
)) +
  geom_point(alpha = 0.8) + scale_size_continuous(range = c(5, 20)) +
  scale_color_gradient(low = "#ffe5e5",high = "#ff0000")+
  labs(
    title = "Avg Route Length, Cost per Company and Region",
    x = "Bus Company",
    y = "Region"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Convert to interactive and save
plotlyplot <- ggplotly(p, tooltip = "text")
saveWidget(plotlyplot, file = outputFilePath)
