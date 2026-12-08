library(tidyverse)

#load dataset
neighborhoodgrocerydemo <- read_csv("data/neighborhoodgrocerydemo.csv")

#summary from cleaned dataset
race_summary <- neighborhoodgrocerydemo %>%
  group_by(majority_race) %>%
  summarise(
    total_neighborhoods = n(),
    total_stores = sum(grocery_store_count),
    avg_stores_per_neighborhood = round(mean(grocery_store_count), 2),
    median_stores = median(grocery_store_count),
    neighborhoods_with_zero_stores = sum(grocery_store_count == 0)
  )

print(race_summary)

#Bar chart for avg grocery stores in Chicago 
gsbarchart <- ggplot(race_summary, aes(x = majority_race, y = avg_stores_per_neighborhood, fill = majority_race)) +
  geom_col(show.legend = FALSE) +
  labs(
    title = "Average Grocery Stores per Chicago Neighborhood by Majority Race",
    x = "Largest Demographic Group",
    y = "Average Number of Grocery Stores"
  ) +
  theme_minimal()

print(gsbarchart)
ggsave("report/gsbarchart.png", plot = gsbarchart, width = 8, height = 5, dpi = 300)
