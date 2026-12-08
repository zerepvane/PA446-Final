# knowing that it isnt as accurate basing it off per neighborhood, i want to focus on population
# so i will compare per capita

library(dplyr)
# using table that was web scraped from wiki but keeping population
combined_per_capita <- demographic_table %>%
  mutate(
    neighborhood = toupper(trimws(Name)),
    # Remove commas 
    total_pop = as.numeric(gsub(",", "", `Total Population`))
  ) %>%
  left_join(grocerystore_counts, by = "neighborhood") %>%
  mutate(
    grocery_store_count = ifelse(is.na(grocery_store_count), 0, grocery_store_count),
    stores_per_10k = (grocery_store_count / total_pop) * 10000 #finding stores  per 10k
  ) %>%
  select(neighborhood, total_pop, grocery_store_count, stores_per_10k, majority_race)

# Summary table comparing per-capita rates by majority race
per_capita_summary <- combined_per_capita %>%
  group_by(majority_race) %>%
  summarise(
    neighborhoods = n(),
    avg_stores_per_10k = round(mean(stores_per_10k), 2),
    median_stores_per_10k = round(median(stores_per_10k), 2)
  )

print(per_capita_summary)


#scatter used Ai to make it clearer and easier to understand
ggplot(per_capita_summary, aes(x = reorder(majority_race, -avg_stores_per_10k), y = avg_stores_per_10k, fill = majority_race)) +
  geom_col(width = 0.6, show.legend = FALSE) +
  geom_text(aes(label = avg_stores_per_10k), vjust = -0.5, size = 4, fontface = "bold") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(
    title = "Average Grocery Stores per 10,000 Residents",
    subtitle = "Across Chicago's 77 neighborhoods by largest demographic group",
    x = NULL,
    y = "Stores per 10,000 Residents"
  ) +
  theme_minimal(base_size = 12)

ggsave(
  filename = "report/percapitabarchart.png", width = 8,height = 5,
  dpi = 300)
