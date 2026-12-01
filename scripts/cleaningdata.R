library(tidyverse)
library(sf)

#this is cleaning and merging datasets in order to create visuals and interpret


#loading in grocery stores dataset in Chicago as of June 2025 from Chicago data portal
grocerystores <- read_csv("data/grocerystat.csv")

#since dataset has location points, I want it to be specific neighborhoods
# Did use AI here in order to figure out the code needed to extract each lat/long points
cleangrocerystores <- grocerystores %>%
  mutate(
    nums = str_extract_all(Location, "-?\\d+\\.\\d+"),
    val1 = as.numeric(map_chr(nums, 1, .default = NA)),
    val2 = as.numeric(map_chr(nums, 2, .default = NA)),
    lat  = if_else(val1 > 0, val1, val2),
    long = if_else(val1 < 0, val1, val2)
  ) %>%
  select(-nums, -val1, -val2) %>%
  filter(!is.na(lat), !is.na(long))

#inputing new data set that has neighborhoods and geolocations from Chicago Data Portal 
# Will help connect the lat/long points into actual grocery store neighborhoods

neighborhoodlocations <- read_csv("data/neighborhoods.csv") %>%
  rename_with(tolower) %>%
  st_as_sf(wkt = "the_geom", crs = 4326) %>%
  select(neighborhood = community)


#merged datasets in order to have one that has all the grocery stores and their respective neighborhood
grocerystorelocations <- cleangrocerystores %>%
  st_as_sf(coords = c("long", "lat"), crs = 4326, remove = FALSE) %>%
  st_join(neighborhoodlocations) %>%
  st_drop_geometry()

# some grocery stores are closed and only want open status 
#will count how many stores per neighborhood

grocerystore_counts <- grocerystorelocations %>%
  filter(str_to_upper(`New status`) == "OPEN", !is.na(neighborhood)) %>% # some grocery stores are bordering Chicago and not in a neighborhood  %>%
  mutate(neighborhood = toupper(trimws(neighborhood))) %>%# some neighborhoods had zero so this accounts for that
  group_by(neighborhood) %>%
  summarise(grocery_store_count = n()) %>%
  right_join(
    st_drop_geometry(neighborhoodlocations) %>%
      mutate(neighborhood = toupper(trimws(neighborhood))),
    by = "neighborhood"
  ) %>%
  mutate(
    neighborhood = if_else(neighborhood == "OHARE", "O'HARE", neighborhood),
    grocery_store_count = replace_na(grocery_store_count, 0)
  ) %>%
  arrange(desc(grocery_store_count))

print(grocerystore_counts, n = 77)

# Wikipedia WebScraping

library(rvest)
#pulling in the webpage being used
url <- "https://en.wikipedia.org/wiki/Community_areas_of_Chicago"
page <- read_html(url)

#using the second table on the website 
tables <- html_table(page)
demographic_table <- tables[[2]]

demographic_table <- demographic_table[demographic_table$Name != "Chicago", ]

# converting percentage into number 
w <- as.numeric(demographic_table$`% White`)
h <- as.numeric(demographic_table$`% Hispanic/Latino`)
b <- as.numeric(demographic_table$`% Black`)
a <- as.numeric(demographic_table$`% Asian`)

#creating new column for dataset
majority_race <- character(nrow(demographic_table))

#Used AI here to find a way to compare each race distribution by neighborhood and prints out the majority
for (i in 1:nrow(demographic_table)) {
  if (w[i] > h[i] && w[i] > b[i] && w[i] > a[i]) {
    majority_race[i] <- "White"
  } else if (h[i] > w[i] && h[i] > b[i] && h[i] > a[i]) {
    majority_race[i] <- "Hispanic/Latino"
  } else if (b[i] > w[i] && b[i] > h[i] && b[i] > a[i]) {
    majority_race[i] <- "Black"
  } else if (a[i] > w[i] && a[i] > h[i] && a[i] > b[i]) {
    majority_race[i] <- "Asian"
  } else {
    majority_race[i] <- "Other/Tie"
  }
}

# table created with each neighborhood and their majority race
demographic_table$majority_race <- majority_race
head(demographic_table[, c("Name", "majority_race")])


 # setting up to merge demographic and grocery store neighborhood counts
# this makes it so the neighborhood names are able to match in both datasets
demo_clean <- demographic_table %>%
  mutate(Name = toupper(trimws(Name)))%>%
  select(neighborhood = Name, majority_race)



# merged the demos from the neighborhoods and the amount of grocery stores by neighborhood 
neighborhoodgrocerydemo <- demo_clean %>%
  left_join(grocerystore_counts, by = "neighborhood") %>%
  mutate(grocery_store_count = ifelse(is.na(grocery_store_count), 0, grocery_store_count)) %>%
  select(neighborhood, grocery_store_count, majority_race)

print(neighborhoodgrocerydemo, n = 77)

write.csv(neighborhoodgrocerydemo, "data/neighborhoodgrocerydemo.csv", row.names = FALSE)

# summary in order to see which neighborhoods have more grocery stores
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
