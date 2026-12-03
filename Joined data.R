
library(dplyr)
library(readr)

folder_path <-'/Users/avajowertman/Downloads/dat 511 final proj'

details_file <- file.path(folder_path, "StormEvents_details-ftp_v1.0_d2024_c20261119.csv.gz")
fatalities_file <- file.path(folder_path, "StormEvents_fatalities-ftp_v1.0_d2024_c20261119.csv.gz")
locations_file <- file.path(folder_path, "StormEvents_locations-ftp_v1.0_d2024_c20261119.csv.gz")

details <- read.csv(details_file)
fatalities <- read.csv(fatalities_file)
locations <- read.csv(locations_file)

joined_data <- details %>%
  left_join(locations, by = "EVENT_ID") %>%
  left_join(fatalities, by = "EVENT_ID", relationship = "many-to-many")

output_file <- file.path(folder_path, "StormEvents_joined_data.csv")
write_csv(joined_data, output_file)

message("Joined data saved to: ", output_file)

print(head(joined_data))

library(tidyverse)

# load, make one row per event (direct & indirect) and ignore NA values
comma <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)

storm_raw <- read_csv("StormEvents_joined_data.csv", guess_max = 100000)

glimpse(storm_raw)
cat("Rows:", nrow(storm_raw), "Unique events:", n_distinct(storm_raw$EVENT_ID), "\n")

storm <- storm_raw %>%
  distinct(EVENT_ID, .keep_all = TRUE) %>%
  mutate(
    deaths = replace_na(DEATHS_DIRECT, 0) + replace_na(DEATHS_INDIRECT, 0),
    injuries = replace_na(INJURIES_DIRECT, 0) + replace_na(INJURIES_INDIRECT, 0),
    casualties = deaths + injuries,
    MONTH_NAME = factor(MONTH_NAME, levels = month.name)
  )
storm %>% summarise(across(c(EVENT_TYPE, STATE, MONTH_NAME, deaths, injuries),
                           ~ sum(is.na(.))))

## Q1: Most harmful events for population health

health <- storm %>%
  group_by(EVENT_TYPE) %>%
  summarise(events = n(),
            deaths = sum(deaths),
            injuries = sum(injuries),
            total_harm = deaths + injuries,
            event_harm = total_harm / events,
            .groups = "drop") %>%
  arrange(desc(total_harm))
head(health, 10)

health %>%
  slice_max(total_harm, n = 10) %>%
  pivot_longer(c(deaths, injuries), names_to = "type", values_to = "count") %>%
  ggplot(aes(x = reorder(EVENT_TYPE, total_harm), y = count, fill = type)) +
  geom_col() +
  coord_flip() +
  scale_y_continuous(labels = comma) +
  labs(title = "Top 10 event types by deaths and injuries",
       x = NULL, y = "People affected", fill = NULL)

## Q2 Most common event types in the US by state

state_event <- storm %>% count(STATE, EVENT_TYPE, name = "n")

top_event_by_state <- state_event %>%
  group_by(STATE) %>%
  slice_max(n, n = 1, with_ties = FALSE) %>%
  arrange(desc(n))
top_event_by_state

top_type_of_events <- storm %>% count(EVENT_TYPE, sort = TRUE) %>% slice_head(n = 10) %>% pull(EVENT_TYPE)
top_states <- storm %>% count(STATE, sort = TRUE) %>% slice_head(n = 15) %>% pull(STATE)

state_event %>%
  filter(EVENT_TYPE %in% top_type_of_events, STATE %in% top_states) %>%
  ggplot(aes(x = EVENT_TYPE, y = STATE, fill = n)) +
  geom_tile(color = "white", linewidth = 0.5) +
  scale_fill_viridis_c(option = "plasma",
                       trans = "log10", 
                       labels = comma,
                       n.breaks = 6,
                       direction = -1,
                       ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Event counts by state and type", x = NULL, fill = "Events")

## Q3 Event types by month

month_event <- storm %>%
  filter(!is.na(MONTH_NAME), EVENT_TYPE %in% top_type_of_events) %>%
  count(MONTH_NAME, EVENT_TYPE, name = "n")

ggplot(month_event, aes(x = MONTH_NAME, y = EVENT_TYPE, fill = n)) +
  geom_tile() +
  scale_fill_viridis_c(trans = "log10", labels = comma) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Event types by month", x = NULL, y = NULL, fill = "Events")

storm %>%
  count(EVENT_TYPE, MONTH_NAME) %>%
  group_by(EVENT_TYPE) %>%
  slice_max(n, n = 1, with_ties = FALSE) %>%
  arrange(MONTH_NAME)

## Q4 My own question: fatality by sex

grep("FATALITY", names(storm_raw), value = TRUE)

fatal <- storm_raw %>%
  filter(!is.na(FATALITY_ID)) %>%
  distinct(FATALITY_ID, .keep_all = TRUE) %>%
  mutate(
    sex = case_when(FATALITY_SEX == "M" ~ "Male",
                    FATALITY_SEX == "F" ~ "Female",
                    TRUE                ~ "Unknown"
                  ),
    
  )

cat("Fatality records:", nrow(fatal), "\n")

fatal %>%
  count(sex) %>%
  mutate(share = round(100 * n / sum(n), 1))

fatal_known <- fatal %>% filter(sex != "Unknown")

top_fatal_types <- fatal_known %>%
  count(EVENT_TYPE, sort = TRUE) %>%
  slice_head(n = 10) %>%
  pull(EVENT_TYPE)

by_type <- fatal_known %>%
  filter(EVENT_TYPE %in% top_fatal_types) %>%
  count(EVENT_TYPE, sex)

ggplot(by_type, aes(x = reorder(EVENT_TYPE, n), y = n, fill = sex)) +
  geom_col(position = "dodge") +
  coord_flip() +
  scale_y_continuous(labels = comma) +
  labs(title = "Deaths by event type and sex",
       x = NULL, y = "Deaths", fill = NULL)
by_type %>%
  pivot_wider(names_from = sex, values_from = n, values_fill = 0) %>%
  mutate(total = Male + Female,
         pct_male = round(100 * Male / total, 1)) %>%
  arrange(desc(total))

loc <- fatal_known %>%
  filter(!is.na(FATALITY_LOCATION)) %>%
  count(FATALITY_LOCATION, sex)

ggplot(loc, aes(x = reorder(FATALITY_LOCATION, n), y = n, fill = sex)) +
  geom_col(position = "dodge") +
  coord_flip() +
  scale_y_continuous(labels = comma) +
  labs(title = "Fatality location by sex", x = NULL, y = "Deaths", fill = NULL)

























  
  
  
  
  
  
  
  
  
  
  



















  
  
  
  
  
  






