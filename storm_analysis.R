# ==============================================================================
# Analysis of NOAA Storm Database (2024)
# Standalone R Script
# ==============================================================================

library(tidyverse)
library(scales)

# 1. Load raw compressed CSV files directly from working directory
details <- read_csv("StormEvents_details-ftp_v1.0_d2024_c20261119.csv.gz")
fatalities <- read_csv("StormEvents_fatalities-ftp_v1.0_d2024_c20261119.csv.gz")
locations <- read_csv("StormEvents_locations-ftp_v1.0_d2024_c20261119.csv.gz")

# 2. Summarize and join datasets by EVENT_ID
fatalities_summary <- fatalities %>%
  group_by(EVENT_ID) %>%
  summarise(
    fatality_records = n(),
    avg_fatality_age = mean(FATALITY_AGE, na.rm = TRUE),
    .groups = "drop"
  )

locations_summary <- locations %>%
  group_by(EVENT_ID) %>%
  summarise(
    location_count = n(),
    mean_lat = mean(LATITUDE, na.rm = TRUE),
    mean_lon = mean(LONGITUDE, na.rm = TRUE),
    .groups = "drop"
  )

StormEvents_joined_data <- details %>%
  left_join(fatalities_summary, by = "EVENT_ID") %>%
  left_join(locations_summary, by = "EVENT_ID")

write_csv(StormEvents_joined_data, "StormEvents_joined_data.csv")

# 3. Clean and transform variables for analysis
parse_damage <- function(x) {
  x <- toupper(trimws(x))
  num <- as.numeric(str_extract(x, "^[0-9.]+"))
  mult <- case_when(
    str_detect(x, "K$") ~ 1e3,
    str_detect(x, "M$") ~ 1e6,
    str_detect(x, "B$") ~ 1e9,
    TRUE ~ 1
  )
  replace_na(num * mult, 0)
}

storm_clean <- StormEvents_joined_data %>%
  mutate(
    TOTAL_DEATHS = DEATHS_DIRECT + DEATHS_INDIRECT,
    TOTAL_INJURIES = INJURIES_DIRECT + INJURIES_INDIRECT,
    TOTAL_CASUALTIES = TOTAL_DEATHS + TOTAL_INJURIES,
    PROP_DMG_USD = parse_damage(DAMAGE_PROPERTY),
    CROP_DMG_USD = parse_damage(DAMAGE_CROPS),
    TOTAL_DMG_USD = PROP_DMG_USD + CROP_DMG_USD,
    MONTH_NAME = factor(MONTH_NAME, levels = month.name)
  )

# ==============================================================================
# Question 1: Most Harmful Event Types to Population Health
# ==============================================================================
health_impact <- storm_clean %>%
  group_by(EVENT_TYPE) %>%
  summarise(
    Fatalities = sum(TOTAL_DEATHS, na.rm = TRUE),
    Injuries = sum(TOTAL_INJURIES, na.rm = TRUE),
    Total = sum(TOTAL_CASUALTIES, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(Total)) %>%
  slice_head(n = 10)

health_long <- health_impact %>%
  pivot_longer(cols = c(Fatalities, Injuries), names_to = "Metric", values_to = "Count")

ggplot(health_long, aes(x = reorder(EVENT_TYPE, Total), y = Count, fill = Metric)) +
  geom_col() +
  coord_flip() +
  scale_fill_manual(values = c("Fatalities" = "#d95f02", "Injuries" = "#7570b3")) +
  labs(
    title = "Figure 1: Top 10 Weather Events Harming Population Health (2024)",
    subtitle = "Combined direct and indirect fatalities and injuries across the United States",
    x = "Weather Event Type",
    y = "Total Number of People Affected",
    fill = "Impact Type"
  ) +
  theme_minimal(base_size = 12)

# ==============================================================================
# Question 2: Geographic Distribution by State
# ==============================================================================
top_states <- storm_clean %>%
  count(STATE, EVENT_TYPE) %>%
  group_by(STATE) %>%
  mutate(State_Total = sum(n)) %>%
  ungroup() %>%
  filter(STATE %in% (distinct(., STATE, State_Total) %>% slice_max(State_Total, n = 10) %>% pull(STATE)))

dominant_event <- top_states %>%
  group_by(STATE) %>%
  slice_max(n, n = 1, with_ties = FALSE)

ggplot(dominant_event, aes(x = reorder(STATE, State_Total), y = State_Total, fill = EVENT_TYPE)) +
  geom_col() +
  geom_text(aes(label = paste0(EVENT_TYPE, " (", n, ")")), hjust = -0.05, size = 3.5) +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.35))) +
  labs(
    title = "Figure 2: Top 10 States by Total Storm Events & Their Most Frequent Hazard (2024)",
    subtitle = "Bar length shows total state events; labels indicate the #1 most frequent event type",
    x = "State",
    y = "Total Recorded Storm Events",
    fill = "Dominant Event Type"
  ) +
  theme_minimal(base_size = 12)

# ==============================================================================
# Question 3: Seasonal Patterns by Month
# ==============================================================================
top_6_events <- storm_clean %>%
  count(EVENT_TYPE, sort = TRUE) %>%
  slice_head(n = 6) %>%
  pull(EVENT_TYPE)

monthly_trends <- storm_clean %>%
  filter(EVENT_TYPE %in% top_6_events) %>%
  count(MONTH_NAME, EVENT_TYPE)
  complete(MONTH_NAME, EVENT_TYPE, fill = list(n = 0))

ggplot(monthly_trends, aes(x = MONTH_NAME, y = n, group = EVENT_TYPE, color = EVENT_TYPE)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2) +
  scale_x_discrete(labels = month.abb) +
  labs(
    title = "Figure 3: Monthly Frequency of the Top 6 Severe Weather Events (2024)",
    subtitle = "Seasonal distribution highlighting spring/summer convective peaks vs. winter hazards",
    x = "Month",
    y = "Number of Recorded Events",
    color = "Event Type"
  ) +
  theme_minimal(base_size = 12)

# ==============================================================================
# Question 4: Economic Impact of Severe Weather
# ==============================================================================
econ_impact <- storm_clean %>%
  group_by(EVENT_TYPE) %>%
  summarise(
    Property = sum(PROP_DMG_USD, na.rm = TRUE) / 1e9,
    Crops = sum(CROP_DMG_USD, na.rm = TRUE) / 1e9,
    Total_Billions = Property + Crops,
    .groups = "drop"
  ) %>%
  arrange(desc(Total_Billions)) %>%
  slice_head(n = 10)

econ_long <- econ_impact %>%
  pivot_longer(cols = c(Property, Crops), names_to = "Sector", values_to = "Billions")

ggplot(econ_long, aes(x = reorder(EVENT_TYPE, Total_Billions), y = Billions, fill = Sector)) +
  geom_col() +
  coord_flip() +
  scale_y_continuous(labels = dollar_format(suffix = "B")) +
  scale_fill_manual(values = c("Property" = "#1b9e77", "Crops" = "#e7298a")) +
  labs(
    title = "Figure 4: Top 10 Most Economically Costly Weather Events (2024)",
    subtitle = "Estimated property and crop damage in billions of U.S. dollars",
    x = "Weather Event Type",
    y = "Estimated Damage (Billions USD)",
    fill = "Damage Sector"
  ) +
  theme_minimal(base_size = 12)

state_econ <- storm_clean %>%
  group_by(STATE) %>%
  summarise(
    Property = sum(PROP_DMG_USD, na.rm = TRUE) / 1e9,
    Crops = sum(CROP_DMG_USD, na.rm = TRUE) / 1e9,
    Total_Billions = Property + Crops,
    .groups = "drop"
  ) %>%
  arrange(desc(Total_Billions)) %>%
  slice_head(n = 10)

state_econ_long <- state_econ %>%
  pivot_longer(cols = c(Property, Crops), names_to = "Sector", values_to = "Billions")

ggplot(state_econ_long, aes(x = reorder(STATE, Total_Billions), y = Billions, fill = Sector)) +
  geom_col() +
  coord_flip() +
  scale_y_continuous(labels = dollar_format(suffix = "B")) +
  scale_fill_manual(values = c("Property" = "#1b9e77", "Crops" = "#e7298a")) +
  labs(
    title = "Figure 5: Top 10 States by Total Economic Damage (2024)",
    subtitle = "Combined property and crop damage in billions of U.S. dollars",
    x = "State",
    y = "Estimated Damage (Billions USD)",
    fill = "Damage Sector"
  ) +
  theme_minimal(base_size = 12)

