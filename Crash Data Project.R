##title: "Crash Rate Data Project"
##output:
### pdf_document: default
##html_document: default
##date: "2026-04-22"


library(readxl)
library(dplyr)
library(ggplot2)
library(tidyr)

## Import crash data
crash_data<- read_excel("C:/Users/SAYA/OneDrive/3rd year/STAT312/DATA PROJECT/Crash_Analysis_System_(CAS)_data (1).xlsx", 
                                               sheet = "CAS clean data")

##import population data
population_data <- read_excel(
  "C:/Users/SAYA/OneDrive/3rd year/STAT312/DATA PROJECT/Crash_Analysis_System_(CAS)_data (1).xlsx",
  sheet = "Population By Region"
)

# Clean region names function
clean_region <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x <- gsub(" region", "", x)
  x <- gsub("\\s+", " ", x)
  return(x)
}

# Clean crash data region names
crash_data$region <- clean_region(crash_data$region)

# Convert all year columns to numeric
population_data[-1] <- lapply( population_data[-1], function(x) as.numeric(gsub(",", "", x)) )

# Convert population data from wide to long format
population_long <- population_data %>%
  pivot_longer(
    cols = -`Region/ Year`,
    names_to = "year",
    values_to = "population"
  )
# Rename region column
population_long <- population_long %>%
  rename(
    region = `Region/ Year`
  )
# Clean population region names
population_long$region <- clean_region(
  population_long$region
)

# Convert variables to numeric
population_long$year <- as.numeric(
  population_long$year
)

population_long$population <- as.numeric(
  population_long$population
)

# View data
head(crash_data)

head(population_long)

# Total number of crashes by region and year
crash_counts <- crash_data %>%
  group_by(region, crashYear) %>%
  summarise(
    total_crashes = n(),
    .groups = "drop"
  )
# Merge crash counts with population data
merged_data <- crash_counts %>%
  left_join(
    population_long,
    by = c(
      "region",
      "crashYear" = "year"
    )
  )
# Remove missing values
merged_data <- merged_data %>%
  filter(
    region != "",
    !is.na(population)
  )
# Calculate crash rate
merged_data <- merged_data %>%
  mutate(
    crash_rate =
      (total_crashes / population) * 100000
  )
# View merged data
head(merged_data)

# Calculate serious and fatal crashes
serious_fatal <- crash_data %>%
  group_by(region, crashYear) %>%
  summarise(
    serious_fatal =
      sum(
        seriousInjuryCount + fatalCount,
        na.rm = TRUE
      ),
    .groups = "drop"
  )

# Merge serious/fatal data with population
merged_sf <- serious_fatal %>%
  left_join(
    population_long,
    by = c(
      "region",
      "crashYear" = "year"
    )
  ) %>%
  filter(
    region != "",
    !is.na(population)
  ) %>%
  mutate(
    serious_fatal_rate =
      (serious_fatal / population) * 100000
  )
# View serious/fatal results
head(merged_sf)

# Graph: crash rates across years
ggplot(
  merged_data,
  aes(
    x = crashYear,
    y = crash_rate,
    colour = region,
    group = region
  )
) +
  geom_line(linewidth = 1.1) +
  labs(
    title =
      "Road crash rates across regions in New Zealand",
    x = "Year",
    y = "Crash rate per 100,000 people",
    colour = "Region"
  ) +
  theme_minimal()

# Graph: serious and fatal crash rates
ggplot(
  merged_sf,
  aes(
    x = crashYear,
    y = serious_fatal_rate,
    colour = region,
    group = region
  )
) +
  geom_line(linewidth = 1.2) +
  labs(
    title =
      "Serious and fatal crash rates across regions",
    x = "Year",
    y = "Serious/Fatal crash rate per 100,000 people",
    colour = "Region"
  ) +
  theme_minimal()

# Summary statistics
summary(merged_data$crash_rate)

summary(merged_sf$serious_fatal_rate)

# Highest crash rates
merged_data %>%
  arrange(desc(crash_rate))

# Lowest crash rates
merged_data %>%
  arrange(crash_rate)

# Highest serious/fatal crash rates
merged_sf %>%
  arrange(desc(serious_fatal_rate))
