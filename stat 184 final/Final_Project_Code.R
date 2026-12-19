# Research Question
# Is the percentage of physically inactive adults associated
# with the prevalence of diagnosed diabetes across U.S. states?

# Project Details
# This project examines the relationship between physical
# inactivity and diabetes prevalence across U.S. states.
# It uses 2022 CDC Chronic Disease Indicators data and
# 2022 U.S. Diabetes Surveillance System data to determine
# whether states with higher percentages of physically
# inactive adults tend to have higher diabetes prevalence.
# Both variables are measured using age-adjusted percentages.

# Sources Used
# CDC Chronic Disease Indicators (physical inactivity)
# CDC U.S. Diabetes Surveillance System (diagnosed diabetes)

# Check available data files
list.files("data")

# Load required packages
library(tidyverse)

# Import physical inactivity dataset
inactivity_raw <- read_csv("data/physical_inactivity_2022.csv")

# Inspect physical inactivity dataset
head(inactivity_raw)
dim(inactivity_raw)
names(inactivity_raw)
glimpse(inactivity_raw)

# Inspect diabetes CSV file structure
readLines("data/diabetes_2022.csv", n = 6)

# Import diabetes dataset
# Skip the first two lines containing dataset information
diabetes_raw <- read_csv("data/diabetes_2022.csv", skip = 2)

# Inspect diabetes dataset
head(diabetes_raw)
dim(diabetes_raw)
names(diabetes_raw)
glimpse(diabetes_raw)

# Clean physical inactivity dataset
inactivity_clean <- inactivity_raw %>%
  filter(YearStart == 2022,
         Stratification1 == "Overall",
         DataValueType == "Age-adjusted Prevalence",
         LocationDesc %in% state.name) %>%
  select(State = LocationDesc,
         Physical_Inactivity = DataValue) %>%
  arrange(State)

# Clean diabetes dataset
diabetes_clean <- diabetes_raw %>%
  filter(Year == 2022,
         State %in% state.name) %>%
  select(State,
         Diabetes = Percentage) %>%
  mutate(Diabetes = as.numeric(Diabetes)) %>%
  arrange(State)

# Inspect cleaned datasets
head(inactivity_clean)
head(diabetes_clean)

# Check dimensions
dim(inactivity_clean)
dim(diabetes_clean)

# Check for missing values
colSums(is.na(inactivity_clean))
colSums(is.na(diabetes_clean))

# Join both datasets by state
combined_data <- inner_join(inactivity_clean,
                            diabetes_clean,
                            by = "State",
                            relationship = "one-to-one")

# Inspect combined datasets
head(combined_data)
dim(combined_data)
glimpse(combined_data)

# check for missing vals
colSums(is.na(combined_data))

# check for dulpicate states
sum(duplicated(combined_data$State))

# view final combined dataset
# View(combined_data)

# descriptive stats
summary(combined_data)

# create summary stats table
summary_stats <- combined_data %>%
  summarise(
    Mean_Inactivity = mean(Physical_Inactivity),
    Median_Inactivity = median(Physical_Inactivity),
    SD_Inactivity = sd(Physical_Inactivity),
    Min_Inactivity = min(Physical_Inactivity),
    Max_Inactivity = max(Physical_Inactivity),
    Mean_Diabetes = mean(Diabetes),
    Median_Diabetes = median(Diabetes),
    SD_Diabetes = sd(Diabetes),
    Min_Diabetes = min(Diabetes),
    Max_Diabetes = max(Diabetes)
  )

# display summary stats
print(summary_stats, width = Inf)

# calculate pearson correlation coefficients
correlation <- cor(combined_data$Physical_Inactivity,
                   combined_data$Diabetes)

correlation

# histogram of physical inactivity 
ggplot(combined_data, aes(x = Physical_Inactivity)) +
  geom_histogram(binwidth = 2,
                 fill = "steelblue",
                 color = "white") +
  labs(
    title = "Distribution of Physical Inactivity",
    subtitle = "50 U.S. States, 2022",
    x = "Physical Inactivity (%)",
    y = "Number of States"
  ) +
  theme_minimal()

# histogram of diabetes prevalence 
ggplot(combined_data, aes(x = Diabetes)) +
  geom_histogram(binwidth = 1,
                 fill = "steelblue",
                 color = "white") +
  labs(
    title = "Distribution of Diabetes Prevalence",
    subtitle = "50 U.S. States, 2022",
    x = "Diagnosed Diabetes (%)",
    y = "Number of States"
  ) +
  theme_minimal()

# Relationship between physical inactivity and diabetes
ggplot(combined_data,
       aes(x = Physical_Inactivity, y = Diabetes)) +
  geom_point(color = "steelblue", size = 3) +
  geom_smooth(method = "lm",
              color = "red",
              se = TRUE) +
  labs(
    title = "Physical Inactivity and Diabetes Prevalence",
    subtitle = "50 U.S. States, 2022",
    x = "Physical Inactivity (%)",
    y = "Diagnosed Diabetes (%)"
  ) +
  theme_minimal()

# create linear regression model
model <- lm(Diabetes ~ Physical_Inactivity,
            data = combined_data)

# display regression results
summary(model)
# display regression coefficients
coef(model)
#calculate confidence intervals
confint(model, level = 0.95)

# check linear regression assumptions
par(mfrow = c(2,2))

plot(model)

# reset plotting layout
par(mfrow = c(1,1))

# Five states with highest physical inactivity
combined_data %>%
  arrange(desc(Physical_Inactivity)) %>%
  head(5)

# five states with lowest physical inactivity
combined_data %>%
  arrange(Physical_Inactivity) %>%
  head(5)
# five states with the highest diabetes prevalence 
combined_data %>%
  arrange(desc(Diabetes)) %>%
  head(5)
# five states with the lowest diabetes prevalence
combined_data %>%
  arrange(Diabetes) %>%
  head(5)
# five states with highest physical inactivity 
combined_data %>%
  arrange(desc(Physical_Inactivity)) %>%
  head(5)

# end statistcal analysis  
  

