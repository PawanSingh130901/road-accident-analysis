# ============================================================
# ROAD ACCIDENT ANALYSIS - BCSE207L Course Project
# Dataset : UK Road Safety Data (STATS19) - data.gov.uk
# File    : dft-road-casualty-statistics-accident-last-5-years.csv
# ============================================================


# ---- SECTION 1: Install & Load Packages -------------------------

packages <- c("tidyverse", "lubridate", "corrplot", "randomForest",
              "caret", "scales", "viridis", "RColorBrewer", "gridExtra")

install.packages(packages)

library(tidyverse)
library(lubridate)
library(corrplot)
library(randomForest)
library(caret)
library(scales)
library(viridis)
library(RColorBrewer)
library(gridExtra)


# ---- SECTION 2: Load Data ---------------------------------------

setwd("C:/Documents")
getwd()


# ---- SECTION 3: Load & Merge Both Files -------------------------

collisions  <- read_csv("dft-road-casualty-statistics-collision-last-5-years.csv")
casualties  <- read_csv("dft-road-casualty-statistics-casualty-last-5-years.csv")

cat("Collision columns:\n"); colnames(collisions)
cat("Casualty columns:\n");  colnames(casualties)

# Merge on collision_index (common key in both files)
accidents_raw <- collisions %>%
  left_join(casualties, by = "collision_index")

cat("Merged dataset dimensions:", dim(accidents_raw), "\n")


# ---- SECTION 4: Data Cleaning & Preprocessing -------------------

accidents <- accidents_raw %>%
  select(
    collision_severity,           # <-- was collision_severity
    number_of_vehicles,
    number_of_casualties,
    date,
    day_of_week,
    time,
    road_type,
    speed_limit,
    light_conditions,
    weather_conditions,
    road_surface_conditions,
    urban_or_rural_area,
    junction_detail,
    casualty_severity,
    casualty_class,
    sex_of_casualty,
    age_of_casualty,
    casualty_type
  ) %>%
  drop_na(collision_severity, number_of_vehicles,
          number_of_casualties, road_type, speed_limit,
          light_conditions, weather_conditions) %>%
  mutate(
    date  = dmy(date),
    year  = year(date),
    month = month(date, label = TRUE),
    hour  = hour(time),           # <-- was substr(time, 1, 2)
    
    severity_label = case_when(
      collision_severity == 1 ~ "Fatal",
      collision_severity == 2 ~ "Serious",
      collision_severity == 3 ~ "Slight"
    ),
    severity_label = factor(severity_label,
                            levels = c("Fatal", "Serious", "Slight")),
    
    time_of_day = case_when(
      hour >= 6  & hour < 12 ~ "Morning",
      hour >= 12 & hour < 18 ~ "Afternoon",
      hour >= 18 & hour < 22 ~ "Evening",
      TRUE                    ~ "Night"
    ),
    time_of_day = factor(time_of_day,
                         levels = c("Morning","Afternoon","Evening","Night")),
    
    road_type_label = case_when(
      road_type == 1 ~ "Roundabout",
      road_type == 2 ~ "One Way Street",
      road_type == 3 ~ "Dual Carriageway",
      road_type == 6 ~ "Single Carriageway",
      road_type == 7 ~ "Slip Road",
      TRUE           ~ "Other"
    ),
    
    light_label = case_when(
      light_conditions == 1 ~ "Daylight",
      light_conditions == 4 ~ "Dark - Lights Lit",
      light_conditions == 5 ~ "Dark - Lights Unlit",
      light_conditions == 6 ~ "Dark - No Lighting",
      light_conditions == 7 ~ "Dark - Lighting Unknown",
      TRUE                   ~ "Other"
    ),
    
    weather_label = case_when(
      weather_conditions == 1 ~ "Fine / No Wind",
      weather_conditions == 2 ~ "Raining / No Wind",
      weather_conditions == 3 ~ "Snowing / No Wind",
      weather_conditions == 4 ~ "Fine + High Wind",
      weather_conditions == 5 ~ "Raining + Wind",
      weather_conditions == 6 ~ "Snowing + Wind",
      weather_conditions == 7 ~ "Fog or Mist",
      TRUE                     ~ "Other"
    ),
    
    area_label = case_when(
      urban_or_rural_area == 1 ~ "Urban",
      urban_or_rural_area == 2 ~ "Rural",
      TRUE                      ~ "Unallocated"
    ),
    
    surface_label = case_when(
      road_surface_conditions == 1 ~ "Dry",
      road_surface_conditions == 2 ~ "Wet / Damp",
      road_surface_conditions == 3 ~ "Snow",
      road_surface_conditions == 4 ~ "Frost / Ice",
      road_surface_conditions == 5 ~ "Flood",
      TRUE                          ~ "Other"
    ),
    
    sex_label = case_when(
      sex_of_casualty == 1 ~ "Male",
      sex_of_casualty == 2 ~ "Female",
      TRUE                  ~ "Unknown"
    ),
    
    casualty_class_label = case_when(
      casualty_class == 1 ~ "Driver / Rider",
      casualty_class == 2 ~ "Passenger",
      casualty_class == 3 ~ "Pedestrian",
      TRUE                 ~ "Other"
    )
  ) %>%
  filter(!is.na(hour))

cat("Cleaned dataset dimensions:", dim(accidents), "\n")

# ---- SECTION 5: Correlation Analysis ----------------------------

num_data <- accidents %>%
  select(collision_severity, number_of_vehicles,
         number_of_casualties, speed_limit, hour) %>%
  na.omit()

cor_matrix <- cor(num_data)
print(round(cor_matrix, 3))

corrplot(cor_matrix,
         method   = "color",
         type     = "upper",
         addCoef.col = "black",
         tl.col   = "black",
         tl.srt   = 45,
         title    = "Correlation Matrix - Road Accident Variables",
         mar      = c(0, 0, 2, 0))


# ---- SECTION 6: Visualizations (7 Charts) -----------------------

# -- VIZ 1: Accident Severity Distribution (Bar Chart) --
ggplot(accidents, aes(x = severity_label, fill = severity_label)) +
  geom_bar() +
  geom_text(stat = "count", aes(label = after_stat(count)),
            vjust = -0.5, fontface = "bold", size = 4) +
  scale_fill_manual(values = c("Fatal"   = "#d73027",
                               "Serious" = "#fc8d59",
                               "Slight"  = "#91cf60")) +
  labs(title    = "Distribution of Accident Severity",
       subtitle = "UK Road Safety Data",
       x = "Severity Level", y = "Number of Accidents") +
  theme_minimal(base_size = 13) +
  theme(legend.position   = "none",
        plot.title        = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle     = element_text(hjust = 0.5, color = "grey50"))


# -- VIZ 2: Accidents by Hour of Day (Line Chart) --
accidents %>%
  group_by(hour, severity_label) %>%
  summarise(count = n(), .groups = "drop") %>%
  ggplot(aes(x = hour, y = count, color = severity_label, group = severity_label)) +
  geom_line(linewidth = 1.3) +
  geom_point(size = 2.5) +
  scale_color_manual(values = c("Fatal"   = "#d73027",
                                "Serious" = "#fc8d59",
                                "Slight"  = "#4dac26")) +
  scale_x_continuous(breaks = 0:23) +
  labs(title  = "Accidents by Hour of Day",
       x = "Hour (0 - 23)", y = "Number of Accidents",
       color = "Severity") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"))


# -- VIZ 3: Monthly Accident Trend (Stacked Bar) --
accidents %>%
  group_by(month, severity_label) %>%
  summarise(count = n(), .groups = "drop") %>%
  ggplot(aes(x = month, y = count, fill = severity_label)) +
  geom_bar(stat = "identity", position = "stack") +
  scale_fill_manual(values = c("Fatal"   = "#d73027",
                               "Serious" = "#fc8d59",
                               "Slight"  = "#91cf60")) +
  labs(title = "Monthly Accident Distribution by Severity",
       x = "Month", y = "Number of Accidents", fill = "Severity") +
  theme_minimal(base_size = 13) +
  theme(plot.title      = element_text(hjust = 0.5, face = "bold"),
        axis.text.x     = element_text(angle = 45, hjust = 1))


# -- VIZ 4: Weather Conditions vs Severity (Proportional Bar) --
accidents %>%
  filter(weather_label != "Other") %>%
  group_by(weather_label, severity_label) %>%
  summarise(count = n(), .groups = "drop") %>%
  ggplot(aes(x = reorder(weather_label, -count),
             y = count, fill = severity_label)) +
  geom_bar(stat = "identity", position = "fill") +
  scale_fill_manual(values = c("Fatal"   = "#d73027",
                               "Serious" = "#fc8d59",
                               "Slight"  = "#91cf60")) +
  scale_y_continuous(labels = percent_format()) +
  labs(title = "Severity Proportion by Weather Condition",
       x = "Weather Condition", y = "Proportion (%)", fill = "Severity") +
  theme_minimal(base_size = 12) +
  theme(plot.title  = element_text(hjust = 0.5, face = "bold"),
        axis.text.x = element_text(angle = 45, hjust = 1))


# -- VIZ 5: Speed Limit vs Number of Casualties (Boxplot) --
accidents %>%
  filter(speed_limit %in% c(20, 30, 40, 50, 60, 70)) %>%
  mutate(speed_limit = as.factor(speed_limit)) %>%
  ggplot(aes(x = speed_limit, y = number_of_casualties,
             fill = speed_limit)) +
  geom_boxplot(outlier.alpha = 0.2, outlier.size = 1) +
  scale_fill_viridis_d() +
  labs(title = "Casualties Distribution by Speed Limit",
       x = "Speed Limit (mph)", y = "Number of Casualties") +
  theme_minimal(base_size = 13) +
  theme(legend.position = "none",
        plot.title      = element_text(hjust = 0.5, face = "bold"))


# -- VIZ 6: Urban vs Rural by Time of Day (Grouped Bar) --
accidents %>%
  filter(area_label != "Unallocated") %>%
  group_by(time_of_day, area_label) %>%
  summarise(count = n(), .groups = "drop") %>%
  ggplot(aes(x = time_of_day, y = count, fill = area_label)) +
  geom_bar(stat = "identity", position = "dodge") +
  scale_fill_manual(values = c("Urban" = "#2166ac", "Rural" = "#4dac26")) +
  labs(title = "Urban vs Rural Accidents by Time of Day",
       x = "Time of Day", y = "Number of Accidents", fill = "Area Type") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"))


# -- VIZ 7: Road Surface Conditions vs Severity (Heatmap) --
accidents %>%
  filter(surface_label != "Other") %>%
  group_by(surface_label, severity_label) %>%
  summarise(count = n(), .groups = "drop") %>%
  ggplot(aes(x = severity_label, y = surface_label, fill = count)) +
  geom_tile(color = "white", linewidth = 0.5) +
  geom_text(aes(label = comma(count)), color = "white", fontface = "bold") +
  scale_fill_viridis_c(option = "C", direction = -1) +
  labs(title = "Road Surface Conditions vs Accident Severity (Heatmap)",
       x = "Severity", y = "Road Surface", fill = "Count") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"))


# ---- SECTION 7: MODELLING - Random Forest Classifier -----------

# 7.1 Prepare data for model
model_data <- accidents %>%
  select(severity_label, number_of_vehicles, number_of_casualties,
         speed_limit, hour, road_type, light_conditions,
         weather_conditions, urban_or_rural_area) %>%
  mutate(across(c(road_type, light_conditions,
                  weather_conditions, urban_or_rural_area), as.factor)) %>%
  drop_na()

cat("Model data rows:", nrow(model_data), "\n")

# 7.2 Train / Test Split (70 / 30)
set.seed(42)
train_index <- createDataPartition(model_data$severity_label, p = 0.70, list = FALSE)
train_data  <- model_data[ train_index, ]
test_data   <- model_data[-train_index, ]

cat("Training samples:", nrow(train_data), "\n")
cat("Testing  samples:", nrow(test_data),  "\n")

# 7.3 Train Random Forest (100 trees)
set.seed(42)
rf_model <- randomForest(
  severity_label ~ .,
  data       = train_data,
  ntree      = 100,
  importance = TRUE
)

print(rf_model)

# 7.4 Predictions & Evaluation
predictions <- predict(rf_model, test_data)

conf_matrix <- confusionMatrix(predictions, test_data$severity_label)
print(conf_matrix)

# Print Key Metrics
cat("\n========== MODEL EVALUATION METRICS ==========\n")
cat("Accuracy :", round(conf_matrixix$overall["Accuracy"] * 100, 2), "%\n")
cat("Kappa    :", round(conf_matrix$overall["Kappa"], 4), "\n")

class_metrics <- conf_matrix$byClass
cat("\nPer-Class F1 Scores:\n")
print(round(class_metrics[, "F1"], 4))

cat("\nPer-Class Precision:\n")
print(round(class_metrics[, "Precision"], 4))

cat("\nPer-Class Recall:\n")
print(round(class_metrics[, "Recall"], 4))

# 7.5 Feature Importance Plot
importance_df <- as.data.frame(importance(rf_model)) %>%
  rownames_to_column("Feature") %>%
  arrange(desc(MeanDecreaseGini))

ggplot(importance_df,
       aes(x = reorder(Feature, MeanDecreaseGini),
           y = MeanDecreaseGini,
           fill = MeanDecreaseGini)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  scale_fill_viridis_c() +
  labs(title = "Feature Importance - Random Forest Model",
       x = "Feature", y = "Mean Decrease in Gini") +
  theme_minimal(base_size = 13) +
  theme(legend.position = "none",
        plot.title      = element_text(hjust = 0.5, face = "bold"))


# ---- SECTION 8: Export Cleaned Data for Power BI ---------------

write_csv(accidents, "accidents_cleaned.csv")
cat("Exported: accidents_cleaned.csv — ready for Power BI\n")