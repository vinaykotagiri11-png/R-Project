library(tidyverse)
library(ggplot2)
library(dplyr)

dataset <- read.csv("D:/581/final project 581/data/Agrofood.csv")

# Replace zeros with NA for specific columns
columns_to_update <-  c("Savanna.fires", "Forest.fires", "Crop.Residues", "Rice.Cultivation",
                        "Drained.organic.soils..CO2.", "Pesticides.Manufacturing", "Food.Transport", 
                        "Forestland", "Net.Forest.conversion", "Food.Household.Consumption", 
                        "Food.Retail", "On.farm.Electricity.Use", "Food.Packaging", 
                        "Agrifood.Systems.Waste.Disposal", "Food.Processing", 
                        "Fertilizers.Manufacturing", "IPPU", "Manure.applied.to.Soils", 
                        "Manure.left.on.Pasture", "Manure.Management", "Fires.in.organic.soils", 
                        "Fires.in.humid.tropical.forests", "On.farm.energy.use", 
                        "Rural.population", "Urban.population", "Total.Population...Male", 
                        "Total.Population...Female", "total_emission", "Average.Temperature..C")

Agrofood[columns_to_update] <- lapply(Agrofood[columns_to_update], 
                                      function(x) ifelse(x == 0, NA, x))



#To know about missing values
str(Agrofood)
colSums(is.na(Agrofood_clean))
View(Agrofood)

summary(Agrofood)
duplicated_rows <- Agrofood[duplicated(Agrofood), ]

# Box Plot Before Cleaning
columns_to_plot <- c("Savanna.fires", "Forestland", "Rice.Cultivation", 
                     "Pesticides.Manufacturing", 
                     "Food.Transport")

# Filter dataset to include only selected columns
Agrofood_subset <- Agrofood %>% select(all_of(columns_to_plot))

# Reshape data to long format for ggplot
Agrofood_long <- Agrofood_subset %>%
  pivot_longer(cols = everything(), 
               names_to = "Variable", 
               values_to = "Value")

# Create box plot
ggplot(Agrofood_long, aes(x = Variable, y = Value, fill = Variable)) +
  geom_boxplot(outlier.colour = "red", outlier.shape = 16, outlier.size = 2) +
  theme_minimal() +
  labs(title = "Box Plot of Selected Columns", 
       x = "Variable", 
       y = "Value") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


# By using quantile range remove outliars from the necessary column
Agrofood_clean <- Agrofood %>%
  filter(Savanna.fires < quantile(Savanna.fires, 0.95, na.rm = TRUE))

Agrofood_clean <- Agrofood %>%
  filter(Rice.Cultivation < quantile(Rice.Cultivation, 0.95, na.rm = TRUE))

Agrofood_clean <- Agrofood %>%
  filter(Pesticides.Manufacturing < quantile(Pesticides.Manufacturing, 0.95, na.rm = TRUE))

Agrofood_clean <- Agrofood %>%
  filter(Urban.population < quantile(Rural.population, 0.95, na.rm = TRUE))


Agrofood_clean <- Agrofood %>%
  filter(Manure.Management < quantile(Manure.Management, 0.95, na.rm = TRUE))

Agrofood_clean <- Agrofood %>%
  filter(Manure.applied.to.Soils < quantile(Manure.applied.to.Soils, 0.95, na.rm = TRUE))

Agrofood_clean <- Agrofood %>%
  filter(Food.Household.Consumption < quantile(Food.Household.Consumption, 0.95, na.rm = TRUE))

Agrofood_clean <- Agrofood %>%
  filter(Forestland < quantile(Forestland, 0.95, na.rm = TRUE))



# Replace all NA values with the median of each column
Agrofood_clean <- Agrofood_clean %>%
  mutate(across(everything(), ~ ifelse(is.na(.), median(., na.rm = TRUE), .)))

# Alternatively, if you want to replace NA with the median only for specific columns:
columns_to_replace <- c("Savanna.fires", "Forest.fires", "Crop.Residues", "Rice.Cultivation",
                        "Drained.organic.soils..CO2.", "Pesticides.Manufacturing", "Food.Transport", 
                        "Forestland", "Net.Forest.conversion", "Food.Household.Consumption", 
                        "Food.Retail", "On.farm.Electricity.Use", "Food.Packaging", 
                        "Agrifood.Systems.Waste.Disposal", "Food.Processing", 
                        "Fertilizers.Manufacturing", "IPPU", "Manure.applied.to.Soils", 
                        "Manure.left.on.Pasture", "Manure.Management", "Fires.in.organic.soils", 
                        "Fires.in.humid.tropical.forests", "On.farm.energy.use", 
                        "Rural.population", "Urban.population", "Total.Population...Male", 
                        "Total.Population...Female", "total_emission", "Average.Temperature..C")

Agrofood_clean <- Agrofood_clean %>%
  mutate(across(all_of(columns_to_replace), ~ ifelse(is.na(.), median(., na.rm = TRUE), .)))

#To view how many NA values are present

colSums(is.na(Agrofood_clean))

# View the cleaned dataset
head(Agrofood_clean)


# View the cleaned dataset
print(Agrofood_clean)

boxplot(Agrofood_clean$Forestland)  # Visualize outliers
data_clean <- Agrofood_clean %>%
  # Remove outliers above the 95th percentile
  filter(Agrofood_clean$Forestland < quantile(Agrofood_clean$Forestland, 0.95))

# Save the cleaned dataset to a CSV file
write.csv(Agrofood_clean, "Agrofood_cleaned.csv")
View(Agrofood_clean)


# Summarize total emissions by Area, sort in ascending order, and select the top 20
area_emissions <- Agrofood_clean %>%
  group_by(Area) %>%
  summarize(total_emission = sum(total_emission, na.rm = TRUE)) %>%
  arrange(total_emission) %>%
  slice_head(n = 20)  # Get the top 20 areas with the lowest emissions

#plot-1 Focuses on areas contributing the least emissions for targeted analysis or reporting.

# Plot the data as a bar chart
ggplot(area_emissions, aes(x = reorder(Area, total_emission), y = total_emission)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  coord_flip() + # Flip the coordinates for a horizontal bar plot
  labs(title = "Top 20 Areas by Total Emissions (Lowest to Highest)",
       x = "Area",
       y = "Total Emissions") +
  theme_minimal()


#plot2 Monitors variations in emissions over time for specific regions.

filtered_data <- Agrofood_clean %>%
  filter(Area == "Afghanistan" | Area == "American Samoa")

# Check if filtered data is empty
if (nrow(filtered_data) == 0) {
  stop("The filtered data is empty. Ensure 'Area' contains 'Afghnaistan' and 'American Samoa'.")
}

# Convert Year and total_emission columns to numeric
filtered_data$Year <- as.numeric(filtered_data$Year)
filtered_data$total_emission <- as.numeric(filtered_data$total_emission)

ggplot(filtered_data, aes(x = Year, y = total_emission, color = Area, group = Area)) +
  geom_line(linewidth = 1) +
  labs(title = "Total Emissions Over Time for Afghanistan and Amerucan Samoa",
       x = "Year",
       y = "Total Emissions",
       color = "Country") +
  theme_minimal()



#plot-3 Detects trends or abnormalities in temperature fluctuations associated with low emissions.

# Filter the dataset for the specific condition: total_emission <= 0
filtered_data2 <- Agrofood_clean %>%
  filter(total_emission <= 0)

# Calculate the median of 'Average Temperature °C'
median_temp <- median(Agrofood_clean$Average.Temperature..C, na.rm = TRUE)

# Create the plot
ggplot(filtered_data2, aes(x = total_emission, y = Average.Temperature..C)) +
  geom_point(color = "blue", alpha = 1) +  # Scatterplot
  geom_vline(xintercept = 0, color = "red", linetype = "dashed", linewidth = 1, alpha = 1) +
  # Horizontal line at median
  geom_hline(yintercept = median_temp, color = "red", linetype = "dashed", linewidth = 1, alpha = 1) + 
  labs(
    title = "Scatterplot of Total Emission vs. Average Temperature",
    x = "Total Emission",
    y = "Average Temperature (°C)"
  ) + theme_minimal()

#plot-4 Analyse geographical variations in emission-temperature relations.

# Filter rows where total_emission <= 0 and select specific columns
filtered_data3 <- Agrofood_clean %>%
  filter(total_emission <= 0) %>%
  select(Area, total_emission, Average.Temperature..C)

ggplot(filtered_data3, aes(x = total_emission, y = Average.Temperature..C, color = Area)) +
  geom_point() +
  labs(title = "Scatter Plot of Total Emission vs Average Temperature",
       x = "Total Emission",
       y = "Average Temperature (°C)") +
  theme_minimal() +
  theme(legend.position = "right")

