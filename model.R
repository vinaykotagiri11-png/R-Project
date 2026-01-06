library(tidyverse)
library(ggplot2)
library(dplyr)
library(rsample)

View(Agrofood)
set.seed(0)

# split data
agrofood_split<-initial_split(Agrofood_clean)
agrofood_train<-training(agrofood_split)
agrofood_test<-testing(agrofood_split)


model_data1 <- agrofood_train %>%
  select(total_emission,
         Fertilizers.Manufacturing,
         Food.Processing,
         Food.Household.Consumption,
         Food.Packaging,
         Agrifood.Systems.Waste.Disposal,
         Manure.applied.to.Soils,
         Manure.Management,
         Urban.population)

# Apply log transformation if needed
model_data1$total_emission <- log(model_data1$total_emission)

lm_model <- lm(total_emission ~ . + I(Fertilizers.Manufacturing^2) + Food.Household.Consumption:Urban.population, 
               data = model_data1)

# Plot diagnostics
par(mfrow = c(2, 2))
plot(lm_model)

# Make predictions on the test set
predictions <- predict(lm_model, newdata = agrofood_test, interval = "confidence")

# Check the summary of the model
summary(lm_model)

# View predictions (Extract fit values from the predictions matrix)
predicted_values <- predictions[, "fit"]

# Add predictions to test data (or model data if you want actual vs predicted from train set)
agrofood_test$predicted_emissions <- predicted_values

# Plot Actual vs Predicted Emissions
ggplot(agrofood_test, aes(x = total_emission, y = predicted_emissions)) +
  geom_point(color = "blue") +
  geom_abline(slope = 1, intercept = 0, color = "Red") +
  labs(title = "Actual vs Predicted Emissions", x = "Actual Emissions", y = "Predicted Emissions") +
  theme_minimal()

# Calculate residuals (difference between actual and predicted values)
residuals <- agrofood_test$total_emission - agrofood_test$predicted_emissions

#calculating r^2 to check model performance

ss_total <- sum((agrofood_test$total_emission - mean(agrofood_test$total_emission))^2)
ss_residual <- sum((agrofood_test$total_emission - agrofood_test$predicted_emissions)^2)
r_squared <- 1 - (ss_residual / ss_total)
print(paste("R^2:", r_squared))


model_data2<-agrofood_train %>%
  select(Average.Temperature..C,
         Fertilizers.Manufacturing,
         Food.Retail,
         Forestland,
         Rural.population)

lm_temp_model <- lm(Average.Temperature..C ~ ., data = model_data2)



# Summary of the model
summary(lm_temp_model)

# Predict on test data
temp_predictions <- predict(lm_temp_model, newdata = agrofood_test)

# Evaluate performance
rmse_temp <- sqrt(mean((agrofood_test$Average.Temperature..C - temp_predictions)^2))
cat("RMSE (Temperature):", rmse_temp)

# Define a threshold for "lower" temperature (e.g., mean temperature or a fixed value)
temperature_threshold <- 1  # This can be adjusted as needed


df_2020 <- agrofood_train %>% 
  filter(Year == 2020)
# Filter data for regions with temperature increase less than the threshold
df_2020_lower_temp <- df_2020 %>%
  filter(Average.Temperature..C < temperature_threshold)

# Select relevant features for clustering
cluster_data_lower_temp <- df_2020_lower_temp %>% 
  select(Savanna.fires, Forestland, Rice.Cultivation, total_emission)

# Remove rows with missing values in relevant columns for clustering
cluster_data_clean_lower_temp <- cluster_data_lower_temp %>% 
  filter(complete.cases(.))

# Scale the data
scaled_cluster_data_lower_temp <- scale(cluster_data_clean_lower_temp)

# Apply K-means clustering
set.seed(42)
kmeans_result_lower_temp <- kmeans(scaled_cluster_data_lower_temp, centers = 3, nstart = 25)


df_2020_lower_temp$Cluster <- NA
df_2020_lower_temp$Cluster[complete.cases(cluster_data_lower_temp)] <- as.factor(kmeans_result_lower_temp$cluster)

# Visualize the clustering of total emission vs average temperature increase for lower temperatures
ggplot(df_2020_lower_temp, aes(x = total_emission, y = Average.Temperature..C, color = Cluster)) +
  geom_point(size = 3) +
  labs(title = "Clustering Regions by Emission Patterns (2020) - Lower Temperature",
       x = "Total Emission",
       y = "Average Temperature Increase (°C)") +
  theme_minimal()

# Summarize the distribution of clusters by region (assuming a "Area" column exists)
cluster_summary_lower_temp <- df_2020_lower_temp %>%
  group_by(Cluster, Area) %>%
  summarize(Count = n(), .groups = 'drop') %>%
  arrange(Cluster)

print(cluster_summary_lower_temp)

# Visualize the geographic distribution of clusters
ggplot(cluster_summary_lower_temp, aes(x = Area, y = Count, fill = Cluster)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "Distribution of Clusters by Region (2020) - Lower Temperature",
       x = "Region",
       y = "Count of Regions") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))






