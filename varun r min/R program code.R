# Crop Yield Prediction using Weather Data

# Load library
library(ggplot2)

# Step 1: Create sample dataset directly
crop_data <- data.frame(
  Year = 2015:2021,
  Rainfall = c(820, 760, 900, 870, 920, 880, 950),          # mm
  Temperature = c(28.5, 29.0, 27.0, 30.2, 28.8, 29.5, 27.8), # °C
  Soil_Quality = c(7.8, 7.5, 8.0, 7.6, 8.1, 7.9, 8.2),       # 1-10 scale
  Yield = c(3.2, 2.9, 3.6, 3.1, 3.7, 3.3, 3.8)               # tons/ha
)

# Step 2: View dataset
print("Dataset:")
print(crop_data)

# Step 3: Check correlation
cor_matrix <- cor(crop_data[, c("Rainfall", "Temperature", "Soil_Quality", "Yield")])
print("Correlation Matrix:")
print(cor_matrix)

# Step 4: Scatterplot matrix
pairs(crop_data[, c("Rainfall", "Temperature", "Soil_Quality", "Yield")],
      main = "Correlation between Weather Factors and Yield")

# Step 5: Build linear regression model
model <- lm(Yield ~ Rainfall + Temperature + Soil_Quality, data = crop_data)
summary(model)

# Step 6: Predict yield
crop_data$Predicted_Yield <- predict(model, crop_data)

# Step 7: Plot actual vs predicted yield
ggplot(crop_data, aes(x = Year)) +
  geom_line(aes(y = Yield, color = "Actual Yield"), size = 1.2) +
  geom_line(aes(y = Predicted_Yield, color = "Predicted Yield"), size = 1.2, linetype = "dashed") +
  labs(title = "Actual vs Predicted Crop Yield",
       y = "Yield (tons/ha)",
       color = "Legend") +
  theme_minimal()

