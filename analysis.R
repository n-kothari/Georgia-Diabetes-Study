# r-code used 
#-------------------------------------------------------------------------------
# Load Packages and Data
library(ggplot2)
library(lmtest)
library(spdep)
library(sf)
library(tigris)
library(car)
ga_data <- na.omit(read.csv("georgia_diebetes_data.csv"))

# ------------------------------------------------------------------------------
# 1. Initial Screening (VIF)
fit_all5 <- lm(Diabetes_Rate ~ Obesity_Rate + Poverty_Rate + 
               Median_Income + Higher_Edu + Food_Insecurity, data = ga_data)
summary(fit_all5)
vif(fit_all5)

# ------------------------------------------------------------------------------
# 2. OLS Models & Breusch-Pagan Tests
# Obesity Model 
fit_obesity <- lm(Diabetes_Rate ~ Obesity_Rate, data = ga_data)
model_obesity <- summary(fit_obesity)
r_squared_obesity <- model_obesity$r.squared
r_val_obesity <- sqrt(model_obesity$r.squared)
bptest(fit_obesity)

# Poverty Model 
fit_poverty <- lm(Diabetes_Rate ~ Poverty_Rate, data = ga_data)
model_poverty <- summary(fit_poverty)
r_squared_poverty <- model_poverty$r.squared
r_val_poverty <- sqrt(model_poverty$r.squared)
bptest(fit_poverty)

# ------------------------------------------------------------------------------
# 3. Global/Local Moran's I
ga_shapes <- counties(state = "GA", cb = TRUE)
ga_shapes$NAME_lower <- tolower(trimws(ga_shapes$NAME))
ga_data$County_lower <- tolower(trimws(ga_data$County_County))

ga_spatial <- merge(ga_shapes, ga_data, by.x = "NAME_lower", by.y = "County_lower")

# Define Queen contiguity
neighbors <- poly2nb(ga_spatial, queen = TRUE)
weights_matrix <- nb2listw(neighbors, style = "W")

# Global Moran's I on Residuals
fit_obesity_spatial <- lm(Diabetes_Rate ~ Obesity_Rate, data = ga_spatial)
moran_test_obesity <- lm.morantest(fit_obesity_spatial, weights_matrix)
print(moran_test_obesity)

fit_poverty_spatial <- lm(Diabetes_Rate ~ Poverty_Rate, data = ga_spatial)
moran_test_poverty <- lm.morantest(fit_poverty_spatial, weights_matrix)
print(moran_test_poverty)

# Global Moran's I on Diabetes Prevalence
moran_test_diabetes <- moran.test(ga_spatial$Diabetes_Rate, weights_matrix)
print(moran_test_diabetes)

# Global Moran’s I on Poverty Rate 
moran_test_poverty <- moran.test(ga_spatial$Poverty_Rate, weights_matrix) 
print(moran_test_poverty) 

# Local Moran's I with Benjamini-Hochberg FDR Correction (q < 0.05)
local_moran_diabetes <- localmoran(ga_spatial$Diabetes_Rate, weights_matrix, 
                                   alternative = "two.sided", p.adjust.method = "BH")
ga_spatial$lm.i <- local_moran_diabetes[, 1]
ga_spatial$lm.p <- local_moran_diabetes[, 5]

# ------------------------------------------------------------------------------
# 4. Graphs

# Obesity Scatterplot
ggplot(ga_data, aes(x = Obesity_Rate, y = Diabetes_Rate)) +
  geom_jitter(color = "navy", size = 2, alpha = 0.6, width = 0.2, height = 0.2) +
  geom_smooth(method = "lm", color = "maroon") +
  labs(
    title = "Obesity vs. Diabetes Prevalence in Georgia Counties",
    subtitle = paste("r =", round(r_val_obesity, 3), 
                     "R^2 =", round(r_squared_obesity, 3), 
                     "p < 0.001 (N =", nrow(ga_data), ")"),
    x = "Adult Obesity Rate (%)",
    y = "Adult Diabetes Prevalence (%)"
  ) +
  theme_minimal()

# Obesity Residual Plot
ga_data$residuals_obesity <- resid(fit_obesity)
ga_data$fitted_obesity <- fitted(fit_obesity)

ggplot(ga_data, aes(x = fitted_obesity, y = residuals_obesity)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray") +
  geom_jitter(color = "navy", size = 2, alpha = 0.6, width = 0.2, height = 0.2) +
  labs(
    title = "Residual plot for Obesity vs. Diabetes Prevalence",
  ) +
  theme_minimal()

# Poverty Scatterplot
ggplot(ga_data, aes(x = Poverty_Rate, y = Diabetes_Rate)) +
  geom_jitter(color = "navy", size = 2, alpha = 0.6, width = 0.2, height = 0.2) +
  geom_smooth(method = "lm", color = "maroon") +
  labs(
    title = "Poverty vs. Diabetes Prevalence in Georgia Counties",
    subtitle = paste("r =", round(r_val_poverty, 3), 
                     "R^2 =", round(r_squared_poverty, 3), 
                     "p < 0.001 (N =", nrow(ga_data), ")"),
    x = "Poverty Rate (%)",
    y = "Adult Diabetes Prevalence (%)"
  ) +
  theme_minimal()

# Poverty Residual Plot
ga_data$residuals_poverty <- resid(fit_poverty)
ga_data$fitted_poverty <- fitted(fit_poverty)

ggplot(ga_data, aes(x = fitted_poverty, y = residuals_poverty)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray") +
  geom_jitter(color = "navy", size = 2, alpha = 0.6, width = 0.2, height = 0.2) +
  labs(
    title = "Residual Plot for Poverty vs. Diabetes Prevalence",
  ) +
  theme_minimal()
