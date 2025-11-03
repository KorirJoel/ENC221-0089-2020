# Load necessary libraries
library(raster)

# Set your working directory to the location of your raster files
setwd("C:/Users/morgan/Desktop/basin")

# Define the years you want to process
years <- c(2000, 2008, 2016, 2024)

# Function to extract values for specific areas (roads or buildup)
extract_values <- function(raster, mask_raster) {
  # Mask the raster to extract values for specific areas (roads or buildup)
  extracted_raster <- mask(raster, mask_raster)
  return(values(extracted_raster))
}

# Function to calculate Pearson's correlation coefficient
calculate_correlation <- function(x, y) {
  # Remove NA values from both vectors
  valid_indices <- complete.cases(x, y)
  x_cleaned <- x[valid_indices]
  y_cleaned <- y[valid_indices]
  
  if (length(x_cleaned) > 1) {
    # Calculate Pearson correlation
    correlation <- cor(x_cleaned, y_cleaned, method = "pearson")
    return(correlation)
  } else {
    return(NA)  # Return NA if there are not enough valid data points
  }
}

# Loop through each year and calculate the correlation
for (year in years) {
  # Load the raster datasets for each year
  soil_loss_raster <- raster(paste0("soil_loss_", year, ".tif"))
  
  # Load the runoff raster datasets for roads and buildup for each year
  runoff_roads_raster <- raster(paste0("stormwater_runoff_roads_", year, ".tif"))
  runoff_buildup_raster <- raster(paste0("stormwater_runoff_buildup_", year, ".tif"))
  
  # Load the classification rasters for roads and buildup
  roads_raster <- raster(paste0("impervious_roads_", year, ".tif"))
  buildup_raster <- raster(paste0("impervious_buildup_", year, ".tif"))
  
  # Extract the values for soil loss and stormwater runoff for roads and buildup
  soil_loss_roads <- extract_values(soil_loss_raster, roads_raster)
  runoff_roads <- extract_values(runoff_roads_raster, roads_raster)
  
  soil_loss_buildup <- extract_values(soil_loss_raster, buildup_raster)
  runoff_buildup <- extract_values(runoff_buildup_raster, buildup_raster)
  
  # Calculate the correlation for roads and buildup
  corr_roads <- calculate_correlation(soil_loss_roads, runoff_roads)
  corr_buildup <- calculate_correlation(soil_loss_buildup, runoff_buildup)
  
  # Print the correlation results for the current year
  cat("Year:", year, "\n")
  cat("Pearson correlatioan between Soil Loss and Stormwater Runoff for Roads:", corr_roads, "\n")
  cat("Pearson correlation between Soil Loss and Stormwater Runoff for Buildup:", corr_buildup, "\n\n")
}