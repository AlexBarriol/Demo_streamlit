library(magick)

# Load the satellite analysis data
satellite_data <- read.csv("satellite_analysis.csv")
satellite_data$date <- as.Date(satellite_data$date)

# Check the brightness distribution
summary(satellite_data$mean_brightness)

quantile(
  satellite_data$mean_brightness,
  c(0, 0.01, 0.025, 0.05, 0.1, 0.25, 0.5, 0.75, 1)
)

# Count images with very low brightness
sapply(
  c(0, 0.01, 0.05, 0.1, 0.2),
  function(x)
  {
    sum(satellite_data$mean_brightness <= x)
  }
)

# Find the six darkest satellite images
dark_images <- satellite_data[
  order(satellite_data$mean_brightness),
][1:6, ]

dark_images[, c(
  "date",
  "mean_brightness",
  "contrast",
  "bright_ratio"
)]

# Display the darkest satellite images
par(
  mfrow = c(2, 3),
  mar = c(1, 1, 3, 1)
)

for (i in 1:6)
{
  plot(image_read(dark_images$file[i]))
  
  title(
    paste0(
      dark_images$date[i],
      "\nBrightness = ",
      round(dark_images$mean_brightness[i], 4)
    )
  )
}

par(mfrow = c(1, 1))

# Identify black satellite images
invalid_images <- satellite_data[
  satellite_data$mean_brightness == 0,
]

nrow(invalid_images)

100 * nrow(invalid_images) / nrow(satellite_data)

# Check invalid images by year
table(invalid_images$year)

# Check nearly black images
summary(
  satellite_data$mean_brightness[
    satellite_data$mean_brightness > 0
  ]
)

sum(satellite_data$mean_brightness <= 0.01)
sum(satellite_data$mean_brightness <= 0.05)
sum(satellite_data$mean_brightness <= 0.1)

# Load the saved RGB matrix
satellite_mX <- readRDS("satellite_rgb.rds")

# Remove completely black images
satellite_clean <- satellite_data[
  satellite_data$mean_brightness > 0,
]

# Match the RGB matrix by date
row_index <- match(
  as.character(satellite_clean$date),
  rownames(satellite_mX)
)

stopifnot(!anyNA(row_index))

satellite_mX_clean <- satellite_mX[row_index, , drop = FALSE]

# Check the cleaned data
dim(satellite_clean)
dim(satellite_mX_clean)

stopifnot(
  identical(
    rownames(satellite_mX_clean),
    as.character(satellite_clean$date)
  )
)

table(satellite_clean$year)

# Compare yearly brightness before and after cleaning
brightness_before <- tapply(
  satellite_data$mean_brightness,
  satellite_data$year,
  mean
)

brightness_after <- tapply(
  satellite_clean$mean_brightness,
  satellite_clean$year,
  mean
)

round(
  cbind(
    Before = brightness_before,
    After = brightness_after,
    Difference = brightness_after - brightness_before
  ),
  4
)

library(irlba)

# Recalculate PCA using valid images
set.seed(42)

satellite_pca_clean <- prcomp_irlba(
  satellite_mX_clean,
  n = 20,
  center = TRUE,
  scale. = FALSE
)

# Calculate explained variance
total_variance_clean <- sum(
  apply(satellite_mX_clean, 2, var)
)

explained_clean <- 100 *
  satellite_pca_clean$sdev^2 / total_variance_clean

variance_clean <- data.frame(
  PC = paste0("PC", 1:20),
  Explained = explained_clean,
  Cumulative = cumsum(explained_clean)
)

print(variance_clean)

# Compare PC1 with brightness and PM2.5
cor(
  satellite_pca_clean$x[, 1],
  satellite_clean$mean_brightness
)

cor(
  satellite_pca_clean$x[, 1],
  satellite_clean$pm25
)

# Compare image features and pollutants
features <- c(
  "mean_brightness",
  "contrast",
  "mean_red",
  "mean_green",
  "mean_blue",
  "bright_ratio"
)

pollutants <- c(
  "pm25", "pm10", "no2",
  "o3", "co", "so2"
)

round(
  cor(
    satellite_clean[, features],
    satellite_clean[, pollutants]
  ),
  3
)

# Create PCA scores with daily metadata
pc_columns <- paste0("PC", 1:20)

scores_clean <- data.frame(
  satellite_clean,
  satellite_pca_clean$x
)

pc_cor_clean <- cor(
  scores_clean[, pc_columns],
  scores_clean[, pollutants]
)

# Create a folder for the cleaned results
dir.create(
  "satellite_clean_results",
  showWarnings = FALSE
)

write.csv(
  satellite_clean,
  "satellite_clean_results/satellite_analysis.csv",
  row.names = FALSE
)

write.csv(
  scores_clean,
  "satellite_clean_results/satellite_pca_scores.csv",
  row.names = FALSE
)

write.csv(
  variance_clean,
  "satellite_clean_results/satellite_pca_variance.csv",
  row.names = FALSE
)

write.csv(
  pc_cor_clean,
  "satellite_clean_results/satellite_pc_correlations.csv"
)

saveRDS(
  satellite_pca_clean,
  "satellite_clean_results/satellite_pca.rds"
)

# Calculate the overall average image
average_clean <- colMeans(satellite_mX_clean)

# Calculate seasonal average images
season_names <- c(
  "Spring", "Summer", "Autumn", "Winter"
)

season_average_clean <- matrix(
  0,
  nrow = 4,
  ncol = ncol(satellite_mX_clean)
)

rownames(season_average_clean) <- season_names

for (i in 1:4)
{
  selected <- satellite_clean$season == season_names[i]
  
  season_average_clean[i, ] <- colMeans(
    satellite_mX_clean[selected, , drop = FALSE]
  )
}

# Calculate averages for low and high PM2.5 days
low_threshold <- quantile(satellite_clean$pm25, 0.1)
high_threshold <- quantile(satellite_clean$pm25, 0.9)

average_low_clean <- colMeans(
  satellite_mX_clean[
    satellite_clean$pm25 <= low_threshold,
    , drop = FALSE
  ]
)

average_high_clean <- colMeans(
  satellite_mX_clean[
    satellite_clean$pm25 >= high_threshold,
    , drop = FALSE
  ]
)

# Save an RGB vector as a PNG image
save_clean_image <- function(values, filename)
{
  values <- pmin(pmax(values, 0), 1)
  
  width <- 64
  height <- 56
  n_pixels <- width * height
  
  rgb_image <- array(
    0,
    dim = c(height, width, 3)
  )
  
  for (i in 1:3)
  {
    index <- ((i - 1) * n_pixels + 1):(i * n_pixels)
    
    rgb_image[, , i] <- t(
      matrix(values[index], width, height)
    )
  }
  
  png(filename, width = 640, height = 560)
  on.exit(dev.off())
  
  par(mar = c(0, 0, 0, 0))
  
  plot(as.raster(rgb_image))
}

dir.create(
  "satellite_clean_results/images",
  showWarnings = FALSE
)

# Save the overall average image
save_clean_image(
  average_clean,
  "satellite_clean_results/images/average.png"
)

# Save seasonal average images
for (i in 1:4)
{
  save_clean_image(
    season_average_clean[i, ],
    paste0(
      "satellite_clean_results/images/",
      tolower(season_names[i]),
      ".png"
    )
  )
}

# Save average images by pollution level
save_clean_image(
  average_low_clean,
  "satellite_clean_results/images/low_pm25.png"
)

save_clean_image(
  average_high_clean,
  "satellite_clean_results/images/high_pm25.png"
)

# Save image changes along each principal component
for (i in 1:20)
{
  change <- satellite_pca_clean$sdev[i] *
    satellite_pca_clean$rotation[, i]
  
  save_clean_image(
    average_clean - change,
    paste0(
      "satellite_clean_results/images/pc",
      i,
      "_negative.png"
    )
  )
  
  save_clean_image(
    average_clean + change,
    paste0(
      "satellite_clean_results/images/pc",
      i,
      "_positive.png"
    )
  )
}

length(
  list.files(
    "satellite_clean_results/images",
    pattern = "\\.png$"
  )
)

dim(scores_clean)
dim(pc_cor_clean)

round(pc_cor_clean, 3)

# Load bike rental data
bike <- read.csv("bike_summary_2020_2025.csv")
bike$date <- as.Date(bike$date)

# Calculate total daily rentals
daily_bike <- aggregate(
  rental_count ~ date,
  data = bike,
  FUN = sum
)

# Count available hours for each day
daily_hours <- aggregate(
  hour ~ date,
  data = bike,
  FUN = function(x) length(unique(x))
)

names(daily_hours)[2] <- "available_hours"

daily_bike <- merge(
  daily_bike,
  daily_hours,
  by = "date"
)

# Merge bike rentals, pollution and satellite data
integrated_data <- merge(
  daily_bike,
  scores_clean,
  by = "date"
)

# Keep days with complete hourly bike records
integrated_data <- integrated_data[
  integrated_data$available_hours == 24,
]

# Check the integrated dataset
dim(integrated_data)
colSums(is.na(integrated_data))

# Calculate correlations with daily bike rentals
round(
  cor(
    integrated_data[, c(features, pollutants, pc_columns)],
    integrated_data$rental_count
  ),
  3
)

# Create year-month groups
integrated_data$period <- format(
  integrated_data$date,
  "%Y-%m"
)

# Define variables for correlation analysis
analysis_variables <- c(
  features,
  pollutants,
  pc_columns
)

# Remove year-month averages from daily rentals
rentals_adjusted <- integrated_data$rental_count -
  ave(
    integrated_data$rental_count,
    integrated_data$period
  )

# Compare raw and adjusted correlations
integrated_cor <- data.frame(
  Variable = analysis_variables,
  Raw = NA_real_,
  Adjusted = NA_real_
)

for (i in seq_along(analysis_variables))
{
  x <- integrated_data[[analysis_variables[i]]]
  
  x_adjusted <- x - ave(
    x,
    integrated_data$period
  )
  
  integrated_cor$Raw[i] <- cor(
    x,
    integrated_data$rental_count
  )
  
  integrated_cor$Adjusted[i] <- cor(
    x_adjusted,
    rentals_adjusted
  )
}

print(integrated_cor, digits = 3)

# Compare correlations before and after adjustment
par(mar = c(9, 4, 3, 1))

barplot(
  t(as.matrix(integrated_cor[1:12, c("Raw", "Adjusted")])),
  beside = TRUE,
  names.arg = integrated_cor$Variable[1:12],
  col = c("steelblue", "orange"),
  las = 2,
  ylim = c(-0.6, 0.6),
  ylab = "Pearson correlation",
  main = "Daily bike rentals: Raw vs adjusted correlations",
  legend.text = c("Raw", "Adjusted"),
  args.legend = list(x = "topright", bty = "n")
)

abline(h = 0, col = "gray")

# Create calendar variables
integrated_data$period <- factor(
  integrated_data$period
)

integrated_data$weekday <- factor(
  format(integrated_data$date, "%u"),
  levels = 1:7,
  labels = c(
    "Monday", "Tuesday", "Wednesday",
    "Thursday", "Friday", "Saturday", "Sunday"
  )
)

# Calendar variables only
model1 <- lm(
  rental_count ~ period + weekday,
  data = integrated_data
)

# Add air pollution variables
model2 <- lm(
  rental_count ~ period + weekday +
    pm25 + pm10 + no2 + o3 + co + so2,
  data = integrated_data
)

# Add satellite PCA scores
model3 <- lm(
  reformulate(
    c(
      "period",
      "weekday",
      pollutants,
      pc_columns
    ),
    response = "rental_count"
  ),
  data = integrated_data
)

# Compare model performance
models <- list(model1, model2, model3)

model_comparison <- data.frame(
  Model = c(
    "Calendar",
    "Calendar + Pollution",
    "Calendar + Pollution + Satellite"
  ),
  R2 = sapply(
    models,
    function(m) summary(m)$r.squared
  ),
  Adjusted_R2 = sapply(
    models,
    function(m) summary(m)$adj.r.squared
  ),
  RMSE = sapply(
    models,
    function(m) sqrt(mean(residuals(m)^2))
  )
)

print(model_comparison, digits = 4)

print(integrated_cor, digits = 3, row.names = FALSE)

sapply(models, nobs)

anova(model1, model2, model3)

# Save the integrated analysis results
write.csv(
  integrated_data,
  "integrated_data.csv",
  row.names = FALSE
)

write.csv(
  integrated_cor,
  "integrated_correlations.csv",
  row.names = FALSE
)

write.csv(
  model_comparison,
  "integrated_model_comparison.csv",
  row.names = FALSE
)

# Select variables for the combined correlation matrix
combined_variables <- c(
  "rental_count",
  pollutants,
  features,
  pc_columns
)

# Calculate raw correlations
combined_cor <- cor(
  integrated_data[, combined_variables]
)

# Remove year-month averages
combined_adjusted <- integrated_data[, combined_variables]

for (v in combined_variables)
{
  combined_adjusted[[v]] <-
    combined_adjusted[[v]] -
    ave(
      combined_adjusted[[v]],
      integrated_data$period
    )
}

# Calculate adjusted correlations
combined_cor_adjusted <- cor(
  combined_adjusted
)

dim(combined_cor)
dim(combined_cor_adjusted)

# Save the combined correlation matrices
write.csv(
  combined_cor,
  "integrated_heatmap_raw.csv"
)

write.csv(
  combined_cor_adjusted,
  "integrated_heatmap_adjusted.csv"
)

list.files(pattern = "^integrated_.*\\.csv$")

# Save the integrated analysis results
write.csv(
  integrated_data,
  "integrated_data.csv",
  row.names = FALSE
)

write.csv(
  integrated_cor,
  "integrated_correlations.csv",
  row.names = FALSE
)

write.csv(
  model_comparison,
  "integrated_model_comparison.csv",
  row.names = FALSE
)

list.files(pattern = "^integrated_.*\\.csv$")
