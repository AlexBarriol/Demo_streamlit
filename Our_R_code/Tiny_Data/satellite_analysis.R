library(magick)

# Load the preprocessed satellite data
satellite_features <- read.csv("satellite_features.csv")
satellite_features$date <- as.Date(satellite_features$date)

satellite_mX <- readRDS("satellite_rgb.rds")

# Load the preprocessed air pollution data
air <- read.csv(
  "seoul_pollution_wide.csv",
  fileEncoding = "UTF-8"
)

# Check the dimensions and date alignment
dim(satellite_features)
dim(satellite_mX)
dim(air)

identical(
  rownames(satellite_mX),
  as.character(satellite_features$date)
)

# Data & satellite combination
# Define the six pollutants
pollutants <- c(
  "pm25", "pm10", "no2",
  "o3", "co", "so2"
)

# Find the columns of one pollutant
air_columns <- function(pollutant)
{
  columns <- names(air)[
    startsWith(names(air), paste0(pollutant, "_"))
  ]
  
  return(columns)
}

# Calculate daily averages across all 49 stations
air_daily <- function(pollutant)
{
  columns <- air_columns(pollutant)
  
  values <- colMeans(air[, columns])
  
  dates <- as.Date(
    sub(paste0(pollutant, "_"), "", columns),
    "%Y%m%d"
  )
  
  result <- data.frame(
    date = dates,
    value = values
  )
  
  names(result)[2] <- pollutant
  
  return(result)
}

# Combine the daily values of all six pollutants
air_daily_list <- lapply(pollutants, air_daily)

air_combined <- Reduce(
  function(x, y)
  {
    merge(x, y, by = "date")
  },
  air_daily_list
)

dim(air_combined)
head(air_combined)
colSums(is.na(air_combined))

# Combine satellite features with air pollution data
satellite_data <- merge(
  satellite_features,
  air_combined,
  by = "date"
)

# Check the merged dataset
dim(satellite_data)
head(satellite_data)
colSums(is.na(satellite_data))

sum(duplicated(satellite_data$date))

range(satellite_data$date)

# Check whether any dates were lost
setdiff(
  satellite_features$date,
  satellite_data$date
)

# Create year and month variables
satellite_data$year <- as.numeric(
  format(satellite_data$date, "%Y")
)

satellite_data$month <- as.numeric(
  format(satellite_data$date, "%m")
)

# Assign seasons based on the month
satellite_data$season <- ifelse(
  satellite_data$month %in% c(3, 4, 5),
  "Spring",
  ifelse(
    satellite_data$month %in% c(6, 7, 8),
    "Summer",
    ifelse(
      satellite_data$month %in% c(9, 10, 11),
      "Autumn",
      "Winter"
    )
  )
)

# Set the order of seasons
satellite_data$season <- factor(
  satellite_data$season,
  levels = c("Spring", "Summer", "Autumn", "Winter")
)

dim(satellite_data)

table(satellite_data$season)

head(satellite_data)

# comparison
# Find the days with the highest and lowest PM2.5
high_day <- satellite_data[
  which.max(satellite_data$pm25),
]

low_day <- satellite_data[
  which.min(satellite_data$pm25),
]

high_day[, c("date", "pm25")]
low_day[, c("date", "pm25")]

# Display the original satellite images
par(
  mfrow = c(1, 2),
  mar = c(1, 1, 4, 1)
)

plot(image_read(high_day$file))

title(
  main = paste(
    "Highest PM2.5:", high_day$date,
    "\nPM2.5 =", round(high_day$pm25, 1)
  )
)

plot(image_read(low_day$file))

title(
  main = paste(
    "Lowest PM2.5:", low_day$date,
    "\nPM2.5 =", round(low_day$pm25, 1)
  )
)

par(mfrow = c(1, 1))

# Select a year and month for comparison
selected_year <- 2025
selected_month <- 3

selected_data <- satellite_data[
  satellite_data$year == selected_year &
    satellite_data$month == selected_month,
]

# Find the highest and lowest PM2.5 days
high_day <- selected_data[
  which.max(selected_data$pm25),
]

low_day <- selected_data[
  which.min(selected_data$pm25),
]

# Compare satellite images within the same month
par(
  mfrow = c(1, 2),
  mar = c(1, 1, 4, 1)
)

plot(image_read(high_day$file))

title(
  paste(
    "High PM2.5:", high_day$date,
    "\nPM2.5 =", round(high_day$pm25, 1)
  )
)

plot(image_read(low_day$file))

title(
  paste(
    "Low PM2.5:", low_day$date,
    "\nPM2.5 =", round(low_day$pm25, 1)
  )
)

par(mfrow = c(1, 1))

# image EDA 
# Define the image features and readable labels
image_features <- c(
  "mean_brightness",
  "contrast",
  "mean_red",
  "mean_green",
  "mean_blue",
  "bright_ratio"
)

feature_names <- c(
  "Mean brightness",
  "Contrast",
  "Mean red",
  "Mean green",
  "Mean blue",
  "Bright pixel ratio"
)

# Display the distribution of each image feature
par(
  mfrow = c(2, 3),
  mar = c(3, 3, 2, 1),
  cex.main = 0.9,
  cex.lab = 0.8
)

for (i in 1:length(image_features))
{
  hist(
    satellite_data[[image_features[i]]],
    breaks = 30,
    col = "steelblue",
    border = "white",
    main = feature_names[i],
    xlab = "Value"
  )
}

par(mfrow = c(1, 1))

# Compare PM2.5 with each image feature
par(
  mfrow = c(2, 3),
  mar = c(3, 3, 2, 1),
  cex.main = 0.9,
  cex.lab = 0.8
)

for (i in 1:length(image_features))
{
  x <- satellite_data[[image_features[i]]]
  y <- satellite_data$pm25
  
  r <- cor(x, y)
  
  plot(
    x, y,
    pch = 16,
    cex = 0.6,
    col = adjustcolor("steelblue", 0.3),
    xlab = feature_names[i],
    ylab = "PM2.5",
    main = paste(
      feature_names[i],
      "\nr =", round(r, 3)
    )
  )
  
  abline(
    lm(y ~ x),
    col = "orange",
    lwd = 2
  )
}

par(mfrow = c(1, 1))

# Create a group for each year and month
period <- format(satellite_data$date, "%Y-%m")

# Compare raw and season-adjusted correlations
correlation_result <- data.frame(
  Feature = feature_names,
  Raw = NA_real_,
  Adjusted = NA_real_
)

# Remove monthly averages from PM2.5
pm25_adjusted <- satellite_data$pm25 -
  ave(satellite_data$pm25, period)

for (i in 1:length(image_features))
{
  x <- satellite_data[[image_features[i]]]
  
  # Remove the monthly average of each feature
  x_adjusted <- x - ave(x, period)
  
  correlation_result$Raw[i] <- cor(
    x,
    satellite_data$pm25
  )
  
  correlation_result$Adjusted[i] <- cor(
    x_adjusted,
    pm25_adjusted
  )
}

print(correlation_result)

# Display correlations before and after adjustment
values <- rbind(
  correlation_result$Raw,
  correlation_result$Adjusted
)

par(mar = c(10, 4, 3, 1))

barplot(
  values,
  beside = TRUE,
  names.arg = feature_names,
  las = 2,
  col = c("steelblue", "orange"),
  ylim = c(-1, 1),
  ylab = "Pearson correlation",
  main = "Image features and PM2.5",
  legend.text = c("Raw", "Season-adjusted"),
  args.legend = list(
    x = "topright",
    bty = "n"
  )
)

abline(h = 0, col = "gray")

# heatmap 
# Calculate correlations between image features and pollutants
satellite_cor <- cor(
  satellite_data[, image_features],
  satellite_data[, pollutants]
)

rownames(satellite_cor) <- feature_names

colnames(satellite_cor) <- c(
  "PM2.5", "PM10", "NO2",
  "O3", "CO", "SO2"
)

round(satellite_cor, 3)

# Display the correlation heatmap
colors <- colorRampPalette(
  c("#B2182B", "white", "#2166AC")
)(100)

par(mar = c(5, 11, 3, 2))

image(
  1:6, 1:6,
  t(satellite_cor[6:1, ]),
  col = colors,
  zlim = c(-1, 1),
  axes = FALSE,
  xlab = "",
  ylab = "",
  main = "Satellite features and air pollution"
)

axis(
  1,
  at = 1:6,
  labels = colnames(satellite_cor)
)

axis(
  2,
  at = 1:6,
  labels = rev(rownames(satellite_cor)),
  las = 1
)

# Add correlation values to each cell
for (i in 1:6)
{
  for (j in 1:6)
  {
    value <- satellite_cor[i, j]
    
    text(
      j, 7 - i,
      round(value, 2),
      col = ifelse(
        abs(value) > 0.6,
        "white",
        "black"
      )
    )
  }
}

# weather image comparison
# Define colors for the four seasons
season_colors <- c(
  "Spring" = "#A8C66C",
  "Summer" = "#74C9D4",
  "Autumn" = "#E9B872",
  "Winter" = "#A9BCD0"
)

# Compare image features across seasons
par(
  mfrow = c(2, 3),
  mar = c(3, 3, 2, 1),
  cex.main = 0.9,
  cex.lab = 0.8
)

for (i in 1:length(image_features))
{
  boxplot(
    satellite_data[[image_features[i]]] ~
      satellite_data$season,
    col = season_colors,
    main = feature_names[i],
    xlab = "",
    ylab = "Value"
  )
}

par(mfrow = c(1, 1))

# RGB 
# Convert an RGB vector back into a color image
draw_satellite <- function(values)
{
  width <- 64
  height <- 56
  n_pixels <- width * height
  
  # Keep pixel values within the range 0-1
  values <- pmin(pmax(values, 0), 1)
  
  # Separate the three color channels
  red <- values[1:n_pixels]
  
  green <- values[
    (n_pixels + 1):(2 * n_pixels)
  ]
  
  blue <- values[
    (2 * n_pixels + 1):(3 * n_pixels)
  ]
  
  # Reconstruct the RGB image
  rgb_image <- array(
    0,
    dim = c(height, width, 3)
  )
  
  rgb_image[, , 1] <- t(
    matrix(red, width, height)
  )
  
  rgb_image[, , 2] <- t(
    matrix(green, width, height)
  )
  
  rgb_image[, , 3] <- t(
    matrix(blue, width, height)
  )
  
  plot(as.raster(rgb_image))
}

# Compare the resized image and the reconstructed image
par(
  mfrow = c(1, 2),
  mar = c(1, 1, 3, 1)
)

plot(
  image_resize(
    image_read(satellite_features$file[1]),
    "64x56!"
  )
)

title("Resized image")

draw_satellite(satellite_mX[1, ])

title("Reconstructed RGB image")

par(mfrow = c(1, 1))

# Calculate the average RGB satellite image
average_satellite <- colMeans(satellite_mX)

par(mar = c(1, 1, 3, 1))

draw_satellite(average_satellite)

title("Average satellite image, 2020-2025")

# Match the RGB matrix to the merged dataset
row_index <- match(
  rownames(satellite_mX),
  as.character(satellite_data$date)
)

stopifnot(!anyNA(row_index))

rgb_metadata <- satellite_data[row_index, ]

# Calculate the average RGB image for each season
season_average <- matrix(
  0,
  nrow = 4,
  ncol = ncol(satellite_mX)
)

season_names <- c(
  "Spring", "Summer", "Autumn", "Winter"
)

rownames(season_average) <- season_names

for (i in 1:4)
{
  selected <- rgb_metadata$season == season_names[i]
  
  season_average[i, ] <- colMeans(
    satellite_mX[selected, , drop = FALSE]
  )
}

# Display the seasonal average images
par(
  mfrow = c(2, 2),
  mar = c(1, 1, 3, 1)
)

for (i in 1:4)
{
  draw_satellite(season_average[i, ])
  
  title(season_names[i])
}

par(mfrow = c(1, 1))

# Define high and low PM2.5 groups
low_threshold <- quantile(
  rgb_metadata$pm25, 0.1
)

high_threshold <- quantile(
  rgb_metadata$pm25, 0.9
)

low_group <- rgb_metadata$pm25 <= low_threshold

high_group <- rgb_metadata$pm25 >= high_threshold

# Check the thresholds and group sizes
low_threshold
high_threshold

sum(low_group)
sum(high_group)

# Calculate the average images of both groups
average_low <- colMeans(
  satellite_mX[low_group, , drop = FALSE]
)

average_high <- colMeans(
  satellite_mX[high_group, , drop = FALSE]
)

# Compare the average RGB images
par(
  mfrow = c(1, 2),
  mar = c(1, 1, 3, 1)
)

draw_satellite(average_low)
title("Low PM2.5: Bottom 10%")

draw_satellite(average_high)
title("High PM2.5: Top 10%")

par(mfrow = c(1, 1))

# high
library(irlba)

# Set the random seed for reproducibility
set.seed(42)

# Calculate the first 20 principal components
satellite_pca <- prcomp_irlba(
  satellite_mX,
  n = 20,
  center = TRUE,
  scale. = FALSE
)

# Check the PCA results

dim(satellite_pca$x)

dim(satellite_pca$rotation)

length(satellite_pca$center)

satellite_pca$sdev

# Calculate the total variance of the RGB matrix
total_variance <- sum(
  apply(satellite_mX, 2, var)
)

# Calculate the explained variance of each PC
satellite_variance <- satellite_pca$sdev^2 /
  total_variance

# Create an explained variance table
variance_table <- data.frame(
  PC = paste0(
    "PC", 1:length(satellite_variance)
  ),
  Explained = satellite_variance * 100,
  Cumulative = cumsum(satellite_variance) * 100
)

print(variance_table)

# Display the explained and cumulative variance
par(
  mfrow = c(1, 2),
  mar = c(5, 5, 3, 1)
)

barplot(
  variance_table$Explained,
  names.arg = variance_table$PC,
  col = "steelblue",
  las = 2,
  ylab = "Explained variance (%)",
  main = "Satellite RGB PCA"
)

plot(
  1:nrow(variance_table),
  variance_table$Cumulative,
  type = "b",
  pch = 16,
  col = "steelblue",
  ylim = c(0, 100),
  xlab = "Number of PCs",
  ylab = "Cumulative variance (%)",
  main = "Cumulative explained variance"
)

par(mfrow = c(1, 1))

# PCA score map
# Combine PCA scores with the daily metadata
satellite_scores <- data.frame(
  rgb_metadata,
  satellite_pca$x
)

dim(satellite_scores)

head(
  satellite_scores[, c(
    "date", "season", "pm25",
    "PC1", "PC2", "PC3"
  )]
)

# Color the PCA scores by season
point_colors <- season_colors[
  as.character(satellite_scores$season)
]

plot(
  satellite_scores$PC1,
  satellite_scores$PC2,
  pch = 16,
  cex = 0.7,
  col = adjustcolor(point_colors, 0.6),
  xlab = paste0(
    "PC1 (",
    round(satellite_variance[1] * 100, 1),
    "%)"
  ),
  ylab = paste0(
    "PC2 (",
    round(satellite_variance[2] * 100, 1),
    "%)"
  ),
  main = "Satellite PCA by season"
)

legend(
  "topright",
  legend = names(season_colors),
  col = season_colors,
  pch = 16,
  bty = "n"
)

library(ggplot2)

# Color the PCA scores by PM2.5 concentration
ggplot(
  satellite_scores,
  aes(
    x = PC1,
    y = PC2,
    color = pm25
  )
) +
  geom_point(
    alpha = 0.7,
    size = 1.5
  ) +
  scale_color_gradient(
    low = "steelblue",
    high = "#B2182B"
  ) +
  labs(
    title = "Satellite PCA by PM2.5",
    x = paste0(
      "PC1 (",
      round(satellite_variance[1] * 100, 1),
      "%)"
    ),
    y = paste0(
      "PC2 (",
      round(satellite_variance[2] * 100, 1),
      "%)"
    ),
    color = "PM2.5"
  ) +
  theme_minimal()

# Calculate correlations between PCs and pollutants
pc_columns <- paste0("PC", 1:20)

pc_pollution_cor <- cor(
  satellite_scores[, pc_columns],
  satellite_scores[, pollutants]
)

round(pc_pollution_cor, 3)

# Display PC correlations with PM2.5
par(mar = c(6, 4, 3, 1))

barplot(
  pc_pollution_cor[, "pm25"],
  col = ifelse(
    pc_pollution_cor[, "pm25"] >= 0,
    "steelblue",
    "orange"
  ),
  las = 2,
  ylim = c(-1, 1),
  ylab = "Pearson correlation",
  main = "Principal components and PM2.5"
)

abline(h = 0, col = "gray")

# meaning 
# Visualize image changes along the first three PCs
par(
  mfrow = c(3, 3),
  mar = c(1, 1, 3, 1)
)

for (i in 1:3)
{
  center <- satellite_pca$center
  loading <- satellite_pca$rotation[, i]
  pc_sd <- satellite_pca$sdev[i]
  
  # Reconstruct images at minus and plus one SD
  negative_image <- center - pc_sd * loading
  positive_image <- center + pc_sd * loading
  
  draw_satellite(negative_image)
  title(paste0("PC", i, ": -1 SD"))
  
  draw_satellite(center)
  title("Average image")
  
  draw_satellite(positive_image)
  title(paste0("PC", i, ": +1 SD"))
}

par(mfrow = c(1, 1))

# Save the merged satellite and pollution data
write.csv(
  satellite_data,
  "satellite_analysis.csv",
  row.names = FALSE
)

# Save the PCA scores
write.csv(
  satellite_scores,
  "satellite_pca_scores.csv",
  row.names = FALSE
)

# Save the explained variance
write.csv(
  variance_table,
  "satellite_pca_variance.csv",
  row.names = FALSE
)

# Save correlations between PCs and pollutants
write.csv(
  pc_pollution_cor,
  "satellite_pc_correlations.csv"
)

# Save the fitted PCA result
saveRDS(
  satellite_pca,
  "satellite_pca.rds"
)

# Save the RGB image summaries
saveRDS(
  list(
    average = average_satellite,
    seasons = season_average,
    low_pm25 = average_low,
    high_pm25 = average_high
  ),
  "satellite_average_images.rds"
)

# Create a folder for the processed images
dir.create(
  "satellite_results",
  showWarnings = FALSE
)

# Save an RGB vector as a PNG image
save_satellite_image <- function(values, filename)
{
  png(
    filename,
    width = 640,
    height = 560
  )
  
  on.exit(dev.off())
  
  par(mar = c(0, 0, 0, 0))
  
  draw_satellite(values)
}

# Save the overall average image
save_satellite_image(
  average_satellite,
  "satellite_results/average.png"
)

# Save seasonal average images
for (i in 1:4)
{
  save_satellite_image(
    season_average[i, ],
    paste0(
      "satellite_results/",
      tolower(season_names[i]),
      ".png"
    )
  )
}

# Save high and low PM2.5 average images
save_satellite_image(
  average_low,
  "satellite_results/low_pm25.png"
)

save_satellite_image(
  average_high,
  "satellite_results/high_pm25.png"
)

# Save image changes along each principal component
for (i in 1:20)
{
  center <- satellite_pca$center
  loading <- satellite_pca$rotation[, i]
  pc_sd <- satellite_pca$sdev[i]
  
  save_satellite_image(
    center - pc_sd * loading,
    paste0(
      "satellite_results/pc",
      i,
      "_negative.png"
    )
  )
  
  save_satellite_image(
    center + pc_sd * loading,
    paste0(
      "satellite_results/pc",
      i,
      "_positive.png"
    )
  )
}

# Check the saved analysis files
result_files <- c(
  "satellite_analysis.csv",
  "satellite_pca_scores.csv",
  "satellite_pca_variance.csv",
  "satellite_pc_correlations.csv",
  "satellite_pca.rds",
  "satellite_average_images.rds"
)

file.exists(result_files)

# Check the file sizes in MB
file.info(result_files)$size / 1024^2

# Check the saved PNG images
list.files("satellite_results")

length(list.files(
  "satellite_results",
  pattern = "\\.png$"
))

# Check the pixel values before clipping
pc1_negative <- satellite_pca$center -
  2 * satellite_pca$sdev[1] *
  satellite_pca$rotation[, 1]

range(pc1_negative)

mean(pc1_negative > 1)
mean(pc1_negative < 0)

# Check pixel values at minus one SD
pc1_negative <- satellite_pca$center -
  satellite_pca$sdev[1] *
  satellite_pca$rotation[, 1]

range(pc1_negative)

mean(pc1_negative > 1)
mean(pc1_negative < 0)

# Check clipping for all principal components
clipping_result <- data.frame(
  PC = paste0("PC", 1:20),
  Negative = NA_real_,
  Positive = NA_real_
)

for (i in 1:20)
{
  center <- satellite_pca$center
  change <- satellite_pca$sdev[i] *
    satellite_pca$rotation[, i]
  
  negative <- center - change
  positive <- center + change
  
  clipping_result$Negative[i] <- mean(
    negative < 0 | negative > 1
  )
  
  clipping_result$Positive[i] <- mean(
    positive < 0 | positive > 1
  )
}

print(clipping_result)

# Update the analysis using the final pollution dataset
air <- read.csv(
  "seoul_pollution_wide.csv",
  fileEncoding = "UTF-8"
)

satellite_data <- read.csv("satellite_analysis.csv")
satellite_data$date <- as.Date(satellite_data$date)

satellite_scores <- read.csv("satellite_pca_scores.csv")
satellite_scores$date <- as.Date(satellite_scores$date)

pollutants <- c(
  "pm25", "pm10", "no2",
  "o3", "co", "so2"
)

# Update the daily pollution values
for (p in pollutants)
{
  columns <- names(air)[
    startsWith(names(air), paste0(p, "_"))
  ]
  
  dates <- as.Date(
    sub(paste0(p, "_"), "", columns),
    "%Y%m%d"
  )
  
  values <- colMeans(air[, columns, drop = FALSE])
  
  stopifnot(
    length(dates) == 2192,
    !anyDuplicated(dates),
    !anyNA(values)
  )
  
  satellite_data[[p]] <- values[
    match(satellite_data$date, dates)
  ]
  
  satellite_scores[[p]] <- values[
    match(satellite_scores$date, dates)
  ]
}

# Check the updated datasets
dim(satellite_data)
dim(satellite_scores)

colSums(is.na(satellite_data))
colSums(is.na(satellite_scores))

# Define the image features
image_features <- c(
  "mean_brightness",
  "contrast",
  "mean_red",
  "mean_green",
  "mean_blue",
  "bright_ratio"
)

feature_names <- c(
  "Mean brightness",
  "Contrast",
  "Mean red",
  "Mean green",
  "Mean blue",
  "Bright pixel ratio"
)

# Update the feature-pollutant correlations
satellite_cor <- cor(
  satellite_data[, image_features],
  satellite_data[, pollutants]
)

rownames(satellite_cor) <- feature_names

colnames(satellite_cor) <- c(
  "PM2.5", "PM10", "NO2",
  "O3", "CO", "SO2"
)

# Update the PC-pollutant correlations
pc_pollution_cor <- cor(
  satellite_scores[, paste0("PC", 1:20)],
  satellite_scores[, pollutants]
)

round(satellite_cor, 3)
round(pc_pollution_cor, 3)

# Update correlations before and after seasonal adjustment
period <- format(satellite_data$date, "%Y-%m")

correlation_result <- data.frame(
  Feature = feature_names,
  Raw = NA_real_,
  Adjusted = NA_real_
)

y <- satellite_data$pm25
y_adjusted <- y - ave(y, period)

for (i in 1:length(image_features))
{
  x <- satellite_data[[image_features[i]]]
  x_adjusted <- x - ave(x, period)
  
  correlation_result$Raw[i] <- cor(x, y)
  
  correlation_result$Adjusted[i] <- cor(
    x_adjusted,
    y_adjusted
  )
}

print(correlation_result)

# Load the saved RGB matrix
satellite_mX <- readRDS("satellite_rgb.rds")

# Match the image rows with the updated pollution data
row_index <- match(
  rownames(satellite_mX),
  as.character(satellite_data$date)
)

stopifnot(!anyNA(row_index))

rgb_metadata <- satellite_data[row_index, ]

# Update high and low PM2.5 groups
low_threshold <- quantile(rgb_metadata$pm25, 0.1)
high_threshold <- quantile(rgb_metadata$pm25, 0.9)

low_group <- rgb_metadata$pm25 <= low_threshold
high_group <- rgb_metadata$pm25 >= high_threshold

average_low <- colMeans(
  satellite_mX[low_group, , drop = FALSE]
)

average_high <- colMeans(
  satellite_mX[high_group, , drop = FALSE]
)

low_threshold
high_threshold

sum(low_group)
sum(high_group)

# Update the average images by PM2.5 level
save_satellite_image(
  average_low,
  "satellite_results/low_pm25.png"
)

save_satellite_image(
  average_high,
  "satellite_results/high_pm25.png"
)

# Update the saved image summaries
image_summaries <- readRDS(
  "satellite_average_images.rds"
)

image_summaries$low_pm25 <- average_low
image_summaries$high_pm25 <- average_high

saveRDS(
  image_summaries,
  "satellite_average_images.rds"
)

# Save the updated analysis results
write.csv(
  satellite_data,
  "satellite_analysis.csv",
  row.names = FALSE
)

write.csv(
  satellite_scores,
  "satellite_pca_scores.csv",
  row.names = FALSE
)

write.csv(
  pc_pollution_cor,
  "satellite_pc_correlations.csv"
)

# Check the updated analysis files
stopifnot(
  nrow(satellite_data) == 2192,
  nrow(satellite_scores) == 2192,
  !anyNA(satellite_data),
  !anyNA(satellite_scores),
  !anyDuplicated(satellite_data$date),
  !anyDuplicated(satellite_scores$date),
  setequal(satellite_data$date, satellite_scores$date)
)

dim(satellite_data)
dim(satellite_scores)

print(correlation_result)

round(satellite_cor, 3)
round(pc_pollution_cor, 3)
