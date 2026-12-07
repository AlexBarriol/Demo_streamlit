library(magick)

satellite <- read.csv("seoul_satellite.csv")

satellite$date <- as.Date(satellite$date)

satellite <- satellite[
  satellite$date >= as.Date("2020-01-01") &
    satellite$date <= as.Date("2025-12-31"),
]

dim(satellite)
range(satellite$date)
colSums(is.na(satellite))
sum(duplicated(satellite$date))
sum(file.exists(satellite$file))
sum(!file.exists(satellite$file))
table(satellite$width, satellite$height)

img <- image_read(satellite$file[1])

image_info(img)

plot(img)

extract_features <- function(path)
{
  img <- image_read(path)
  
  img <- image_convert(img, colorspace = "sRGB")
  
  pixels <- image_data(img, channels = "rgb")
  
  red <- as.integer(pixels[1, , ]) / 255
  green <- as.integer(pixels[2, , ]) / 255
  blue <- as.integer(pixels[3, , ]) / 255
  
  brightness <- 0.299 * red +
    0.587 * green +
    0.114 * blue
  
  data.frame(
    mean_brightness = mean(brightness),
    contrast = sd(brightness),
    mean_red = mean(red),
    mean_green = mean(green),
    mean_blue = mean(blue),
    bright_ratio = mean(brightness > 0.8)
  )
}

test <- extract_features(satellite$file[1])

print(test)

# image preprocessing 
img <- image_read(satellite$file[1])

image_info(img)

plot(img)

# Inspect the original satellite image
img <- image_read(satellite$file[1])

image_info(img)
plot(img)

# Resize the image while keeping the aspect ratio
img_small <- image_resize(img, "64x56!")

image_info(img_small)
plot(img_small)

# Extract RGB pixel data
pixels <- image_data(img_small, channels = "rgb")

dim(pixels) # 3 channels x 64 width x 56 height

# Normalize RGB pixel values to the range 0-1
red <- as.integer(pixels[1, , ]) / 255
green <- as.integer(pixels[2, , ]) / 255
blue <- as.integer(pixels[3, , ]) / 255

# Combine the three color channels into one vector
rgb_vector <- c(red, green, blue)

length(rgb_vector) # 10752 features
range(rgb_vector)

# Convert a satellite image into a high-dimensional RGB vector
get_satellite_rgb <- function(path)
{
  img <- image_read(path)
  img <- image_convert(img, colorspace = "sRGB")
  img <- image_resize(img, "64x56!")
  
  pixels <- image_data(img, channels = "rgb")
  
  red <- as.integer(pixels[1, , ]) / 255
  green <- as.integer(pixels[2, , ]) / 255
  blue <- as.integer(pixels[3, , ]) / 255
  
  result <- c(red, green, blue)
  
  return(result)
}

# Test the RGB conversion function
test_rgb <- get_satellite_rgb(satellite$file[1])

length(test_rgb)
range(test_rgb)
identical(test_rgb, rgb_vector)

# Create a matrix for all satellite RGB vectors
n_satellite <- nrow(satellite)
n_features <- 64 * 56 * 3

satellite_mX <- matrix(
  NA_real_,
  nrow = n_satellite,
  ncol = n_features
)

# Create a list for image summary features
feature_list <- vector("list", n_satellite)

# Process all satellite images
for (i in 1:n_satellite)
{
  satellite_mX[i, ] <- get_satellite_rgb(satellite$file[i])
  
  feature_list[[i]] <- extract_features(satellite$file[i])
  
  # Show progress every 100 images
  if (i %% 100 == 0)
  {
    cat("Processed", i, "of", n_satellite, "images\n")
  }
}

# Combine the image summary features
satellite_features <- do.call(rbind, feature_list)

satellite_features <- cbind(
  satellite[, c("date", "file")],
  satellite_features
)

# Use dates as row names of the RGB matrix
rownames(satellite_mX) <- as.character(satellite$date)

# Check the high-dimensional RGB matrix
dim(satellite_mX)
sum(is.na(satellite_mX))
range(satellite_mX)
sum(!is.finite(satellite_mX))

# Check the image summary features
dim(satellite_features)
head(satellite_features)
colSums(is.na(satellite_features))

# Check whether the dates match
identical(
  rownames(satellite_mX),
  as.character(satellite_features$date)
)

# Check memory usage
format(object.size(satellite_mX), units = "MB")

# Save the image summary features
write.csv(
  satellite_features,
  "satellite_features.csv",
  row.names = FALSE
)

# Save the high-dimensional RGB matrix
saveRDS(
  satellite_mX,
  "satellite_rgb.rds"
)

# Check the saved files
file.exists("satellite_features.csv")
file.exists("satellite_rgb.rds")

# Check file sizes in MB
file.info(
  c("satellite_features.csv", "satellite_rgb.rds")
)$size / 1024^2

# Check the final date range and yearly counts
range(satellite_features$date)
table(format(satellite_features$date, "%Y"))

# Check the date range of the RGB matrix
range(as.Date(rownames(satellite_mX)))

# Compare image brightness and PC1 scores across years
par(
  mfrow = c(1, 2),
  mar = c(4, 4, 3, 1)
)

boxplot(
  mean_brightness ~ year,
  data = satellite_scores,
  col = "steelblue",
  xlab = "Year",
  ylab = "Mean brightness",
  main = "Image brightness by year"
)

boxplot(
  PC1 ~ year,
  data = satellite_scores,
  col = "steelblue",
  xlab = "Year",
  ylab = "PC1 score",
  main = "PC1 scores by year"
)

par(mfrow = c(1, 1))

# Calculate yearly averages of image features and PC1
yearly_satellite <- aggregate(
  cbind(
    mean_brightness,
    contrast,
    bright_ratio,
    PC1
  ) ~ year,
  data = satellite_scores,
  FUN = mean
)

print(yearly_satellite)

# Check the relationship between PC1 and image brightness
cor(
  satellite_scores$PC1,
  satellite_scores$mean_brightness
)

cor(
  satellite_scores$PC1,
  satellite_scores$bright_ratio
)

# Compare PC1 scores with image brightness
par(
  mfrow = c(1, 1),
  mar = c(5, 5, 3, 2)
)

plot(
  satellite_scores$PC1,
  satellite_scores$mean_brightness,
  pch = 16,
  cex = 0.6,
  col = adjustcolor("steelblue", 0.3),
  xlab = "PC1 score",
  ylab = "Mean brightness",
  main = "PC1 and image brightness"
)

abline(
  lm(mean_brightness ~ PC1, data = satellite_scores),
  col = "orange",
  lwd = 2
)