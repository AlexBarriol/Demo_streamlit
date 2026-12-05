# In order to be able to open the images
# install.packages("magick")

# Project 2 template: the tabs and the inputs only. Everything else, and the look of the app, is yours.
library(shiny)

# Example: read one photo as 4,096 numbers (64 x 64 grayscale, row by row, 0 = black to 255 = white)
library(magick)
# img <- image_read("shoes/0001.png")
# x <- as.numeric(t(matrix(as.integer(image_data(img, channels = "gray")), 64, 64)))\

# beginning of our code for tab1
get_photo_number <- function(path)
{
  img <- image_read(path)

  img <- image_convert(img, colorspace = "gray")
  img <- image_resize(img, "64x64")
  img <- image_extent(img, "64x64", color = "white") #in case the photo is not a squere

  result <- as.numeric(as.integer(image_data(img, channels = "gray")))
  result
}

csv <- read.csv("shoes_meta.csv")
labels <- read.csv("selfcheck/labels.csv")
number <- formatC(csv$id, width = 4, flag = 0)
files <- paste0("shoes/", number, ".png")

mX <- matrix(0, nrow = 2000, ncol = 4096)
for (i in 1:2000)
{
  mX[i, ] <- get_photo_number(files[i]) #[i, ] return all the row of i, so 4096 number
}

pca <- prcomp(mX, center = TRUE, scale. = FALSE)

draw <- function(photo)
{
  photo <- pmin(pmax(photo, 0), 255)
  result <- matrix(photo, 64, 64) #picture 64*64
  plot(as.raster(result / 255))
}

draw_color <- function(values, name = "")
{
  lim <- max(abs(values))
  
  colors <- colorRampPalette(
    c("#2166ac", "white", "#b2182b")
  )(101)
  
  result <- matrix(
    colors[round(50 * values / lim) + 51],
    64,
    64
  )
  
  par(
    mar = c(0.5, 0.5, 2.5, 0.5),
    cex.main = 1.5
  )
  
  plot(as.raster(result))
  title(name)
}

shoe_search <- function(photo, K, id_excluded)
{
  scores_photo <- as.numeric((photo - pca$center) %*% pca$rotation[, 1:K])

  distance <- numeric(2000)
  for (i in 1:2000)
  {
    if (i == id_excluded)
    {
      distance[i] <- Inf
    }
    else
    {
      shoes_score <- pca$x[i, 1:K]
      difference <- shoes_score - scores_photo
      distance[i] <-sqrt(sum(difference^2))
    }
  }


  top5 <- order(distance)[1:5]

  top5_better <- data.frame(id = csv$id[top5],
    category = csv$category[top5],
    distance = round(distance[top5], 1))

  final <- table(top5_better$category)
  final_prediction <- names(which.max(final))

  result <- list(scores = scores_photo,
    top5 = top5,
    table = top5_better,
    prediction = final_prediction)
  return(result)
}

#end of the code pfor tab1

# beginning of our code for tab3 (Our Shoes)
# our photos are in the folder our_shoes/, named Name_Category_N.jpg (ex: yunseo_Sandals_2.jpeg)
get_our_photo_number <- function(path, mirror)
{
  img <- image_read(path)
  
  img <- image_resize(img, "64x64")
  
  img <- image_convert(img, colorspace = "gray")
  img <- image_level(img, white_point = 75) # the grey floor becomes white, like the catalogue background
  
  if (mirror == TRUE)
  {
    img <- image_flop(img) # left <-> right, so the toe points to the left like the catalogue
  }
  
  img <- image_extent(img, "64x64", color = "white")
  
  result <- as.numeric(as.integer(image_data(img, channels = "gray")))
  result
}

our_files <- list.files("our_shoes")
n_our <- length(our_files)
our_name <- character(n_our)
our_category <- character(n_our)
our_mX <- matrix(0, nrow = n_our, ncol = 4096)
our_mX_mirror <- matrix(0, nrow = n_our, ncol = 4096)
for (i in 1:n_our)
{
  parts <- strsplit(our_files[i], "_")[[1]] # "yunseo_Sandals_2.jpeg" -> "yunseo" "Sandals" "2.jpeg"
  our_name[i] <- parts[1]
  our_category[i] <- parts[2]
  path <- paste0("our_shoes/", our_files[i])
  our_mX[i, ] <- get_our_photo_number(path, FALSE)
  our_mX_mirror[i, ] <- get_our_photo_number(path, TRUE)
  
  gc()
}
# end of the code for tab3

# beginning of our code for tab4 (Data 1)
bike <- read.csv("bike_summary_2020_2025.csv")
bike$date <- as.Date(bike$date) # "2025-01-01" becomes a real date (for the compare dates part)
bike$month_name <- month.abb[bike$month] # 1 -> "Jan", 2 -> "Feb", ...
bike$commute <- bike$hour %in% c(7, 8, 9, 17, 18, 19) &
  !(bike$weekday %in% c("Saturday", "Sunday")) # TRUE for a commute hour on a weekday (Mon-Fri)
week_days <- c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday")
# readable names for the graph title (measure_names["daily"] gives "Average daily rentals")
measure_names <- c(daily = "Average daily rentals", duration = "Average duration (min)",
  distance = "Average distance (km)", commute = "Commute-hour share (%)")

# keep only the rows chosen with the filters
bike_filter <- function(years, months, days, hours)
{
  keep <- bike$year >= years[1] & bike$year <= years[2] &
  bike$month_name %in% months &
  bike$weekday %in% days &
  bike$hour >= hours[1] & bike$hour <= hours[2]
  data <- bike[keep, ]
  return(data)
}

# the numbers for a group of rows
bike_summary <- function(data)
{
  days <- length(unique(data$date))
  rentals <- sum(data$rental_count)
  daily <- rentals / days
  duration <- sum(data$total_duration) / rentals # minutes per ride
  distance <- sum(data$total_distance) / rentals / 1000 # km per ride
  commute <- 100 * sum(data$rental_count[data$commute]) / rentals

  result <- data.frame(days = days, rentals = rentals, daily = round(daily),
    duration = round(duration, 1), distance = round(distance, 2),
    commute = round(commute, 1))
  return(result)
}

# one line of bike_summary for each year (or month, weekday, hour)
bike_by_group <- function(data, group)
{
  values <- data[[group]] # data[["year"]] is the same as data$year
  if (group == "weekday")
  {
    groups <- week_days[week_days %in% values] # Monday to Sunday, not alphabetical
  }
  else
  {
    groups <- sort(unique(values))
  }

  result <- data.frame()
  for (i in 1:length(groups))
  {
    part <- data[values == groups[i], ]
    line <- bike_summary(part)
    line$group <- groups[i]
    if (group == "month")
    {
      line$group <- month.abb[groups[i]]
    }
    result <- rbind(result, line)
  }
  return(result)
}

# total of rentals for each value (ex: column = "hour", values = 0:23 -> 24 totals)
sum_by <- function(data, column, values)
{
  total <- numeric(length(values))
  for (i in 1:length(values))
  {
    total[i] <- sum(data$rental_count[data[[column]] == values[i]])
  }
  return(total)
}

# end of the code for tab4

# beginning of our code for tab5 (Data 2)
air <- read.csv("seoul_pollution_wide.csv", fileEncoding = "UTF-8") # one line per station
stations <- read.csv("stations.csv", fileEncoding = "UTF-8") # Korean name -> English name
air$name <- stations$name[match(air$station, stations$station)] # English name of each station
air$road <- grepl("-ro$|-daero$", air$name) # TRUE for a station next to a big road (ex: "Sinchon-ro")
years <- 2020:2025
# name shown in the menu = name used in the columns
pollutants <- c("PM2.5 (µg/m³)" = "pm25", "PM10 (µg/m³)" = "pm10", "NO2 (ppm)" = "no2",
  "O3 (ppm)" = "o3", "CO (ppm)" = "co", "SO2 (ppm)" = "so2")

# the columns of one pollutant (ex: "pm25" -> "pm25_20200101", ..., "pm25_20251231")
air_columns <- function(pollutant)
{
  columns <- names(air)[startsWith(names(air), paste0(pollutant, "_"))]
  return(columns)
}

# one value per day for all of Seoul = mean of the 49 stations
air_daily <- function(pollutant)
{
  columns <- air_columns(pollutant)
  values <- colMeans(air[, columns]) # mean of each column (= each day)
  dates <- as.Date(sub(paste0(pollutant, "_"), "", columns), "%Y%m%d") # "pm25_20200101" -> 2020-01-01
  result <- data.frame(date = dates, value = values)
  result$year <- as.numeric(format(dates, "%Y")) # 2020, ..., 2025
  result$month <- as.numeric(format(dates, "%m")) # 1 = January, ..., 12 = December
  result$day <- as.numeric(format(dates, "%u")) # 1 = Monday, ..., 7 = Sunday
  return(result)
}

# mean of the values for each group (ex: column = "month", groups = 1:12 -> 12 means), like sum_by for the bikes
mean_by <- function(data, column, groups)
{
  result <- numeric(length(groups))
  for (i in 1:length(groups))
  {
    result[i] <- mean(data$value[data[[column]] == groups[i]])
  }
  return(result)
}

# name shown to the user (ex: "pm25" -> "PM2.5 (µg/m³)")
pollutant_name <- function(pollutant)
{
  return(names(pollutants)[pollutants == pollutant])
}

# end of the code for tab5

# beginning of our code for tab4, part 2: bikes and air pollution (it uses air_daily from tab5, so it comes after)
daily_rentals <- aggregate(rental_count ~ date, data = bike, FUN = sum) # total rentals of each day
bike_air <- merge(daily_rentals, air_daily("pm25"), by = "date") # one line per day: bikes and PM2.5 together
names(bike_air)[names(bike_air) == "value"] <- "pm25" # clearer name for the PM2.5 column
bike_air$period <- format(bike_air$date, "%Y-%m") # ex: "2024-01" = January 2024 (same month of the same year)
Sys.setlocale("LC_TIME", "C") # month names in English on the date axis ("Jan", not "janv.")
# end of the code for tab4, part 2

ui <- navbarPage("TinyData",

  # ---------------- Tab 1 : Shoe Search ----------------
  tabPanel("Shoe Search",
    h2("Shoe Search"),
    sidebarLayout(
      sidebarPanel(width = 3,
        radioButtons("src", "Photo", c("Catalogue", "Self-check", "Upload"), inline = TRUE),
        # only show the input that matches the choice above
        conditionalPanel("input.src == 'Catalogue'",
          numericInput("cat_id", "Catalogue id", 1, 1, 2000)),
        conditionalPanel("input.src == 'Self-check'",
          selectInput("sc_file", "Self-check photo", sprintf("selfcheck_%02d.png", 1:4))),
        conditionalPanel("input.src == 'Upload'",
          fileInput("photo", "Upload", accept = c(".jpg", ".jpeg", ".png"))),
        sliderInput("K", "Number of PCs (K)", 1, 100, 20)
      ),
      mainPanel(
        width = 9,
        
        h3("Best Match"),
        plotOutput(
          "four_photos",
          height = "300px"
        ),
        
        hr(),
        
        h3("Top 5"),
        plotOutput(
          "top5_photos",
          height = "220px"
        ),
        tableOutput("top5"),
        
        hr(),
        
        h3("Prediction"),
        h4(textOutput("prediction")),
        
        tags$div(
          style = "height: 50px;"
        )
      )
    )
  ),

  # ---------------- Tab 2 : Explain PCA ----------------
  tabPanel(
    "Explain PCA",
    
    tags$div(id = "pca-top"),
    
    h2("Explain PCA"),
    
    p(
      "This tab shows how PCA represents the selected shoe and compares it with the catalogue."
    ),
    
    sliderInput(
      "K_tab2",
      "Number of PCs (K)",
      1, 100, 20
    ),
    
    tags$div(
      style = "margin-top: 10px; margin-bottom: 25px;",
      
      tags$a(
        "Step 1",
        href = "#step1",
        class = "btn btn-default",
        style = "margin-right: 8px;"
      ),
      
      tags$a(
        "Step 2",
        href = "#step2",
        class = "btn btn-default",
        style = "margin-right: 8px;"
      ),
      
      tags$a(
        "Step 3",
        href = "#step3",
        class = "btn btn-default",
        style = "margin-right: 8px;"
      ),
      
      tags$a(
        "Step 4",
        href = "#step4",
        class = "btn btn-default",
        style = "margin-right: 8px;"
      ),
      
      tags$a(
        "Step 5",
        href = "#step5",
        class = "btn btn-default",
        style = "margin-right: 8px;"
      ),
      
      tags$a(
        "Step 6",
        href = "#step6",
        class = "btn btn-default",
        style = "margin-right: 8px;"
      ),
      
      tags$a(
        "More",
        href = "#more",
        class = "btn btn-default",
      )
    ),
    
    fluidRow(
      column(6,
             tags$div(id = "step1"),
        h4("Step 1. Average shoe"), p("x̄: the average image of all 2,000 catalogue shoes."),
        plotOutput("step_1", height = "260px")),
      column(6,
             tags$div(id = "step2"),
        h4("Step 2. Photo − average"), p("x − x̄: the difference between the selected photo and the average shoe. Blue areas are darker than average, and red areas are brighter."),
        plotOutput("step_2", height = "260px"))
    ),
    hr(),
    tags$div(id = "step3"),
    h4("Step 3. Score map"), p("Catalogue shoes are positioned by their PC1 and PC2 scores, with the selected photo highlighted."),
    plotOutput("step_3", height = "450px"), # left: full map, right: zoom on the 30 nearest points
    hr(),
    tags$div(id = "step4"),
    h4("Step 4. Eigenshoes"),
    p("PC1 to PC10 as pictures: the loadings of each PC drawn as a 64 × 64 image (red = positive, blue = negative), with the share of variance it explains."),
    plotOutput("step_4", height = "350px"),
    hr(),
    tags$div(id = "step5"),
    h4("Step 5. Scores"), p("The selected shoe and its best match are compared using their first K PCA scores."),
    plotOutput("step_5", height = "300px"),
    div(style = "overflow-x: auto;", tableOutput("step_5_table")), # scroll if K is big
    hr(),
    tags$div(id = "step6"),
    h4("Step 6. Rebuild"), p("The selected shoe is reconstructed with different numbers of principal components."),
    plotOutput("step_6", height = "220px"),
    hr(),
    tags$div(id = "more"),
    h4("More"),
    p("The scree plot shows how much variance is explained by each principal component."),
    plotOutput("more", height = "350px"),
    
    tags$a(
      "Go to top",
      href = "#pca-top",
      style = "
    color: #337ab7;
    font-weight: 600;
    display: inline-block;
    margin-top: 20px;
    margin-bottom: 30px;
  "
    )
  ),

  # ---------------- Tab 3 : Our Shoes ----------------
  tabPanel(
    "Our Shoes",
    tags$div(id = "our-top"),
    h2("Our Shoes"),
    p("Can our app recognize real shoes it has never seen? Each member photographed 3 of their own shoes."),
    h4("All our shoes (as the app sees them: grayscale, 64 × 64)"),
    plotOutput("our_gallery", height = "450px"),
    hr(),
    sidebarLayout(
      sidebarPanel(
        width = 3,
        
        selectInput(
          "our_pick",
          "Choose a shoe",
          our_files
        ),
        
        checkboxInput(
          "our_mirror",
          "Mirror the photos (toe to the left, like the catalogue)",
          FALSE
        ),
        
        sliderInput(
          "our_K",
          "Number of PCs (K)",
          1, 100, 20
        )
      ),
      
      mainPanel(
        width = 9,
        
        h3("Best Match"),
        
        fluidRow(
          column(
            3,
            h4("Our photo"),
            plotOutput(
              "our_photo",
              height = "200px"
            )
          ),
          
          column(
            3,
            h4("Best match"),
            plotOutput(
              "our_best",
              height = "200px"
            )
          )
        ),
        
        hr(),
        
        h3("Top 5"),
        
        plotOutput(
          "our_top5_photos",
          height = "180px"
        ),
        
        tableOutput("our_top5"),
        
        hr(),
        
        h3("Prediction"),
        
        h4(
          textOutput("our_prediction")
        ),
        
        tags$div(
          style = "height: 50px;"
        )
      )
    ),
    
    hr(),
    
    h3("How many of our shoes did the app get right?"),
    h4(textOutput("our_score")),
    tableOutput("our_all"),
    
    tags$a(
      "Go to top",
      href = "#our-top",
      style = "
    color: #337ab7;
    font-weight: 600;
    display: inline-block;
    margin-top: 20px;
    margin-bottom: 30px;
  "
    )
  ),

  # ---------------- Tab 4 : Data 1 ----------------
  tabPanel("Data 1",
    h2("Data 1"),
    h3("How do people use Ddareungyi, and do they ride less on polluted days ?"),
    p("Data: Seoul public bike (Ddareungyi) rentals, 2020-2025, one line per hour for all of Seoul",
      "(2,192 days, 52,586 lines). One rental = one bike taken by a user.",
      "For each hour we have the number of rentals, the total duration (minutes) and the total distance (metres, shown in km).",
      "22 hours are missing (most of them on 26-27 Aug 2020), so these days have slightly fewer rentals."),
    tabsetPanel( # 4 sub-tabs inside Data 1

      tabPanel("Explore",
        sidebarLayout(
          sidebarPanel(width = 3,
            sliderInput("d1_year", "Years", 2020, 2025, c(2020, 2025), step = 1, sep = ""),
            checkboxGroupInput(
              "d1_month",
              "Months",
              month.abb,
              month.abb,
              inline = TRUE
            ),
      
            fluidRow(
              column(
                6,
                actionButton(
                  "month_all",
                  "Select all",
                  width = "100%"
                )
              ),
              column(
                6,
                actionButton(
                  "month_none",
                  "Clear all",
                  width = "100%"
                )
              )
            ),
      
            br(),
      
            checkboxGroupInput(
              "d1_day",
              "Weekdays",
              week_days,
              week_days,
              inline = TRUE
            ),
      
            fluidRow(
              column(
                6,
                actionButton(
                  "day_all",
                  "Select all",
                  width = "100%"
                )
              ),
              column(
                6,
                actionButton(
                  "day_none",
                  "Clear all",
                  width = "100%"
                )
              )
            ),
            sliderInput("d1_hour", "Hours", 0, 23, c(0, 23), step = 1),
            radioButtons("d1_group",
              "Group by",
              c("Year" = "year", "Month" = "month", "Weekday" = "weekday", "Hour" = "hour")),
            radioButtons("d1_measure", "Show in graph", c("Average daily rentals" = "daily",
                "Average duration (min)" = "duration",
                "Average distance (km)" = "distance",
                "Commute-hour share (%)" = "commute")),
            helpText("Commute hours: 07-09h and 17-19h, Monday to Friday only.",
              "Share = commute rides / all rides of the selection.")
          ),
          mainPanel(width = 9,
            h4("Result for the selection"),
            tableOutput("d1_total"),
            plotOutput("d1_plot", height = "320px"),
            tableOutput("d1_table")
          )
        )
      ),

      tabPanel("Weekday vs weekend",
        sidebarLayout(
          sidebarPanel(width = 3, # filters only for the weekday / weekend graph
            sliderInput("d1w_year", "Years", 2020, 2025, c(2020, 2025), step = 1, sep = ""),
            checkboxGroupInput("d1w_month", "Months", month.abb, month.abb, inline = TRUE)
          ),
          mainPanel(width = 9,
            h3("Weekday or weekend ?"),
            p("Average rentals at each hour, on a weekday and on a weekend day. It uses the years and months chosen on the left."),
            plotOutput("weekend_plot", height = "350px"),
            hr(),
            h3("Compare two dates"),
            p("Rentals hour by hour for two days you choose (for example a weekday and a holiday)."),
            fluidRow(
              column(6,
                dateInput("compare_date1", "Date 1", value = "2025-01-01", min = "2020-01-01", max = "2025-12-31")),
              column(6,
                dateInput("compare_date2", "Date 2", value = "2025-01-02", min = "2020-01-01", max = "2025-12-31"))
            ),
            plotOutput("compare_dates_plot", height = "350px")
          )
        )
      ),

      tabPanel("Pollution",
        h3("Do people ride less on polluted days ?"),
        p("Bike use depends strongly on the season (about 44,500 rentals a day in January, 135,000 in June), and air pollution too.",
          "Here we put together the rentals of each day and the PM2.5 of the same day (mean of the 49 stations, from Data 2)."),
        plotOutput("bike_air_month_plot", height = "450px"),
        p("Mean of each month over 2020-2025. At first sight, the curves go in opposite directions: more PM2.5, fewer bikes.",
          "But look at July and August: the air is clean, yet bike use drops (probably the heat and the rainy season).",
          "And in March, the most polluted month, bike use is already rising.",
          "Bikes seem to follow the season, not the pollution. The linear regression below checks it.",
          "(With two axes, how close the curves look depends on the scales, so we only read the directions.)"),
        h4("Linear regression: rentals explained by PM2.5"),
        p("Each point is one day. The orange line is the linear regression, the straight line closest to all the points:",
          "its slope says how many rentals we gain or lose when PM2.5 goes up by 1 µg/m³.",
          "With \"Control for season\", each day is compared to the mean of its own month (same month, same year),",
          "so the season cannot create the link."),
        checkboxInput("d1_season", "Control for season", FALSE),
        plotOutput("bike_air_plot", height = "450px"),
        p("Without control, the slope is negative (-445): more pollution, fewer bikes. With the season controlled, it becomes positive (+562),",
          "and it is positive every year from 2020 to 2025. So the season is a confounder: it changes both the pollution and the bike use.",
          "We cannot say that pollution reduces bike use. Rain could explain the rest (it cleans the air and stops cyclists),",
          "but we have no weather data to check it."),
      ),

      tabPanel("Conclusion",
        h4("Conclusion"),
        p("On weekdays, rentals peak at 8h (about 8,900) and 18h (about 11,600):",
          "44 % of weekday rides start in commute hours. On weekends there is no peak, use grows slowly until 17h,",
          "and rides are longer (27 min and 2.9 km, against 21 min and 2.4 km on weekdays).",
          "So Ddareungyi is mainly a commute tool on weekdays and a leisure ride on weekends."),
        p("Rentals almost doubled until 2023 (23.7 M to 44.9 M) and rides became shorter (about 31 to 21 minutes),",
          "then rentals dropped in 2025 (37.4 M).",
          "But the weekday commute-hour share kept growing every year (29 % in 2020 to 35 % in 2025):",
          "the drop is smaller for commute trips than for the other rides."),
        p("Air pollution does not explain bike use: fewer bikes on polluted days is mostly a season effect.",
          "At the same season, more polluted days even have slightly more rentals (+562 per µg/m³ of PM2.5)."),
        h4("Limits"),
        p("We only have totals for all of Seoul, hour by hour: no stations, no users and no reason for each trip.",
          "Commute hours are an approximation (a ride at 18h on a Tuesday can be a leisure ride).",
          "2020 and 2021 were affected by COVID-19, and our data cannot explain the drop in 2025.",
          "We have no weather data (rain, temperature), so other confounders remain: a regression shows a link, not a cause."),
      )
    )
  ),

  # ---------------- Tab 5 : Data 2 ----------------
  tabPanel("Data 2",
    h2("Data 2"),
    h3("When and where is the air the most polluted in Seoul ?"),
    p("Data: Seoul daily air pollution, 2020-2025, 49 measuring stations and 6 pollutants.",
      "About 1 % of the values were missing: we filled them with the usual level of the station",
      "plus the gap of the whole city that day."),
    p("We focus mainly on PM2.5 (fine particles smaller than 2.5 micrometres), the most dangerous pollutant here:",
      "the particles are so small that they go deep into the lungs, and the finest ones can even pass into the blood."),
    sidebarLayout(
      sidebarPanel(width = 3,
        selectInput("d2_pollutant", "Pollutant", pollutants)
      ),
      mainPanel(width = 9,
        tabsetPanel( # 4 sub-tabs inside Data 2

          tabPanel("Overview",
            h4("First look at the data"),
            p("The value of each station on 1 January of each year (first 10 stations out of 49)."),
            tableOutput("d2_preview"),
            h4("Most and least polluted days"),
            p("For each day, we take the mean of the 49 stations, then we keep the highest and the lowest day."),
            tableOutput("d2_extremes")
          ),

          tabPanel("Time",
            h4("Month by month"),
            p("Mean of each month: one thin line per year, and the thick black line is the mean of the 6 years.",
              "If the lines have the same shape, the season repeats every year."),
            plotOutput("d2_month_plot", height = "380px"),
            p("The worst season for PM2.5 is winter and early spring (January to March),",
              "which can be explained by heating: most homes burn gas to stay warm, and part of the electricity comes from coal power plants.",
              "In winter, the wind also brings pollution from China and Mongolia, where the air is very polluted."),
            h4("Day of the week"),
            p("Mean of each day of the week, from Monday to Sunday. The weekend is in orange."),
            plotOutput("d2_weekday_plot", height = "320px"),
            p("We can see that the PM2.5 level does not really depend on the day of the week: all the days are quite the same.",
              "So it is not really related to home-to-work trips.")
          ),

          tabPanel("Location",
            h4("Where is the air the most polluted ?"),
            p("Mean of each station over the 6 years, from the cleanest (bottom) to the most polluted (top).",
              "Stations next to a big road (\"-ro\" or \"-daero\") are in orange."),
            plotOutput("d2_station_plot", height = "800px"),
            h4("Do all neighbourhoods move together ?"),
            p("The dataset contains 49 lines, one for each of the 49 pollution stations, and 13,152 columns, one per day and per pollutant.",
              "There are 6 pollutants: PM2.5, PM10, NO2, O3, CO and SO2. The data goes from 2020 to 2025, the same years as the bike dataset.",
              "So there are many more columns than lines: the data is high-dimensional."),
            p("Correlation between two stations over the 2,192 days: 1 = they always go up and down together, 0 = no link."),
            tableOutput("d2_correlation")
          ),

          tabPanel("Conclusion",
            h4("Conclusion"),
            p("PM2.5 pollution is mostly a winter and early spring problem. It could be explained by heating,",
              "and also by the wind that comes from Mongolia and China."),
            p("Over the week, PM2.5 does not change much. On the contrary, NO2 drops by 25 % on Sundays,",
              "because it is directly related to traffic, which PM2.5 is not."),
            p("For PM2.5, all the stations go up and down together (mean correlation of 0.94): the pollution of the whole city moves as one.",
              "This is why in Data 1 we used the mean of all the stations: it represents the whole city very well."),
            p("We cannot test and prove that in winter the wind brings pollution from China and Mongolia with our data,",
              "but many articles talk about it, like ",
              tags$a("this study on the sources of PM2.5 in Seoul (Cheong et al., 2024)",
                href = "https://link.springer.com/article/10.1007/s11869-024-01584-5", target = "_blank"),
              ".")
          )
        )
      )
    )
  ),

  # ---------------- Tab 6 : AI ----------------
  tabPanel("AI",
    h2("AI"),
    h4("Ethics statement"),
    p("We understand the rules on data and AI use for this project, including following the license and privacy rules",
      "of every dataset we used, understanding all of our code, and knowing that presenting AI output as our own work may be",
      "academic misconduct. We certify that we have followed all of them. Any violation is our responsibility,",
      "and we agree to receive an F in this course if we have not."),
    p("Signed: Alex Arnaud BARRIOL, Gayeon Seo, Yunseo Yang, Khairullina Afina"),
    h4("What AI did and what we did"),
    tableOutput("ai_table"),
    h4("Reflection"),
    tableOutput("ai_reflection")
  )
)

server <- function(input, output, session) {
  # output$result <- renderText("TODO")

  input_chosen <- reactive(
    {
      if (input$src == "Catalogue")
      {
        photo <- mX[input$cat_id, ]
        id_excluded <- input$cat_id
        true_category <- csv$category[input$cat_id]
      }
      else if (input$src == "Self-check")
      {
        photo <- get_photo_number(paste0("selfcheck/", input$sc_file))
        id_excluded <- 0
        true_category <- labels$category[labels$photo == input$sc_file]
      }
      else
      {
        req(input$photo)
        photo <- get_photo_number(input$photo$datapath)
        id_excluded <- 0
        true_category <- "Unknown"
      }
      list(photo = photo, id_excluded = id_excluded, true_category = true_category)
    }
  )

  search <- reactive(
    {
      chosen <- input_chosen()
      photo <- chosen$photo
      id_excluded <- chosen$id_excluded
      result <- shoe_search(photo, input$K, id_excluded)
      result
    }
  )
  output$four_photos <- renderPlot(
    {
      chosen <- input_chosen()
      result <- search()
      best <- result$top5[1]
      scores <- result$scores
      rebuild <- pca$center + pca$rotation[, 1:input$K, drop = FALSE] %*% scores # drop = FALSE : works also for K = 1

      par(
        mfrow = c(1, 4),
        mar = c(1, 1, 4, 1)
      )
      
      draw(chosen$photo)
      title(
        "Your photo",
        cex.main = 1.6
      )
      
      draw(mX[best, ])
      title(
        paste(
          "Closest: ID",
          csv$id[best],
          "-",
          csv$category[best]
        ),
        cex.main = 1.6
      )
      
      draw(as.numeric(rebuild))
      title(
        paste("Rebuilt with K =", input$K),
        cex.main = 1.6
      )
      
      draw(pca$center)
      title(
        "Average shoe",
        cex.main = 1.6
      )
    }
  )

  output$top5 <- renderTable(
    {
      result <- search()
      result$table
    }
  )

  output$top5_photos <- renderPlot(
    {
      result <- search()
      
      par(
        mfrow = c(1, 5),
        mar = c(1, 1, 4, 1)
      )
      
      for (i in result$top5)
      {
        draw(mX[i, ])
        
        title(
          paste("ID", csv$id[i], "-", csv$category[i]),
          cex.main = 1.6
        )
      }
    }
  )


  output$prediction <- renderText(
    {
      result <- search()
      
      prediction <- result$prediction
      chosen <- input_chosen()
      answer <- chosen$true_category
      
      if (answer == "Unknown")
      {
        paste(
          "Prediction:", prediction,
          "| Answer: Unknown"
        )
      }
      else
      {
        paste(
          "Prediction:", prediction,
          "| Answer:", answer,
          "|",
          ifelse(
            prediction == answer,
            "Correct",
            "Incorrect"
          )
        )
      }
    }
  )

  #tab2 by us

  output$step_1 <- renderPlot(
    {
      draw(pca$center)
    }
  )

  output$step_2 <- renderPlot(
    {
      photo_chosen <- input_chosen()
      
      difference <- photo_chosen$photo - pca$center
      
      par(
        mfrow = c(1, 2),
        mar = c(1, 1, 4, 1)
      )
      
      # original photo
      draw(photo_chosen$photo)
      title(
        "Original photo",
        cex.main = 1.3
      )
      
      # photo - average
      max_difference <- max(abs(difference))
      
      colors <- colorRampPalette(
        c(
          "#3B6EDC",
          "white",
          "#E45756"
        )
      )(101)
      
      color_index <- round(
        (difference + max_difference) /
          (2 * max_difference) * 100
      ) + 1
      
      difference_image <- matrix(
        colors[color_index],
        64,
        64
      )
      
      plot(
        as.raster(difference_image)
      )
      
      title(
        "Photo - average",
        cex.main = 1.3
      )
    }
  )

  output$step_3 <- renderPlot(
    {
      pc1 <- pca$x[, 1]
      pc2 <- pca$x[, 2]
      
      category_colors <- c(
        "Boots"    = "#F4A3A8",  # pastel pink
        "Sandals"  = "#A8C66C",  # pastel green
        "Shoes"    = "#74C9D4",  # pastel cyan
        "Slippers" = "#C9A0F5"   # pastel purple
      )
      
      point_colors <- category_colors[csv$category]
      
      photo_chosen <- input_chosen()
      
      result <- photo_chosen$photo - pca$center
      pc1_photo_chosen <- sum(result * pca$rotation[, 1])
      pc2_photo_chosen <- sum(result * pca$rotation[, 2])
      
      par(mfrow = c(1, 2)) # 2 graphs side by side
      
      # graph 1 : all the 2000 shoes
      plot(
        pc1,
        pc2,
        col = point_colors,
        pch = 16,
        cex = 0.6,
        main = "PC1 - PC2 score map",
        xlab = "PC1",
        ylab = "PC2"
      )
      
      points(
        pc1_photo_chosen,
        pc2_photo_chosen,
        pch = 21,
        cex = 2.5,
        lwd = 3,
        col = "navy",
        bg = "white"
      )
      
      text(
        pc1_photo_chosen,
        pc2_photo_chosen,
        "Selected",
        pos = 4,
        col = "navy"
      )
      
      legend(
        "topright",
        legend = names(category_colors),
        col = category_colors,
        pch = 16
      )
      
      # graph 2 : zoom on the 30 shoes closest to our photo (on PC1 and PC2 only)
      distance <- sqrt(
        (pc1 - pc1_photo_chosen)^2 +
          (pc2 - pc2_photo_chosen)^2
      )
      
      near <- order(distance)[1:30]
      
      plot(
        pc1[near],
        pc2[near],
        col = point_colors[near],
        pch = 16,
        cex = 1.5,
        xlim = range(c(pc1[near], pc1_photo_chosen)),
        ylim = range(c(pc2[near], pc2_photo_chosen)),
        xlab = "PC1",
        ylab = "PC2",
        main = "30 nearest points"
      )
      
      points(
        pc1_photo_chosen,
        pc2_photo_chosen,
        pch = 21,
        cex = 2.5,
        lwd = 3,
        col = "navy",
        bg = "white"
      )
      
      text(
        pc1_photo_chosen,
        pc2_photo_chosen,
        "Selected",
        pos = 4,
        col = "navy"
      )
    }
  )

  output$step_4 <- renderPlot(
    {
      variance <- summary(pca)$importance[2, ]
      
      par(mfrow = c(2, 5)) #10 first PC, on 2 rows of 5
      
      for (i in 1:10)
      {
        draw_color(
          pca$rotation[, i],
          paste0(
            "PC",
            i,
            " (",
            round(100 * variance[i], 1),
            "%)"
          )
        )
      }
    }
  )

  output$step_5 <- renderPlot(
    {
      photo_chosen <- input_chosen()
      
      result <- shoe_search(
        photo_chosen$photo,
        input$K_tab2,
        photo_chosen$id_excluded
      )
      
      scores <- result$scores
      best <- result$top5[1]
      
      scores_best <- pca$x[
        best,
        1:input$K_tab2
      ]
      
      nb <- min(
        input$K_tab2,
        20
      )
      
      both <- rbind(
        scores[1:nb],
        scores_best[1:nb]
      )
      
      barplot(
        both,
        beside = TRUE,
        names.arg = paste0(
          "PC",
          1:nb
        ),
        las = 2,
        col = c(
          "blue",
          "orange"
        ),
        ylab = "score",
        legend.text = c(
          "Your photo",
          "Best match"
        )
      )
      
      abline(h = 0)
      
      title(
        paste(
          "Distance using all K =",
          input$K_tab2,
          "scores :",
          result$table$distance[1]
        )
      )
    }
  )

  output$step_5_table <- renderTable(
    {
      photo_chosen <- input_chosen()
      
      result <- shoe_search(
        photo_chosen$photo,
        input$K_tab2,
        photo_chosen$id_excluded
      )
      
      scores <- round(
        result$scores,
        1
      )
      
      score_table <- data.frame(
        t(scores)
      )
      
      names(score_table) <- paste0(
        "PC",
        1:input$K_tab2
      )
      
      score_table
    }
  )

  output$step_6 <- renderPlot(
    {
      photo_chosen <- input_chosen()
      result <- shoe_search(photo_chosen$photo, 100, 0)
      scores <- result$scores
      par(mfrow = c(1, 5))
      list_K <- c(2, 10, 20, 50, 100)
      for (i in list_K)
      {
        rebuild <- pca$center + pca$rotation[, 1:i] %*% scores[1:i]
        draw(as.numeric(rebuild))
        title(
          paste("K =", i),
          cex.main = 1.6
        )
      }
    }
  )

  output$more <- renderPlot(
    {
      factoextra::fviz_eig(pca, ncp = 30) # I tried 100 but way too much
    }
  )


  #end tab2

  #tab3 by us

  output$our_gallery <- renderPlot(
    {
      par(mfrow = c(ceiling(n_our / 6), 6))
      for (i in 1:n_our)
      {
        if (input$our_mirror == TRUE)
        {
          draw(our_mX_mirror[i, ])
        }
        else
        {
          draw(our_mX[i, ])
        }
        title(
          paste(our_name[i], ":", our_category[i]),
          cex.main = 1.6
        )
      }
    }
  )

  our_chosen <- reactive(
    {
      i <- which(our_files == input$our_pick)
      if (input$our_mirror == TRUE)
      {
        photo <- our_mX_mirror[i, ]
      }
      else
      {
        photo <- our_mX[i, ]
      }
      list(photo = photo, true_category = our_category[i])
    }
  )

  our_search <- reactive(
    {
      chosen <- our_chosen()
      result <- shoe_search(chosen$photo, input$our_K, 0)
      result
    }
  )

  output$our_photo <- renderPlot(
    {
      chosen <- our_chosen()
      draw(chosen$photo)
    }
  )

  output$our_best <- renderPlot(
    {
      result <- our_search()
      best <- result$top5[1]
      
      draw(mX[best, ])
      
      title(
        paste(
          "ID",
          csv$id[best],
          "-",
          csv$category[best]
        ),
        cex.main = 1.0
      )
    }
  )

  output$our_top5_photos <- renderPlot(
    {
      result <- our_search()
      par(mfrow = c(1, 5))
      for (i in result$top5)
      {
        draw(mX[i, ])
        title(
          paste("ID", csv$id[i], "-", csv$category[i]),
          cex.main = 1.6
        )
      }
    }
  )

  output$our_top5 <- renderTable(
    {
      result <- our_search()
      result$table
    }
  )

  output$our_prediction <- renderText(
    {
      result <- our_search()
      chosen <- our_chosen()
      
      prediction <- result$prediction
      answer <- chosen$true_category
      
      paste(
        "Prediction:", prediction,
        "| Answer:", answer,
        "|",
        ifelse(
          prediction == answer,
          "Correct",
          "Incorrect"
        )
      )
    }
  )

  # all our shoes at once, with the same K and the same mirror choice
  our_all_table <- reactive(
    {
      prediction <- character(n_our)
      right_wrong <- character(n_our)
      for (i in 1:n_our)
      {
        if (input$our_mirror == TRUE)
        {
          photo <- our_mX_mirror[i, ]
        }
        else
        {
          photo <- our_mX[i, ]
        }
        result <- shoe_search(photo, input$our_K, 0)
        prediction[i] <- result$prediction
        if (prediction[i] == our_category[i])
        {
          right_wrong[i] <- "Correct"
        }
        else
        {
          right_wrong[i] <- "Incorrect"
        }
      }
      data.frame(photo = our_files,
        true = our_category,
        prediction = prediction,
        result = right_wrong)
    }
  )

  output$our_all <- renderTable(
    {
      our_all_table()
    }
  )

  output$our_score <- renderText(
    {
      table_all <- our_all_table()
      nb_right <- sum(table_all$result == "Correct")
      paste(
        nb_right,
        "out of",
        n_our,
        "shoes were correctly classified with K =",
        input$our_K
      )
    }
  )

  #end tab3

  #tab4 by us
  
    observeEvent(
    input$month_all,
    {
      updateCheckboxGroupInput(
        session,
        "d1_month",
        selected = month.abb
      )
    }
  )
  
  observeEvent(
    input$month_none,
    {
      updateCheckboxGroupInput(
        session,
        "d1_month",
        selected = character(0)
      )
    }
  )
  
  observeEvent(
    input$day_all,
    {
      updateCheckboxGroupInput(
        session,
        "d1_day",
        selected = week_days
      )
    }
  )
  
  observeEvent(
    input$day_none,
    {
      updateCheckboxGroupInput(
        session,
        "d1_day",
        selected = character(0)
      )
    }
  )

  d1_data <- reactive(
    {
      req(input$d1_month, input$d1_day) # at least one month and one weekday must be checked
      data <- bike_filter(input$d1_year, input$d1_month, input$d1_day, input$d1_hour)
      data
    }
  )

  output$d1_total <- renderTable(
    {
      data <- d1_data()
      result <- bike_summary(data)
      names(result) <- c("Days", "Total rentals", "Avg daily rentals", "Avg duration (min)",
        "Avg distance (km)", "Commute-hour share (%)")
      result
    }
  )

  output$d1_plot <- renderPlot(
    {
      data <- d1_data()
      result <- bike_by_group(data, input$d1_group)
      values <- result[[input$d1_measure]] # result[["daily"]] is the same as result$daily
      barplot(values, names.arg = result$group, col = "steelblue",
        main = paste(measure_names[input$d1_measure], "by", input$d1_group))
    }
  )

  output$d1_table <- renderTable(
    {
      data <- d1_data()
      result <- bike_by_group(data, input$d1_group)
      result <- result[, c("group", "days", "rentals", "daily", "duration", "distance", "commute")]
      result
    }
  )

  output$compare_dates_plot <- renderPlot(
    {
      data1 <- bike[bike$date == input$compare_date1, ]
      data2 <- bike[bike$date == input$compare_date2, ]
      total1 <- sum_by(data1, "hour", 0:23)
      total2 <- sum_by(data2, "hour", 0:23)
      plot(0:23, total1, type = "b", lty = 1, col = "blue", ylim = range(c(total1, total2)),
        xlab = "Hour", ylab = "Number of rentals")
      lines(0:23, total2, type = "b", lty = 2, col = "orange")
      legend("topleft",
        legend = c(as.character(input$compare_date1), as.character(input$compare_date2)),
        lty = c(1, 2), col = c("blue", "orange"))
    }
  )

  output$weekend_plot <- renderPlot(
    {
      req(input$d1w_month) # at least one month must be checked
      # all weekdays and all hours, only the years and months come from the filters of this sub-tab
      data <- bike_filter(input$d1w_year, input$d1w_month, week_days, c(0, 23))
      weekend <- data$weekday %in% c("Saturday", "Sunday") # TRUE for Saturday and Sunday
      data_week <- data[!weekend, ]
      data_end <- data[weekend, ]
      # total for each hour divided by the number of days = average for one day
      mean_week <- sum_by(data_week, "hour", 0:23) / length(unique(data_week$date))
      mean_end <- sum_by(data_end, "hour", 0:23) / length(unique(data_end$date))
      plot(0:23, mean_week, type = "b", lty = 1, col = "blue", ylim = range(c(mean_week, mean_end)),
        xlab = "Hour", ylab = "Average rentals in one day", main = "Rentals by hour: weekday vs weekend")
      lines(0:23, mean_end, type = "b", lty = 2, col = "orange")
      legend("topleft", legend = c("Weekday (Mon-Fri)", "Weekend (Sat-Sun)"),
        lty = c(1, 2), col = c("blue", "orange"))
    }
  )

  output$bike_air_month_plot <- renderPlot(
    {
      month_pm25 <- tapply(bike_air$pm25, bike_air$month, mean) # 12 means, January to December
      month_rentals <- tapply(bike_air$rental_count, bike_air$month, mean)
      par(mar = c(5, 5, 3, 5)) # space on the right for the second axis
      # 1. bikes, with the axis on the left
      plot(1:12, month_rentals, type = "b", pch = 16, lwd = 2, col = "steelblue",
        ylim = c(min(month_rentals), max(month_rentals) * 1.15), # space at the top for the legend
        xaxt = "n", xlab = "Month", ylab = "Mean rentals in one day",
        main = "Bikes and PM2.5, month by month (2020-2025)")
      axis(1, at = 1:12, labels = month.abb) # Jan, Feb, ... instead of 1, 2, ...
      # 2. PM2.5 on the same graph, with its own axis on the right
      par(new = TRUE) # the next plot is drawn on top of the first one
      plot(1:12, month_pm25, type = "b", pch = 16, lwd = 2, col = "orange",
        ylim = c(min(month_pm25), max(month_pm25) * 1.15), axes = FALSE, xlab = "", ylab = "")
      axis(4) # axis on the right side
      mtext("Mean PM2.5 (µg/m³)", side = 4, line = 3) # name of the right axis
      legend("top", legend = c("Bike rentals (left axis)", "PM2.5 (right axis)"), col = c("steelblue", "orange"),
        lwd = 2, pch = 16, horiz = TRUE, bty = "n")
    }
  )

  output$bike_air_plot <- renderPlot(
    {
      if (input$d1_season)
      {
        # gap between each day and the mean of its month (ave gives the mean of the month of each line)
        x <- bike_air$pm25 - ave(bike_air$pm25, bike_air$period)
        y <- bike_air$rental_count - ave(bike_air$rental_count, bike_air$period)
        x_name <- "PM2.5 compared to the mean of its month (µg/m³)"
        y_name <- "Rentals compared to the mean of its month"
      }
      else
      {
        x <- bike_air$pm25
        y <- bike_air$rental_count
        x_name <- "PM2.5 (µg/m³)"
        y_name <- "Rentals in one day"
      }
      model <- lm(y ~ x) # linear regression: the straight line closest to all the points
      slope <- coef(model)[2] # rentals gained (or lost) when PM2.5 goes up by 1
      plot(x, y, pch = 16, col = adjustcolor("steelblue", 0.3), xlab = x_name, ylab = y_name,
        main = paste("Slope =", round(slope), "rentals per 1 µg/m³ of PM2.5"))
      abline(model, col = "orange", lwd = 3) # draw the regression line
    }
  )

  #end tab4

  #tab5 by us

  output$d2_preview <- renderTable(
    {
      days <- paste0(input$d2_pollutant, "_", years, "0101") # ex: "pm25_20200101", ..., "pm25_20250101"
      result <- air[1:10, c("name", days)] # first 10 stations, 1 January of each year
      for (i in 2:ncol(result))
      {
        result[, i] <- as.character(result[, i]) # 23 stays "23" and 0.0151 stays "0.0151"
      }
      names(result) <- c("Station", paste("1 Jan", years))
      result
    }
  )

  output$d2_extremes <- renderTable(
    {
      daily <- air_daily(input$d2_pollutant)
      high <- daily[which.max(daily$value), ] # the line of the highest day
      low <- daily[which.min(daily$value), ] # the line of the lowest day
      result <- data.frame(
        Day = c("Most polluted day", "Least polluted day"),
        Date = as.character(c(high$date, low$date)),
        Value = as.character(signif(c(high$value, low$value), 3)) # 3 significant digits: 95.4 or 0.0312
      )
      result
    }
  )

  output$d2_month_plot <- renderPlot(
    {
      daily <- air_daily(input$d2_pollutant)
      mean_all <- mean_by(daily, "month", 1:12) # mean of the 6 years
      # one line of 12 monthly means for each year
      values <- matrix(0, nrow = length(years), ncol = 12)
      for (i in 1:length(years))
      {
        values[i, ] <- mean_by(daily[daily$year == years[i], ], "month", 1:12)
      }
      colors <- colorRampPalette(c("lightblue", "darkblue"))(length(years)) # light = 2020, dark = 2025
      plot(1:12, mean_all, type = "l", lwd = 3, col = "black", ylim = c(min(values), max(values) * 1.3),
        xaxt = "n", xlab = "Month", ylab = pollutant_name(input$d2_pollutant),
        main = paste("Monthly mean of", pollutant_name(input$d2_pollutant)))
      axis(1, at = 1:12, labels = month.abb) # Jan, Feb, ... instead of 1, 2, ...
      for (i in 1:length(years))
      {
        lines(1:12, values[i, ], col = colors[i])
      }
      legend("top", legend = c("Mean", years), col = c("black", colors), lwd = c(3, rep(1, length(years))),
        horiz = TRUE, bty = "n", cex = 0.9)
    }
  )

  output$d2_weekday_plot <- renderPlot(
    {
      daily <- air_daily(input$d2_pollutant)
      values <- mean_by(daily, "day", 1:7) # Monday to Sunday
      barplot(values, names.arg = week_days, col = c(rep("steelblue", 5), "orange", "orange"),
        ylab = pollutant_name(input$d2_pollutant),
        main = paste("Mean of", pollutant_name(input$d2_pollutant), "by day of the week"))
    }
  )

  output$d2_station_plot <- renderPlot(
    {
      columns <- air_columns(input$d2_pollutant)
      means <- rowMeans(air[, columns]) # mean of each station (= each line) over the 6 years
      o <- order(means) # from the cleanest to the most polluted
      colors <- ifelse(air$road[o], "orange", "steelblue") # orange for the road stations
      par(mar = c(5, 13, 3, 1)) # big left margin for the station names
      barplot(means[o], names.arg = air$name[o], horiz = TRUE, las = 1, col = colors, cex.names = 0.85,
        xlab = pollutant_name(input$d2_pollutant),
        main = paste("Mean of", pollutant_name(input$d2_pollutant), "by station, 2020-2025"))
      legend("bottomright", legend = c("Next to a big road", "Other station"), fill = c("orange", "steelblue"))
    }
  )

  output$d2_correlation <- renderTable(
    {
      X <- as.matrix(air[, air_columns(input$d2_pollutant)]) # 49 stations x 2192 days
      r <- cor(t(X)) # correlation between each pair of stations (49 x 49), t() puts the days in rows
      pairs <- r[upper.tri(r)] # each pair only once (the table is symmetric)
      low <- which(r == min(r), arr.ind = TRUE)[1, ] # row and column of the lowest correlation
      result <- data.frame(
        Measure = c("Mean correlation between two stations", "Lowest correlation between two stations"),
        Value = as.character(round(c(mean(pairs), min(pairs)), 2)),
        Stations = c("all 1,176 pairs", paste(air$name[low[1]], "and", air$name[low[2]]))
      )
      result
    }
  )

  #end tab5



  # AI tab: fill in the two tables. Keep the columns.
  output$ai_table <- renderTable(data.frame(
    Tab = c(
      "Shoe Search",
      "Explain PCA",
      "Our Shoes",
      "Data 1"
    ),
    
    `What AI did` = c(
      "AI helped us review and debug the Shiny code, improve the layout, and identify minor errors in the shoe search functions.",
      "AI helped us review the PCA explanations and visualizations, including the score map, eigenshoes, PCA scores, and reconstruction plots.",
      "AI helped us review the image preprocessing and matching code, fix errors, and improve how the matching and prediction results were displayed.",
      "AI helped us review the filtering and visualization code, find minor errors, and improve the wording used to explain the descriptive results."
    ),
    
    `What we did` = c(
      "We implemented and tested the shoe search with catalogue, self-check, and uploaded photos, and decided how the results should be presented.",
      "We selected the PCA steps to show, tested the visualizations with real inputs, and checked whether the explanations matched the actual results.",
      "We photographed and labelled our own shoes, tested the matching results, adjusted the preprocessing, and evaluated the predictions.",
      "We selected the research question and variables, prepared and checked the bike dataset, chose the filters and comparisons, and interpreted the results."
    ),
    
    check.names = FALSE
  ))
  output$ai_reflection <- renderTable(data.frame(
    Member = c(
      "Alex Arnaud BARRIOL",
      "Gayeon Seo",
      "Yunseo Yang",
      "Khairullina, Afina"
    ),
    
    Reflection = c(
      "I used AI to structure my thinking, I explained my plans and asked Claude to criticise it, so I could improve it. I also used it to do some code reviews and to understand the server part of Shiny. It was not always right, he made some critics that were not justified, and it tends to complexify a lot of things.

But it was really useful to question my way of thinking, to review the code and understand some errors and test some edge cases.",
      
      "AI helped me find minor errors and typos that were difficult to spot. When we made the summary file of the bike usage data, AI also showed us how to check for changes we should not have made, such as adding 9 hours to every timestamp because of the difference between KST and UTC. However, AI also made mistakes. When it explained the scatter plot (score map) in the 'Explain PCA' tab, it told me that the best match can look farther away in the graph than it really is, but it was actually the opposite. This taught me that AI explanations can sound convincing even when they are wrong, so I now check its answers against the actual graph or data before I use them.",
      
      "I used AI mostly to review our Shiny app and to find errors in the code. It also helped me when I was not sure how to organize the layout or explain some of the PCA results.
      
      But AI was not always correct. Sometimes it misunderstood the code we already had or suggested changes that were more complicated than necessary. So I had to run the app many times and check the actual results myself. I think AI was useful for finding problems and giving ideas, but I learned that I still need to understand the code and check whether its suggestions really work.",
      
      "Claude wrote most of the code for my version of the three shoe tabs. My part was to run the app on my laptop, take photos of my own shoes and test them, fix the folders and files when it did not start, and put everything on my GitHub branch.

The AI made mistakes that showed up only when I ran the app with the real photos. The catalogue shoes came out sideways and the titles above the pictures were missing, even though the code looked fine. So I learned that I can’t trust code just because it looks finished. I have to run it, look at the result myself and be able to explain every step."
    )
  ))
}

shinyApp(ui, server)
