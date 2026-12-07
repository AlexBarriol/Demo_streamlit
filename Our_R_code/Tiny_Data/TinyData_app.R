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
addResourcePath("pca_catalogue", normalizePath("shoes", mustWork = TRUE))

# Load precomputed catalogue and external shoe results
if (!file.exists("shoes_cache.rds"))
  stop("Run precompute_shoes.R before starting the app.")
shoe_cache <- readRDS("shoes_cache.rds")
stopifnot(identical(csv, shoe_cache$csv),
          identical(list.files("our_shoes", pattern = "\\.(jpg|jpeg|png)$", ignore.case = TRUE),
                    shoe_cache$our_files))
# Load only the named precomputed objects
list2env(shoe_cache, envir = environment())
rm(shoe_cache)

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

# beginning of our code for the PCA Explorer (computed once, when the app starts)
cat_cols <- c(Boots = "#F4A3A8", Sandals = "#A8C66C", Shoes = "#74C9D4", Slippers = "#C9A0F5")


# end of the code for the PCA Explorer

# Search using already computed PCA scores (shared by all tabs).
search_scores <- function(scores_photo, K, id_excluded = 0)
{
  scores_photo <- scores_photo[1:K]
  S <- pca$x[, 1:K, drop = FALSE]
  difference <- sweep(S, 2, scores_photo, "-")
  distance <- sqrt(rowSums(difference^2))
  if (id_excluded > 0) distance[id_excluded] <- Inf
  top5 <- order(distance)[1:5]
  top5_better <- data.frame(id = csv$id[top5],
    category = csv$category[top5], distance = round(distance[top5], 1))
  final <- table(top5_better$category)
  list(scores = scores_photo, top5 = top5, table = top5_better,
       prediction = names(which.max(final)))
}

shoe_search <- function(photo, K, id_excluded)
{
  scores_photo <- as.numeric((photo - pca$center) %*%
                               pca$rotation[, 1:K, drop = FALSE])
  search_scores(scores_photo, K, id_excluded)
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


# end of the code for tab3

# beginning of our code for tab4 (Data 1)
# Load precomputed bike and pollution data
if (!file.exists("data_cache.rds"))
  stop("Run precompute_data.R before starting the app.")
data_cache <- readRDS("data_cache.rds")
list2env(data_cache, envir = environment())
rm(data_cache)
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
years <- 2020:2025
# name shown in the menu = name used in the columns
pollutants <- c("PM2.5 (µg/m³)" = "pm25", "PM10 (µg/m³)" = "pm10", "NO2 (ppm)" = "no2",
  "O3 (ppm)" = "o3", "CO (ppm)" = "co", "SO2 (ppm)" = "so2")

# Reuse daily city-wide pollution averages
air_daily <- function(pollutant)
{
  air_daily_cache[[pollutant]]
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
Sys.setlocale("LC_TIME", "C") # month names in English on the date axis ("Jan", not "janv.")
# end of the code for tab4, part 2

ui <- navbarPage("TinyData",
  header = tags$head(includeCSS("www/style.css")),

  # ---------------- PCA: three sub-tabs ----------------
  tabPanel("PCA",
    tabsetPanel(
      id = "pca_subtab",
      # ---------------- Tab 1 : Shoe Search ----------------
      tabPanel("Shoe Search",
        h2("Shoe Search"),
        sidebarLayout(
          sidebarPanel(width = 3,
            radioButtons("src", "Photo", c("Catalogue", "Self-check", "Upload"), inline = TRUE),
            # only show the input that matches the choice above
            conditionalPanel(
              "input.src == 'Catalogue'",
              uiOutput("catalogue_selected"),
              actionButton(
                "open_catalogue",
                "Choose a photo",
                width = "100%"
              )
            ),
            conditionalPanel("input.src == 'Self-check'",
              selectInput("sc_file", "Self-check photo", sprintf("selfcheck_%02d.png", 1:4))),
            conditionalPanel("input.src == 'Upload'",
              fileInput("photo", "Upload", accept = c(".jpg", ".jpeg", ".png"))),
            sliderInput("K", "Number of PCs (K)", 1, 100, 20),
            
            helpText(
              "Controls how much image information is used to find similar shoes."
            ),
            
            tags$details(
              tags$summary(
                "What is K?",
                style = "color:#337ab7; cursor:pointer; font-weight:bold;"
              ),
              
              br(),
              
              p("K is the number of principal components used to represent an image."),
              
              p(
                strong("Smaller K:"),
                "Uses the main features of the image and requires less computation."
              ),
              
              p(
                strong("Larger K:"),
                "Retains more image information but does not necessarily improve classification accuracy."
              ),
              
              p("Visit Explain PCA to explore how K affects the results.")
            ),
            
            hr(),
            
            actionButton(
              "reset_search",
              "Reset Settings",
              icon = icon("refresh"),
              width = "100%"
            )
            
          ),
          mainPanel(
            width = 9,
            
            h3("Prediction"),
            uiOutput("prediction"),
            
            helpText(
              "The prediction is based on the most common category among the five closest matches."
            ),
            
            hr(),
            
            h3("Best Match"),
            
            helpText(
              "The catalogue shoe with the smallest PCA distance from your selected photo."
            ),
            
            
            plotOutput(
              "four_photos",
              height = "260px"
            ),
            
            hr(),
            
            h3("Top 5 Matches"),
            
            helpText(
              "Smaller distances indicate greater similarity in PCA space."
            ),
            
            uiOutput("top5_cards"),
            
            hr(),
            
            checkboxInput(
              "compare_K",
              "Compare with another K",
              value = FALSE
            ),
            
            conditionalPanel(
              "input.compare_K == true",
              
              h4("Compare different K values"),
              
              sliderInput(
                "K_compare",
                "Comparison K",
                1, 100, 50,
                width = "420px"
              ),
              
              helpText(
                "Compare the prediction and search rankings using different numbers of principal components."
              ),
              
              tableOutput("K_comparison"),
              
              helpText(
                "Changing K can affect the ranking and predicted category. A larger K does not always give a better prediction."
              )
            ),
            
            conditionalPanel(
              "input.src == 'Upload'",
              
              hr(),
              
              tags$details(
                tags$summary(
                  "View Image Preprocessing",
                  style = "color:#337ab7; cursor:pointer; font-weight:bold;"
                ),
                
                br(),
                
                p(
                  "The uploaded image is converted into a 64 x 64 grayscale image before matching."
                ),
                
                plotOutput(
                  "upload_comparison",
                  height = "240px"
                )
              )
            ),
            
            tags$div(
              style = "height: 50px;"
            )
          )
        )
      ),

      # ---------------- Tab 2 : Explain PCA (PCA Explorer) ----------------
      tabPanel(
        "Explain PCA",
        h2("PCA Explorer"),
        p("How PCA turns the photo chosen in Shoe Search into K numbers, and how to choose K."),
        sliderInput(
          "K_tab2",
          "Number of PCs (K) used in this tab",
          1, 100, 20,
          width = "420px"
        ),
        
        helpText(
          "Change K to explore how dimensionality reduction affects image representation, reconstruction and classification."
        ),
        
        tags$details(
          tags$summary(
            "What is K?",
            style = "color:#337ab7; cursor:pointer; font-weight:bold;"
          ),
          
          br(),
          
          p("Each shoe image contains 4,096 pixel values."),
          
          p("PCA represents these images using principal component scores. K determines how many scores are retained."),
          
          p("For example, K = 20 represents an image using 20 scores instead of 4,096 pixel values."),
          
          p("This tab has its own K setting, independent of Shoe Search.")
        ),
        
        br(),
        
        tabsetPanel(
          id = "ex_tabs",
          type = "pills",
          
          tabPanel(
            "1. Photo to scores",
            br(),
            p("PCA first removes the average shoe x̄. Each score is how much of one eigenshoe the photo contains:",
              strong("score_k = v_k · (x − x̄)"), ". Blue = darker than the average shoe, red = brighter."),
            plotOutput("ex_photo", height = "190px"),
            h4("The K scores of your photo and of its best match"),
            p("The search compares these numbers instead of the 4,096 pixels."),
            plotOutput("ex_scores", height = "300px"),
            h4("Score comparison for all K PCs"),
            helpText("Difference = Your photo - Best match. Scroll to see all selected PCs."),
            div(style = "max-height:260px; overflow:auto;",
                tableOutput("ex_scores_table"))
          ),
          
          tabPanel(
            "2. Score map",
            br(),
            
            p(
              "Each point represents a shoe. Shoes with similar PCA scores appear close together on the map."
            ),
            
            p(
              "The blue star represents your selected photo, and the black circles highlight its five closest matches."
            ),
            
            fluidRow(
              column(2,
                     selectInput("pc_x", "x-axis", setNames(1:10, paste0("PC", 1:10)), 1),
                     selectInput("pc_y", "y-axis", setNames(1:10, paste0("PC", 1:10)), 2),
                     helpText("Move the mouse over a point to see the shoe.")
              ),
              column(7,
                     plotOutput("ex_map", height = "480px",
                                hover = hoverOpts("map_hover", delay = 80, delayType = "throttle"))
              ),
              column(3,
                     h4("Shoe under the mouse"),
                     plotOutput("ex_hover_photo", height = "220px"),
                     textOutput("ex_hover_text")
              )
            ),
            p(
              strong("Note:"),
              "The search uses all K scores, not only the two PCs on this map.",
              "Points that look close here can still be far apart on the other PCs,",
              "so the top 5 (black circles) are not always the nearest points on this map."
            ),
            
            hr(),
            
            h3("Score Distribution by Category"),
            
            p(
              "The following plots separate the four shoe categories to make their distributions easier to compare."
            ),
            
            helpText(
              "All four plots use the same axis ranges for a fair comparison."
            ),
            
            plotOutput(
              "ex_category_maps",
              height = "650px"
            ),
            
            tags$details(
              tags$summary(
                "How to interpret these plots",
                style = "color:#337ab7; cursor:pointer; font-weight:bold;"
              ),
              
              br(),
              
              p(
                strong("Location:"),
                "Compare where each category is located in the PCA space."
              ),
              
              p(
                strong("Spread:"),
                "A wider distribution indicates greater variation along the selected principal components."
              ),
              
              p(
                strong("Overlap:"),
                "Categories occupying similar regions may be more difficult to distinguish using these two PCs alone."
              )
            )
          ),
          
          tabPanel(
            "3. Eigenshoes",
            br(),
            p("Each eigenshoe is one PC: its 4,096 loadings drawn as a 64 × 64 image (red = positive, blue = negative).",
              "A dark shoe pixel in a blue area raises the score, and one in a red area lowers it."),
            plotOutput("ex_eigen_grid", height = "280px"),
            hr(),
            sliderInput("pc_pick", "Look closer at one PC", 1, 50, 1, width = "420px"),
            p("Average shoe moved by −2 and +2 standard deviations along this PC: what changes when only this score changes."),
            plotOutput("ex_eigen_big", height = "180px"),
            
            tags$details(
              tags$summary(
                "How to interpret these images",
                style = "color:#337ab7; cursor:pointer; font-weight:bold;"
              ),
              
              br(),
              
              p(
                strong("PC loadings:"),
                "Shows how each pixel contributes to the selected principal component."
              ),
              
              p(
                tags$span(
                  "Red:", style = "color:#b2182b; font-weight:bold;"
                ),
                "Positive loading."
              ),
              
              p(
                tags$span(
                  "Blue:", style = "color:#2166ac; font-weight:bold;"
                ),
                "Negative loading."
              ),
              
              p(
                strong("White:"),
                "Near-zero loading."
              ),
              
              p(
                strong("Average - 2 SD:"),
                "Decreases the selected PC score by two standard deviations."
              ),
              
              p(
                strong("Average:"),
                "The mean image of all 2,000 catalogue shoes."
              ),
              
              p(
                strong("Average + 2 SD:"),
                "Increases the selected PC score by two standard deviations."
              ),
              
              p(
                strong("How to interpret:"),
                "Compare the three grayscale images to identify changes in shape, brightness, and other visual features."
              ),
              
              helpText(
                "Only the selected PC changes. All other PC scores remain zero."
              )
            )
          ),
          
          tabPanel(
            "4. Rebuild",
            br(),
            p("The photo rebuilt from the average shoe and the first K eigenshoes:", strong("x̂ = x̄ + Σ score_k v_k"), "."),
            plotOutput("ex_rebuild", height = "230px"),
            h4("Rebuild error by K"),
            p("RMSE per pixel (0–255). The catalogue curve summarizes pooled pixel RMSE, not the error of each individual photo.",
              "A photo the PCA never saw (Upload, self-check) usually stays higher: the 2,000 catalogue shoes cannot describe it as well."),
            plotOutput("ex_rebuild_err", height = "320px")
          ),
          
          tabPanel(
            "5. Choosing K",
            br(),
            p("Three ways to judge K. The red line is the K of this tab."),
            fluidRow(
              column(4, plotOutput("ex_scree", height = "330px")),
              column(4, plotOutput("ex_err_k", height = "330px")),
              column(4, plotOutput("ex_acc_k", height = "330px"))
            ),
            uiOutput("ex_k_summary")
          )
        )
      ),

      # ---------------- Tab 3 : Our Shoes ----------------
      tabPanel("Our Shoes",
        h3("Our Shoes"),
        p("Evaluate PCA matching on our own photos, not used to fit PCA."),
        sidebarLayout(
          sidebarPanel(width = 3,
            selectInput("our_pick", "Choose a shoe", our_files),
            checkboxInput("our_mirror", "Mirror photos horizontally", FALSE),
            sliderInput("our_K", "Number of PCs (K)", 1, 100, 20),
            helpText("K and mirror settings apply to the individual and overall results."),
            helpText("The catalogue is the reference set. Our photos are a small external test set.")
          ),
          mainPanel(width = 9,
            tabsetPanel(type = "pills",
              tabPanel("Individual Search", br(),
                h3("Prediction"),
                uiOutput("our_prediction_card"),
                helpText("The prediction is based on the most common category among the five closest matches."),
                fluidRow(
                  column(6, h4("Our photo"), plotOutput("our_photo", height = "155px")),
                  column(6, h4("Best match"), plotOutput("our_best", height = "155px"))
                ),
                h4("Top 5 matches"), uiOutput("our_top5_cards"),
                uiOutput("our_match_note")
              ),
              tabPanel("Performance", br(),
                uiOutput("our_performance"),
                plotOutput("our_accuracy_plot", height = "72px"),
                fluidRow(
                  column(5, h4("Confusion matrix"),
                    plotOutput("our_confusion", height = "265px"),
                    helpText("Rows: actual category. Columns: predicted category. Green: correct predictions; red: incorrect predictions; gray: zero counts.")),
                  column(7, h4("Individual results"),
                    div(style = "max-height:285px; overflow:auto;", uiOutput("our_all")))
                ),
                uiOutput("our_error_note")
              ),
              tabPanel("K & Mirror", br(),
                fluidRow(
                  column(8, h4("Accuracy across K"), plotOutput("our_k_plot", height = "300px")),
                  column(4, h4("Mirror comparison"), plotOutput("our_mirror_plot", height = "300px"))
                ),
                textOutput("our_mirror_summary"),
                helpText("The curves use selected K values. The bars use the current slider K. These results are descriptive; do not tune K on this test set and then claim independent test accuracy.")
              ),
              tabPanel("Gallery", br(),
                h4("Our preprocessed photos"),
                plotOutput("our_gallery", height = "400px")
              )
            )
          )
        )
      )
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
    tabsetPanel( # Data 1 sub-tabs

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
            helpText("All statistics and plots use the selected filters. Average daily rentals are the total rentals within those filters divided by the number of dates represented in the selection."),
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
            p("Across the full dataset, weekday rentals show two peaks during morning and evening commuting hours, while weekend rentals increase more gradually until late afternoon."),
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
          "Seasonal differences may contribute to the observed association. The linear regression below examines it.",
          "(With two axes, how close the curves look depends on the scales, so we only read the directions.)"),
        h4("Linear regression: rentals explained by PM2.5"),
        p("Each point is one day. The pink line is the linear regression, the straight line closest to all the points:",
          "Its slope represents the estimated change in daily rentals associated with a 1 µg/m³ increase in PM2.5.",
          "With \"Control for season\", each day is compared to the mean of its own month (same month, same year),",
          "which removes differences between year-month group means."),
        checkboxInput("d1_season", "Control for season", FALSE),
        plotOutput("bike_air_plot", height = "450px"),
        p("Without control, the slope is negative (-445): more pollution, fewer bikes. With the season controlled, it becomes positive (+562),",
          "and it is positive every year from 2020 to 2025. So the season is a confounder: it changes both the pollution and the bike use.",
          "We cannot say that pollution reduces bike use. Rain could explain the rest (it cleans the air and stops cyclists),",
          "but we have no weather data to check it."),
        helpText("Controlling for year and month does not remove all possible confounding factors, such as temperature, rainfall and holidays."),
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
        p("The raw association between PM2.5 and rentals changes direction after controlling for year and month. This suggests that calendar-related factors matter, but does not establish a causal effect."),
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
            p("Each coloured line shows the monthly means for one year; the thick black line summarizes the overall pattern from 2020 to 2025.",
              "Similar patterns across years suggest recurring seasonality."),
            plotOutput("d2_month_plot", height = "380px"),
            p("For PM2.5, concentrations are generally highest in winter and early spring (January to March).",
              "Heating and pollution transported by wind may contribute to this pattern, but our data alone cannot establish these causes."),
            h4("Day of the week"),
            p("Mean of each day of the week, from Monday to Sunday. The weekend is in pink."),
            plotOutput("d2_weekday_plot", height = "320px"),
            p("For PM2.5, the averages are similar across the days of the week.",
              "This suggests that weekday commuting patterns alone may not explain the observed PM2.5 levels.")
          ),

          tabPanel("Location",
            h4("Where is the air the most polluted ?"),
            p("Mean of each station over the 6 years, from the cleanest (bottom) to the most polluted (top).",
              "Stations next to a big road (\"-ro\" or \"-daero\") are in pink."),
            plotOutput("d2_station_plot", height = "800px"),
            helpText("Roadside stations are identified by names ending in -ro or -daero. Differences between stations may also reflect other local environmental factors."),
            h4("Do all neighbourhoods move together ?"),
            p("The dataset contains 49 lines, one for each of the 49 pollution stations, and 13,152 columns, one per day and per pollutant.",
              "There are 6 pollutants: PM2.5, PM10, NO2, O3, CO and SO2. The data goes from 2020 to 2025, the same years as the bike dataset.",
              "So there are many more columns than lines: the data is high-dimensional."),
            p("Pearson correlation ranges from -1 to +1. Values near +1 indicate a strong positive linear relationship, values near -1 indicate a strong negative linear relationship, and values near 0 indicate a weak linear relationship."),
            tableOutput("d2_correlation"),
            
            hr(),
            
            h4("Correlation Heatmap"),
            
            helpText(
              "Each cell represents the Pearson correlation between two measuring stations.",
              "Blue indicates positive correlation, while red indicates negative correlation."
            ),
            
            plotOutput(
              "d2_station_heatmap",
              height = "700px"
            ),
            
            hr(),
            
            h4("Correlation between Pollutants"),
            
            helpText(
              "Correlations between the daily city-wide averages of six pollutants.",
              "Only dates available for all six pollutants are used.",
              "Correlation does not imply causation. Pollutants may be correlated because they share emission sources or are affected by similar weather conditions."
            ),
            
            plotOutput(
              "d2_pollutant_heatmap",
              height = "430px"
            )
          ),

          tabPanel("Conclusion",
            h4("Conclusion"),
            p("PM2.5 pollution is mostly a winter and early spring problem. It could be explained by heating,",
              "and also by the wind that comes from Mongolia and China."),
            p("Over the week, PM2.5 does not change much. On the contrary, NO2 drops by 25 % on Sundays,",
              "which is consistent with a possible traffic-related pattern, although these data cannot establish its cause."),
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
    tableOutput("ai_reflection"),
    h4("Contribution"),
    tableOutput("ai_contribution")
  )
)

server <- function(input, output, session) {
  # output$result <- renderText("TODO")
  
  # Catalogue photo selection
  
  catalogue_row <- reactiveVal(1L)
  catalogue_page <- reactiveVal(1L)
  catalogue_highlight <- reactiveVal(0L)
  catalogue_category <- reactiveVal("All")
  
  page_size <- 24L
  
  # Filter catalogue photos by category
  catalogue_rows <- reactive({
    if (catalogue_category() == "All")
    {
      1:nrow(csv)
    }
    else
    {
      which(csv$category == catalogue_category())
    }
  })
  
  # Calculate the number of pages
  page_count <- reactive({
    ceiling(length(catalogue_rows()) / page_size)
  })
  
  # Display the currently selected photo
  output$catalogue_selected <- renderUI({
    i <- catalogue_row()
    
    tagList(
      tags$img(
        src = paste0("pca_catalogue/", basename(files[i])),
        alt = paste("Selected shoe", csv$id[i]),
        style = "width:100%; max-width:140px; display:block; margin:8px auto;"
      ),
      p(
        strong(csv$category[i]),
        br(),
        paste("Catalogue ID:", csv$id[i]),
        style = "text-align:center;"
      )
    )
  })
  
  # Open the photo selection window
  observeEvent(input$open_catalogue, {
    
    catalogue_category("All")
    catalogue_highlight(0L)
    catalogue_page(ceiling(catalogue_row() / page_size))
    
    showModal(
      modalDialog(
        title = "Choose a catalogue photo",
        p("Browse by category or find a specific photo by ID."),
        
        fluidRow(
          column(5,
                 selectInput(
                   "catalogue_filter",
                   "Category",
                   choices = c("All", sort(unique(csv$category))),
                   selected = "All",
                   width = "100%"
                 )
          ),
          
          column(4,
                 numericInput(
                   "catalogue_id_search",
                   "Catalogue ID",
                   value = csv$id[catalogue_row()],
                   min = min(csv$id),
                   max = max(csv$id),
                   step = 1,
                   width = "100%"
                 )
          ),
          
          column(3,
                 div(
                   style = "padding-top:25px;",
                   actionButton(
                     "catalogue_find",
                     "Find photo",
                     width = "100%"
                   )
                 )
          )
        ),
        
        hr(style = "margin:8px 0 16px;"),
        
        # Page navigation
        fluidRow(
          column(2,
                 actionButton(
                   "catalogue_prev10",
                   "<<",
                   width = "100%"
                 )
          ),
          
          column(2,
                 actionButton(
                   "catalogue_prev",
                   "<",
                   width = "100%"
                 )
          ),
          
          column(4,
                 div(
                   style = "text-align:center; padding-top:7px;",
                   textOutput("catalogue_page_label")
                 )
          ),
          
          column(2,
                 actionButton(
                   "catalogue_next",
                   ">",
                   width = "100%"
                 )
          ),
          
          column(2,
                 actionButton(
                   "catalogue_next10",
                   ">>",
                   width = "100%"
                 )
          )
        ),
        
        br(),
        
        uiOutput("catalogue_gallery"),
        
        size = "l",
        easyClose = TRUE,
        footer = modalButton("Close")
      )
    )
  })
  
  # Change the category filter
  observeEvent(input$catalogue_filter, {
    
    if (input$catalogue_filter == catalogue_category())
    {
      return()
    }
    
    catalogue_category(input$catalogue_filter)
    catalogue_page(1L)
    catalogue_highlight(0L)
    
  }, ignoreInit = TRUE)
  
  # Previous page
  observeEvent(input$catalogue_prev, {
    catalogue_page(max(1L, catalogue_page() - 1L))
  })
  
  # Next page
  observeEvent(input$catalogue_next, {
    catalogue_page(min(page_count(), catalogue_page() + 1L))
  })
  
  # Move back 10 pages
  observeEvent(input$catalogue_prev10, {
    catalogue_page(max(1L, catalogue_page() - 10L))
  })
  
  # Move forward 10 pages
  observeEvent(input$catalogue_next10, {
    catalogue_page(min(page_count(), catalogue_page() + 10L))
  })
  
  # Find a photo by catalogue ID
  observeEvent(input$catalogue_find, {
    
    id <- input$catalogue_id_search
    i <- match(id, csv$id)
    
    if (is.na(i))
    {
      showNotification(
        "Please enter a valid catalogue ID.",
        type = "error"
      )
    }
    else
    {
      catalogue_category("All")
      
      updateSelectInput(
        session,
        "catalogue_filter",
        selected = "All"
      )
      
      catalogue_highlight(i)
      
      catalogue_page(
        ceiling(i / page_size)
      )
    }
  })
  
  # Current page number
  output$catalogue_page_label <- renderText({
    paste(
      "Page", catalogue_page(), "of", page_count(),
      "|", length(catalogue_rows()), "photos"
    )
  })
  
  # Display catalogue photos
  output$catalogue_gallery <- renderUI({
    
    rows <- catalogue_rows()
    
    first <- (catalogue_page() - 1L) * page_size + 1L
    last <- min(first + page_size - 1L, length(rows))
    
    visible_rows <- rows[first:last]
    
    tags$div(
      style = "display:grid; grid-template-columns:repeat(6,minmax(0,1fr)); gap:8px;",
      
      lapply(visible_rows, function(i) {
        
        tags$button(
          type = "button",
          
          onclick = sprintf(
            "Shiny.setInputValue('catalogue_click', %d, {priority: 'event'});",
            i
          ),
          
          style = paste0(
            if (i == catalogue_highlight())
              "background:#eaf4ff; border:3px solid #337ab7;"
            else if (i == catalogue_row())
              "background:white; border:2px solid #337ab7;"
            else
              "background:white; border:1px solid #ddd;",
            
            "border-radius:6px; padding:8px; cursor:pointer;"
          ),
          
          tags$img(
            src = paste0("pca_catalogue/", basename(files[i])),
            alt = paste("Shoe", csv$id[i]),
            style = "width:100%; max-width:96px; display:block; margin:auto;"
          ),
          
          tags$div(
            style = "font-weight:bold; font-size:14px;",
            csv$category[i]
          ),
          
          tags$div(
            style = "color:#777; font-size:12px;",
            paste("ID", csv$id[i])
          )
        )
      })
    )
  })
  
  # Select a photo and close the window
  observeEvent(input$catalogue_click, {
    
    i <- as.integer(input$catalogue_click)
    
    req(
      length(i) == 1L,
      !is.na(i),
      i >= 1L,
      i <= nrow(csv)
    )
    
    catalogue_row(i)
    catalogue_highlight(0L)
    removeModal()
  })

  # Restore default search settings
  observeEvent(input$reset_search, {
    
    updateRadioButtons(
      session,
      "src",
      selected = "Catalogue"
    )
    
    updateSliderInput(
      session,
      "K",
      value = 20
    )
    
    updateSelectInput(
      session,
      "sc_file",
      selected = "selfcheck_01.png"
    )
    
    updateCheckboxInput(
      session,
      "compare_K",
      value = FALSE
    )
    
    updateSliderInput(
      session,
      "K_compare",
      value = 50
    )
    
    catalogue_row(1L)
    catalogue_page(1L)
    catalogue_category("All")
    catalogue_highlight(0L)
    
  })
  
  input_chosen <- reactive(
    {
      if (input$src == "Catalogue")
      {
        i <- catalogue_row()
        
        photo <- mX[i, ]
        id_excluded <- i
        true_category <- csv$category[i]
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
      
      par(
        mfrow = c(1, 2),
        mar = c(1, 1, 3, 1)
      )
      
      draw(chosen$photo)
      title(
        "Your photo (64 x 64)",
        cex.main = 1.3
      )
      
      draw(mX[best, ])
      title(
        paste(
          "Best match: ID",
          csv$id[best],
          "-",
          csv$category[best]
        ),
        cex.main = 1.3
      )
    }
  )

  # Compare the original and preprocessed uploaded images
  output$upload_comparison <- renderPlot(
    {
      req(input$src == "Upload", input$photo)
      
      original <- image_read(input$photo$datapath)
      processed <- input_chosen()$photo
      
      par(
        mfrow = c(1, 2),
        mar = c(1, 1, 3, 1)
      )
      
      plot(as.raster(original))
      title("Original uploaded photo")
      
      draw(processed)
      title("Preprocessed (64 x 64)")
    }
  )
  
  # Display the five closest matches as cards
  output$top5_cards <- renderUI({
    
    result <- search()
    
    tags$div(
      style = "display:grid;
             grid-template-columns:repeat(auto-fit,minmax(120px,1fr));
             gap:10px;",
      
      lapply(1:5, function(rank) {
        
        i <- result$top5[rank]
        
        tags$div(
          style = paste0(
            "text-align:center;
           border-radius:8px;
           padding:12px;",
            
            if (rank == 1)
              "border:2px solid #337ab7; background:#f0f7ff;"
            else
              "border:1px solid #ddd; background:white;"
          ),
          
          h4(
            paste("#", rank),
            style = "margin-top:0;"
          ),
          
          tags$img(
            src = paste0(
              "pca_catalogue/",
              basename(files[i])
            ),
            alt = paste("Shoe", csv$id[i]),
            style = "width:100%; max-width:140px;"
          ),
          
          h4(csv$category[i]),
          
          p(
            paste("ID:", csv$id[i]),
            style = "color:#777;"
          ),
          
          p(
            strong("Distance: "),
            result$table$distance[rank]
          ),
          
          if (rank == 1)
            tags$div(
              "Best Match",
              style = "color:#337ab7; font-weight:bold;"
            )
        )
      })
    )
  })

  # Compare search results using different K values
  output$K_comparison <- renderTable({
    
    req(input$compare_K)
    
    chosen <- input_chosen()
    
    current <- search()
    
    comparison <- shoe_search(
      chosen$photo,
      input$K_compare,
      chosen$id_excluded
    )
    
    result <- data.frame(
      Result = c("Prediction", paste("Rank", 1:5)),
      
      Current = c(
        current$prediction,
        paste(
          current$table$id,
          current$table$category,
          sep = " - "
        )
      ),
      
      Comparison = c(
        comparison$prediction,
        paste(
          comparison$table$id,
          comparison$table$category,
          sep = " - "
        )
      )
    )
    
    names(result) <- c(
      "Result",
      paste("K =", input$K, "(Current)"),
      paste("K =", input$K_compare, "(Comparison)")
    )
    
    result
    
  }, striped = TRUE, bordered = TRUE)
  
  output$prediction <- renderUI({
    
    result <- search()
    chosen <- input_chosen()
    
    prediction <- result$prediction
    answer <- chosen$true_category
    
    if (answer == "Unknown")
    {
      status <- "Not evaluated"
      status_color <- "#888888"
      status_icon <- "question-circle"
    }
    else if (prediction == answer)
    {
      status <- "Correct"
      status_color <- "#419675"
      status_icon <- "check-circle"
    }
    else
    {
      status <- "Incorrect"
      status_color <- "#C76B6B"
      status_icon <- "times-circle"
    }
    
    tags$div(
      style = "
      border:1px solid #ddd;
      border-radius:8px;
      padding:16px;
      background:#fafafa;
    ",
      
      fluidRow(
        
        column(
          4,
          p(
            "Predicted category",
            style = "color:#777; margin-bottom:5px;"
          ),
          h3(
            prediction,
            style = "margin:0; font-weight:600;"
          )
        ),
        
        column(
          4,
          p(
            "Actual category",
            style = "color:#777; margin-bottom:5px;"
          ),
          h3(
            answer,
            style = "margin:0; font-weight:600;"
          )
        ),
        
        column(
          4,
          p(
            "Result",
            style = "color:#777; margin-bottom:5px;"
          ),
          h3(
            icon(status_icon),
            status,
            style = paste0(
              "margin:0; font-weight:600; color:",
              status_color, ";"
            )
          )
        )
        
      )
    )
    
  })

  #tab2 by us (PCA Explorer)
  
  # K used in this tab. To share the Shoe Search K later, change only this line to input$K
  K_ex <- reactive(input$K_tab2)
  
  # one search for the whole tab (photo chosen in Shoe Search, K of this tab)
  search_ex <- reactive(
    {
      chosen <- input_chosen()
      shoe_search(chosen$photo, K_ex(), chosen$id_excluded)
    }
  )
  
  # the first 100 scores of the photo (for the rebuild tab)
  scores100 <- reactive(
    {
      chosen <- input_chosen()
      as.numeric((chosen$photo - pca$center) %*% pca$rotation[, 1:100])
    }
  )
  
  # ---- 1. Photo to scores ----
  output$ex_photo <- renderPlot(
    {
      chosen <- input_chosen()
      par(mfrow = c(1, 3), mar = c(1, 1, 4, 1))
      draw(chosen$photo)
      title("Your photo", cex.main = 1.6)
      draw(pca$center)
      title("Average shoe", cex.main = 1.6)
      draw_color(chosen$photo - pca$center, "Photo - average")
    }
  )
  
  output$ex_scores <- renderPlot(
    {
      result <- search_ex()
      best <- result$top5[1]
      nb <- min(K_ex(), 20) # at most 20 bars, otherwise too thin
      both <- rbind(result$scores[1:nb], pca$x[best, 1:nb])
      barplot(both, beside = TRUE, names.arg = paste0("PC", 1:nb), las = 2,
              col = c("#587C9C", "#B8C2CC"), border = NA, ylab = "score",
              legend.text = c("Your photo", paste("Best match: ID", csv$id[best])),
              args.legend = list(x = "topright", bty = "n"))
      abline(h = 0)
      title(paste0("First ", nb, " of the K = ", K_ex(), " scores  |  distance using all K: ",
                   result$table$distance[1]))
    }
  )
  
  # Compare the scores of the selected photo and its best match
  output$ex_scores_table <- renderTable({
    result <- search_ex()
    best <- result$top5[1]
    k <- K_ex()
    photo_scores <- result$scores
    best_scores <- as.numeric(pca$x[best, seq_len(k)])

    data.frame(
      PC = paste0("PC", seq_len(k)),
      `Your photo` = photo_scores,
      `Best match` = best_scores,
      Difference = photo_scores - best_scores,
      check.names = FALSE
    )
  }, digits = 1, striped = TRUE, spacing = "xs", width = "100%")

  # ---- 2. Score map ----
  map_points <- reactive(
    {
      px <- as.numeric(input$pc_x)
      py <- as.numeric(input$pc_y)
      data.frame(row = 1:nrow(csv), id = csv$id, category = csv$category,
                 x = pca$x[, px], y = pca$x[, py])
    }
  )
  
  output$ex_map <- renderPlot(
    {
      px <- as.numeric(input$pc_x)
      py <- as.numeric(input$pc_y)
      validate(need(px != py, "Choose two different PCs."))
      
      points_df <- map_points()
      point_colors <- cat_cols[csv$category]
      difference <- input_chosen()$photo - pca$center
      photo_x <- sum(difference * pca$rotation[, px]) # score of the photo on the x-axis PC
      photo_y <- sum(difference * pca$rotation[, py])
      top <- search_ex()$top5
      
      par(mar = c(5, 5, 2, 1))
      plot(points_df$x, points_df$y, col = adjustcolor(point_colors, 0.7), pch = 16, cex = 0.7,
           xlab = paste0("PC", px, " (", round(100 * variance[px], 1), "% of variance)"),
           ylab = paste0("PC", py, " (", round(100 * variance[py], 1), "% of variance)"))
      points(points_df$x[top], points_df$y[top], pch = 21, cex = 1.8, lwd = 2, col = "black", bg = point_colors[top])
      points(photo_x, photo_y, pch = 8, cex = 2.5, lwd = 3, col = "navy")
      legend("topright", bty = "n",
             legend = c(names(cat_cols), "Your photo", paste0("Top 5 (K = ", K_ex(), ")")),
             col = c(cat_cols, "navy", "black"), pch = c(16, 16, 16, 16, 8, 21))
    }
  )
  
  # Score distribution by shoe category
  output$ex_category_maps <- renderPlot(
    {
      px <- as.numeric(input$pc_x)
      py <- as.numeric(input$pc_y)
      
      validate(
        need(px != py, "Choose two different PCs.")
      )
      
      points_df <- map_points()
      
      # Same axis ranges for all categories
      x_range <- range(points_df$x)
      y_range <- range(points_df$y)
      
      categories <- names(cat_cols)
      
      par(
        mfrow = c(2, 2),
        mar = c(4, 4, 3, 1)
      )
      
      for (category in categories)
      {
        selected <- points_df[
          points_df$category == category,
        ]
        
        plot(
          selected$x,
          selected$y,
          
          xlim = x_range,
          ylim = y_range,
          
          col = adjustcolor(cat_cols[category], 0.75),
          pch = 16,
          cex = 0.8,
          
          main = paste0(
            category,
            " (n = ",
            nrow(selected),
            ")"
          ),
          
          xlab = paste0("PC", px),
          ylab = paste0("PC", py)
        )
        
        abline(
          h = 0,
          v = 0,
          col = "grey80",
          lty = 2
        )
      }
    }
  )
  
  # the catalogue shoe nearest to the mouse
  hovered <- reactive(
    {
      nearPoints(map_points(), input$map_hover, xvar = "x", yvar = "y", maxpoints = 1, threshold = 8)
    }
  )
  
  output$ex_hover_photo <- renderPlot(
    {
      shoe <- hovered()
      req(nrow(shoe) == 1)
      par(mar = c(1, 1, 3, 1))
      draw(mX[shoe$row, ])
      title(paste("ID", shoe$id, "-", shoe$category), cex.main = 1.4)
    }
  )
  
  output$ex_hover_text <- renderText(
    {
      shoe <- hovered()
      if (nrow(shoe) == 0)
      {
        "No shoe under the mouse."
      }
      else
      {
        paste0("Scores: (", round(shoe$x), ", ", round(shoe$y), ")")
      }
    }
  )
  
  # ---- 3. Eigenshoes ----
  output$ex_eigen_grid <- renderPlot(
    {
      par(mfrow = c(2, 5))
      for (i in 1:10)
      {
        draw_color(pca$rotation[, i], paste0("PC", i, " (", round(100 * variance[i], 1), "%)"))
      }
    }
  )
  
  output$ex_eigen_big <- renderPlot(
    {
      k <- input$pc_pick
      v <- pca$rotation[, k]
      step <- 2 * pca$sdev[k] # 2 standard deviations of the PC k scores
      par(mfrow = c(1, 4))
      draw_color(v, paste0("PC", k, " Loadings"))
      draw(pca$center - step * v)
      title("Average - 2 SD", cex.main = 1.5)
      draw(pca$center)
      title("Average", cex.main = 1.5)
      draw(pca$center + step * v)
      title("Average + 2 SD", cex.main = 1.5
            )    
      }
  )
  
  # ---- 4. Rebuild ----
  output$ex_rebuild <- renderPlot(
    {
      chosen <- input_chosen()
      scores <- scores100()
      list_K <- c(2, 10, K_ex(), 50, 100)
      par(mfrow = c(1, 6), mar = c(1, 1, 4, 1))
      draw(chosen$photo)
      title("Your photo", cex.main = 1.5)
      for (i in list_K)
      {
        rebuild <- pca$center + pca$rotation[, 1:i, drop = FALSE] %*% scores[1:i]
        draw(as.numeric(rebuild))
        title(
          if (i == K_ex())
            paste("Selected K =", i)
          else
            paste("K =", i),
          cex.main = 1.5,
          col.main = if (i == K_ex())
            "#345675"
          else
            "black"
        )      }
    }
  )
  
  output$ex_rebuild_err <- renderPlot(
    {
      difference <- input_chosen()$photo - pca$center
      scores <- scores100()
      # what is left after K PCs: |x - mean|^2 minus the squared scores we keep
      photo_rmse <- sqrt(pmax(sum(difference^2) - cumsum(scores^2), 0) / 4096)
      
      plot(1:100, cat_rmse, type = "l", lwd = 2, col = "grey40",
           ylim = c(0, max(c(cat_rmse, photo_rmse))),
           xlab = "Number of PCs (K)", ylab = "RMSE per pixel (0-255)")
      lines(1:100, photo_rmse, lwd = 2, col = "#2166ac")
      abline(v = K_ex(), col = "red", lty = 2)
      legend("topright", bty = "n", lwd = 2, col = c("grey40", "#2166ac"),
             legend = c("Catalogue average", "Your photo"))
    }
  )
  
  # ---- 5. Choosing K ----
  # Use the precomputed fixed-PCA leave-one-out accuracy
  loo <- reactive(loo_cache)

  k_choice <- reactive(
    {
      a <- loo()
      list(
        k80 = which(cum_var >= 0.80)[1],
        k90 = which(cum_var >= 0.90)[1],
        best_k = a$K[which.max(a$accuracy)],
        best_acc = max(a$accuracy),
        k_small = a$K[which(a$accuracy >= max(a$accuracy) - 0.01)[1]] # smallest K within 1 point of the best
      )
    }
  )
  
  output$ex_scree <- renderPlot(
    {
      plot(1:100, 100 * variance[1:100], type = "h", lwd = 3, col = "grey60", ylim = c(0, 100),
           xlab = "Number of PCs (K)", ylab = "% of variance", main = "Explained variance")
      lines(1:100, 100 * cum_var[1:100], lwd = 2, col = "#2166ac")
      abline(h = c(80, 90), lty = 3, col = "grey40")
      abline(v = K_ex(), col = "red", lty = 2)
      legend("right", bty = "n", lwd = c(3, 2), col = c("grey60", "#2166ac"),
             legend = c("each PC", "cumulative"))
    }
  )
  
  output$ex_err_k <- renderPlot(
    {
      plot(1:100, cat_rmse, type = "l", lwd = 2, col = "grey40",
           xlab = "Number of PCs (K)", ylab = "RMSE per pixel (0-255)", main = "Rebuild error (catalogue)")
      abline(v = K_ex(), col = "red", lty = 2)
    }
  )
  
  output$ex_acc_k <- renderPlot(
    {
      a <- loo()
      choice <- k_choice()
      baseline <- 100 * max(table(csv$category)) / nrow(csv) # always guessing the largest category
      plot(a$K, 100 * a$accuracy, type = "b", pch = 16, col = "#2166ac", lwd = 2,
           ylim = c(min(baseline, 100 * a$accuracy) - 5, 100),
           xlab = "Number of PCs (K)", ylab = "accuracy (%)", main = "Leave-one-out 5-NN accuracy (fixed PCA)")
      abline(h = baseline, lty = 3, col = "grey40")
      abline(v = K_ex(), col = "red", lty = 2)
      points(choice$k_small, 100 * a$accuracy[a$K == choice$k_small], pch = 21, cex = 2.2, lwd = 2, col = "#d95f02")
      legend("bottomright", bty = "n", pch = c(NA, 21), lty = c(3, NA), col = c("grey40", "#d95f02"),
             legend = c("largest category only", "suggested K"))
    }
  )
  
  output$ex_k_summary <- renderUI(
    {
      choice <- k_choice()
      wellPanel(
        h4(paste("Suggested K =", choice$k_small)),
        p(paste0("Explained variance passes 80% at K = ", choice$k80, " and 90% at K = ", choice$k90, ".")),
        p(paste0("Leave-one-out 5-NN accuracy (fixed PCA) is highest at K = ", choice$best_k, " (", round(100 * choice$best_acc, 1),
                 "%). K = ", choice$k_small, " is the smallest K within 1 point of it, so more PCs add",
                 " computation but almost no accuracy.")),
        p("K is chosen with the catalogue only. The final test uses our own shoes, photos the PCA never saw,",
          "so the same data is not used both to choose K and to evaluate the model. PCA is fixed during catalogue leave-one-out 5-NN evaluation.")
      )
    }
  )
  
  #end tab2

  #tab3 by us
  our_current_photos <- reactive({
    if (input$our_mirror) our_mX_mirror else our_mX
  })

  # Reuse one search result per shoe for all outputs.
  our_results <- reactive({
    scores <- if (input$our_mirror) our_scores_mirror else our_scores
    lapply(seq_len(n_our), function(i) search_scores(scores[i, ], input$our_K))
  })

  our_index <- reactive({
    req(input$our_pick)
    match(input$our_pick, our_files)
  })

  our_search <- reactive({ our_results()[[our_index()]] })

  output$our_gallery <- renderPlot({
    
    photos <- our_current_photos()
    
    par(
      mfrow = c(ceiling(n_our / 6), 6),
      mar = c(0.5, 0.5, 2.5, 0.5)
    )
    
    for (i in seq_len(n_our))
    {
      draw(photos[i, ])
      
      title(
        paste(our_name[i], "-", our_category[i]),
        cex.main = 1.6,
        font.main = 2
      )
    }
  })

  output$our_photo <- renderPlot({
    par(mar = c(0, 0, 2, 0))
    draw(our_current_photos()[our_index(), ])
    title(our_files[our_index()])
  })

  output$our_best <- renderPlot({
    best <- our_search()$top5[1]
    par(mar = c(0, 0, 2, 0))
    draw(mX[best, ])
    title(paste("ID", csv$id[best], "-", csv$category[best]))
  })

  output$our_prediction_card <- renderUI({
    
    result <- our_search()
    
    prediction <- result$prediction
    answer <- our_category[our_index()]
    
    if (answer == "Unknown")
    {
      status <- "Not evaluated"
      status_color <- "#888888"
      status_icon <- "question-circle"
    }
    else if (prediction == answer)
    {
      status <- "Correct"
      status_color <- "#419675"
      status_icon <- "check-circle"
    }
    else
    {
      status <- "Incorrect"
      status_color <- "#C76B6B"
      status_icon <- "times-circle"
    }
    
    tags$div(
      style = "
      border:1px solid #ddd;
      border-radius:8px;
      padding:16px;
      background:#fafafa;
    ",
      
      fluidRow(
        
        column(
          4,
          p(
            "Predicted category",
            style = "color:#777; margin-bottom:5px;"
          ),
          h3(
            prediction,
            style = "margin:0; font-weight:600;"
          )
        ),
        
        column(
          4,
          p(
            "Actual category",
            style = "color:#777; margin-bottom:5px;"
          ),
          h3(
            answer,
            style = "margin:0; font-weight:600;"
          )
        ),
        
        column(
          4,
          p(
            "Result",
            style = "color:#777; margin-bottom:5px;"
          ),
          h3(
            icon(status_icon),
            status,
            style = paste0(
              "margin:0; font-weight:600; color:",
              status_color, ";"
            )
          )
        )
        
      )
    )
    
  })

  output$our_top5_cards <- renderUI({
    result <- our_search()
    div(style = "display:grid; grid-template-columns:repeat(5,minmax(0,1fr)); gap:8px;",
        lapply(seq_len(5), function(j) {
          i <- result$top5[j]
          div(style = paste0("text-align:center; padding:6px; border-radius:6px; ",
                     if (j == 1) "border:2px solid #337ab7;" else "border:1px solid #ddd;"),
              strong(paste("#", j)), br(),
              tags$img(src = paste0("pca_catalogue/", basename(files[i])),
                       style = "width:100%; max-width:90px;"), br(),
              strong(csv$category[i]), br(),
              paste("ID", csv$id[i]), br(),
              paste("Distance:", result$table$distance[j]))
        }))
  })

  output$our_match_note <- renderUI({
    result <- our_search()
    votes <- table(result$table$category)
    actual <- our_category[our_index()]
    helpText(
      paste0("Top-5 votes: ", paste(names(votes), votes, sep = " = ", collapse = "; "), "."),
      if (sum(votes == max(votes)) > 1) "Tied categories are resolved by the first category in the vote table." else NULL,
      if (result$prediction != actual) "The winning category differs from the actual label. Pose, background or shape may contribute; the votes alone cannot establish the cause." else "The winning category matches the actual label."
    )
  })

  our_all_table <- reactive({
    prediction <- vapply(our_results(), function(x) x$prediction, character(1))
    data.frame(Photo = our_files, Actual = our_category, Prediction = prediction,
               Result = ifelse(prediction == our_category, "Correct", "Incorrect"))
  })

  output$our_all <- renderUI({
    
    results <- our_all_table()
    
    tags$table(
      class = "table table-striped table-condensed table-hover",
      style = "width:100%;",
      
      tags$thead(
        tags$tr(
          tags$th("Photo"),
          tags$th("Actual"),
          tags$th("Prediction"),
          tags$th("Result")
        )
      ),
      
      tags$tbody(
        lapply(seq_len(nrow(results)), function(i) {
          
          result_color <- if (results$Result[i] == "Correct")
          {
            "#419675"
          }
          else
          {
            "#C76B6B"
          }
          
          tags$tr(
            tags$td(results$Photo[i]),
            tags$td(results$Actual[i]),
            tags$td(results$Prediction[i]),
            tags$td(
              results$Result[i],
              style = paste0(
                "color:", result_color,
                "; font-weight:600;"
              )
            )
          )
        })
      )
    )
  })

  output$our_performance <- renderUI({
    correct <- sum(our_all_table()$Result == "Correct")
    fluidRow(
      column(4, strong("Accuracy"), h3(paste0(round(100 * correct / n_our, 1), "%"))),
      column(4, strong("Correct"), h3(paste(correct, "/", n_our))),
      column(4, strong("Incorrect"), h3(paste(n_our - correct, "/", n_our)))
    )
  })

  output$our_accuracy_plot <- renderPlot({
    correct <- sum(our_all_table()$Result == "Correct")
    pct <- 100 * c(correct, n_our - correct) / n_our
    par(mar = c(0, 0, 0, 0))
    pos <- barplot(matrix(pct, ncol = 1), horiz = TRUE, axes = FALSE,
                   col = c("#6BAF92", "#DF9292"), border = NA, xlim = c(0, 100))
    for (j in 1:2)
      if (pct[j] >= 10) text(sum(pct[seq_len(j)]) - pct[j] / 2, pos,
                              paste0(round(pct[j], 1), "%"))
  })

  our_confusion <- reactive({
    results <- our_all_table()
    cats <- names(cat_cols)
    table(factor(results$Actual, levels = cats), factor(results$Prediction, levels = cats))
  })

  output$our_confusion <- renderPlot({
    cm <- our_confusion()
    cats <- names(cat_cols)
    par(mar = c(5, 5, 1, 1))
    plot(NA, xlim = c(0.5, 4.5), ylim = c(4.5, 0.5), axes = FALSE,
         xlab = "Predicted", ylab = "Actual", xaxs = "i", yaxs = "i")
    for (i in 1:4) for (j in 1:4)
    {
      fill <- if (cm[i, j] == 0) "#f5f5f5" else if (i == j) "#B9DDCC" else "#EBC1C5"
      rect(j - 0.5, i - 0.5, j + 0.5, i + 0.5, col = fill, border = "white")
      text(j, i, cm[i, j])
    }
    axis(1, at = 1:4, labels = cats, las = 2, tick = FALSE, cex.axis = 0.8)
    axis(2, at = 1:4, labels = cats, las = 1, tick = FALSE, cex.axis = 0.8)
  })

  output$our_error_note <- renderUI({
    cm <- our_confusion()
    diag(cm) <- 0
    if (sum(cm) == 0) return(p("No misclassifications at these settings."))
    ij <- which(cm == max(cm), arr.ind = TRUE)
    pairs <- paste(rownames(cm)[ij[, 1]], "as", colnames(cm)[ij[, 2]])
    p(paste0("Most frequent error: ", paste(pairs, collapse = "; "),
             " (", max(cm), " each). This describes errors in our small photo set, not population accuracy."))
  })

  # Use the precomputed external photo accuracy curves
  our_curves <- reactive(our_curve_cache)

  output$our_k_plot <- renderPlot({
    a <- our_curves()
    par(mar = c(4, 4, 1, 1))
    plot(a$K, a$Original, type = "b", pch = 16, col = "#508C9C", lwd = 2,
         ylim = c(0, 100), xlab = "Number of PCs (K)", ylab = "Accuracy (%)")
    lines(a$K, a$Mirrored, type = "b", pch = 17, col = "#9276B4", lwd = 2)
    abline(v = input$our_K, lty = 2, col = "grey50")
    legend("topright", c("Original", "Mirrored"), col = c("#508C9C", "#9276B4"),
           pch = c(16, 17), lty = 1, bty = "n")
  })

  our_mirror_compare <- reactive({
    current <- sum(our_all_table()$Result == "Correct")
    other <- if (input$our_mirror) our_scores else our_scores_mirror
    pred <- vapply(seq_len(n_our), function(i)
      search_scores(other[i, ], input$our_K)$prediction, character(1))
    other_correct <- sum(pred == our_category)
    counts <- if (input$our_mirror) c(other_correct, current) else c(current, other_correct)
    setNames(100 * counts / n_our, c("Original", "Mirrored"))
  })

  output$our_mirror_plot <- renderPlot({
    a <- our_mirror_compare()
    par(mar = c(4, 4, 1, 1))
    pos <- barplot(a, col = c("#508C9C", "#9276B4"), border = NA,
                   ylim = c(0, 110), ylab = "Accuracy (%)")
    text(pos, a + 4, paste0(round(a, 1), "%"))
  })

  output$our_mirror_summary <- renderText({
    a <- our_mirror_compare()
    paste0("K = ", input$our_K, ": mirroring changes accuracy by ",
           round(a[2] - a[1], 1), " percentage points on our ", n_our, " photos.")
  })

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
      barplot(values, names.arg = result$group, col = "#587C9C",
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
      plot(0:23, total1, type = "b", lty = 1, lwd = 2, col = "#587C9C", ylim = range(c(total1, total2)),
        xlab = "Hour", ylab = "Number of rentals")
      lines(0:23, total2, type = "b", lty = 2, lwd = 2, col = "#C76B6B")
      legend("topleft",
        legend = c(as.character(input$compare_date1), as.character(input$compare_date2)),
        lty = c(1, 2), lwd = 2, col = c("#587C9C", "#C76B6B"))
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
      plot(0:23, mean_week, type = "b", lty = 1, lwd = 2, col = "#587C9C", ylim = range(c(mean_week, mean_end)),
        xlab = "Hour", ylab = "Average rentals in one day", main = "Rentals by hour: weekday vs weekend")
      lines(0:23, mean_end, type = "b", lty = 2, lwd = 2, col = "#C76B6B")
      legend("topleft", legend = c("Weekday (Mon-Fri)", "Weekend (Sat-Sun)"),
        lty = c(1, 2), lwd = 2, col = c("#587C9C", "#C76B6B"))
    }
  )

  output$bike_air_month_plot <- renderPlot(
    {
      month_pm25 <- tapply(bike_air$pm25, bike_air$month, mean) # 12 means, January to December
      month_rentals <- tapply(bike_air$rental_count, bike_air$month, mean)
      par(mar = c(5, 5, 3, 5)) # space on the right for the second axis
      # 1. bikes, with the axis on the left
      plot(1:12, month_rentals, type = "b", pch = 16, lwd = 2, col = "#587C9C",
        ylim = c(min(month_rentals), max(month_rentals) * 1.15), # space at the top for the legend
        xaxt = "n", xlab = "Month", ylab = "Mean rentals in one day",
        main = "Bikes and PM2.5, month by month (2020-2025)")
      axis(1, at = 1:12, labels = month.abb) # Jan, Feb, ... instead of 1, 2, ...
      # 2. PM2.5 on the same graph, with its own axis on the right
      par(new = TRUE) # the next plot is drawn on top of the first one
      plot(1:12, month_pm25, type = "b", pch = 16, lwd = 2, col = "#C76B6B",
        ylim = c(min(month_pm25), max(month_pm25) * 1.15), axes = FALSE, xlab = "", ylab = "")
      axis(4) # axis on the right side
      mtext("Mean PM2.5 (µg/m³)", side = 4, line = 3) # name of the right axis
      legend("top", legend = c("Bike rentals (left axis)", "PM2.5 (right axis)"), col = c("#587C9C", "#C76B6B"),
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
      plot(x, y, pch = 16, col = adjustcolor("#587C9C", 0.3), xlab = x_name, ylab = y_name,
        main = paste("Slope =", round(slope), "rentals per 1 µg/m³ of PM2.5"))
      abline(model, col = "#C76B6B", lwd = 3) # draw the regression line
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
      colors <- colorRampPalette(c("#B8CFE3", "#345675"))(length(years)) # light = 2020, dark = 2025
      plot(1:12, mean_all, type = "l", lwd = 3, col = "black", ylim = c(min(values), max(values) * 1.3),
        xaxt = "n", xlab = "Month", ylab = pollutant_name(input$d2_pollutant),
        main = paste("Monthly mean of", pollutant_name(input$d2_pollutant)))
      axis(1, at = 1:12, labels = month.abb) # Jan, Feb, ... instead of 1, 2, ...
      for (i in 1:length(years))
      {
        lines(1:12, values[i, ], col = colors[i], lwd = 1.5)
      }
      legend("top", legend = c("Mean", years), col = c("black", colors), lwd = c(3, rep(1.5, length(years))),
        horiz = TRUE, bty = "n", cex = 0.9)
    }
  )

  output$d2_weekday_plot <- renderPlot(
    {
      daily <- air_daily(input$d2_pollutant)
      values <- mean_by(daily, "day", 1:7) # Monday to Sunday
      barplot(values, names.arg = week_days, col = c(rep("#587C9C", 5), "#C76B6B", "#C76B6B"),
        ylab = pollutant_name(input$d2_pollutant),
        main = paste("Mean of", pollutant_name(input$d2_pollutant), "by day of the week"))
    }
  )

  output$d2_station_plot <- renderPlot(
    {
      means <- air_station_means[[input$d2_pollutant]]
      o <- order(means) # from the cleanest to the most polluted
      colors <- ifelse(air$road[o], "#C76B6B", "#587C9C") # pink for the road stations
      par(mar = c(5, 13, 3, 1)) # big left margin for the station names
      barplot(means[o], names.arg = air$name[o], horiz = TRUE, las = 1, col = colors, cex.names = 0.85,
        xlab = pollutant_name(input$d2_pollutant),
        main = paste("Mean of", pollutant_name(input$d2_pollutant), "by station, 2020-2025"))
      legend("bottomright", legend = c("Next to a big road", "Other station"), fill = c("#C76B6B", "#587C9C"))
    }
  )

  output$d2_correlation <- renderTable(
    {
      r <- air_station_cor[[input$d2_pollutant]]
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
  
  output$d2_station_heatmap <- renderPlot(
    {
      r <- air_station_cor[[input$d2_pollutant]]

      rownames(r) <- air$name
      colnames(r) <- air$name
      
      colors <- colorRampPalette(
        c("#B2182B", "white", "#2166AC")
      )(100)
      
      heatmap(
        r,
        Rowv = NA,
        Colv = NA,
        scale = "none",
        symm = TRUE,
        col = colors,
        breaks = seq(-1, 1, length.out = 101),
        margins = c(11, 11),
        cexRow = 0.65,
        cexCol = 0.65,
        main = paste(
          "Station correlations:",
          pollutant_name(input$d2_pollutant)
        )
      )
    }
  )
  
  output$d2_pollutant_heatmap <- renderPlot(
    {
      r <- air_pollutant_cor
      
      labels <- c(
        "PM2.5", "PM10", "NO2",
        "O3", "CO", "SO2"
      )
      
      colors <- colorRampPalette(
        c("#B2182B", "white", "#2166AC")
      )(100)
      
      par(mar = c(5, 5, 3, 2))
      
      image(
        1:6, 1:6,
        r[, 6:1],
        col = colors,
        zlim = c(-1, 1),
        axes = FALSE,
        xlab = "",
        ylab = "",
        main = "Pollutant correlations",
        asp = 1
      )
      
      axis(1, at = 1:6, labels = labels)
      axis(2, at = 1:6, labels = rev(labels), las = 1)
      
      for (i in 1:6)
      {
        for (j in 1:6)
        {
          text(
            i, 7 - j,
            round(r[i, j], 2),
            col = ifelse(abs(r[i, j]) > 0.6,
                         "white", "black"),
            cex = 1.2
          )
        }
      }
      
      mtext(
        paste("Common dates:", air_common_days),
        side = 1,
        line = 3
      )
    }
  )

  #end tab5



  # AI use, reflections and contributions
  output$ai_table <- renderTable(data.frame(
    Tab = c(
      "PCA",
      "Data 1",
      "Data 2",
      "Streamlit"
    ),
    
    `What AI did` = c(
      "AI helped us write, review and debug the PCA code, improve the layout, image preprocessing, matching functions and visualizations. It also helped us improve computational efficiency.",
      
      "AI helped us brainstorm, wrote part of the code, and we questioned it about our choices to check if we had forgotten something. It also reviewed the code and explained errors.",
      
      "AI helped us brainstorm, wrote part of the code, and we questioned it about our choices to see if we had missed anything.",
      
      "AI translated our R Shiny app into Streamlit, as asked, and helped us deploy the app."
    ),
    
    `What we did` = c(
      "We chose the structure and content of the PCA tab, photographed and labelled our own shoes, tested the matching and prediction results, and checked the PCA visualizations and explanations. We also tested the app and improved its usability.",
      
      "We chose the questions we wanted to answer (weekday vs weekend, bikes vs PM2.5 with control for season), wrote part of the code, checked every plot with the data and wrote the conclusions.",
      
      "We chose the questions and the direction of the analysis (time and location of pollution), so we could link it to Data 1. We also wrote part of the code, checked the results and interpreted them.",
      
      "We ran both apps, compared them tab by tab, fixed the differences and deployed the app."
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
      "I used AI mostly for brainstorming and to question our choices on Data 1 and Data 2, to see if we had forgotten something. It also wrote part of the code, reviewed it, explained errors I did not understand and helped us deploy the app. But we decided ourselves which questions to answer and which direction to take with Data 2, so we could link it to Data 1. AI was not always right. Some of its critiques were not justified, and it often made things more complicated than needed. AI is good for short tasks, but it has trouble keeping the long-term goal in mind. It sometimes proposed code that worked but did not help us reach our goal, which was to link Data 2 to Data 1. So I learned to keep the final goal in mind myself and to check that each suggestion really helps.",
      
      "AI helped me find minor errors and typos that were difficult to spot. When we made the summary file of the bike usage data, AI also showed us how to check for changes we should not have made, such as adding 9 hours to every timestamp because of the difference between KST and UTC. However, AI also made mistakes. When it explained the scatter plot (score map) in the 'Explain PCA' tab, it told me that the best match can look farther away in the graph than it really is, but it was actually the opposite. This taught me that AI explanations can sound convincing even when they are wrong, so I now check its answers against the actual graph or data before I use them.",
      
      "I used AI for brainstorming, data preprocessing, statistical analysis, coding and improving the Shiny app. It was especially helpful when I worked with high-dimensional image data and tried to reduce the loading time of the app. It also helped me understand unfamiliar code, find errors and consider different ways to visualize the results.

However, AI sometimes misunderstood our existing code, suggested unnecessarily complicated solutions or gave interpretations that were not fully supported by the data. While working with satellite images, I also found that some images were completely black and needed to be excluded before further analysis. Through this project, I learned that checking data quality and understanding the analytical process are more important than simply generating code with AI. I also learned that I should not accept every suggestion from AI but decide whether it is actually useful for our project.",
      
      "I used AI for brainstorming, coding, reviewing errors and improving the Shiny app. It helped me understand unfamiliar code and simplify CSS styling. I also used online resources to learn how CSS and Shiny styling work.

However, AI sometimes misunderstood our existing code, changed more than I asked or suggested unnecessarily complicated solutions. I learned that AI suggestions should not be accepted without checking. It is important to understand the code, test the results myself and make sure that every change supports the actual goals of our project."
    )
  ))

  output$ai_contribution <- renderTable(data.frame(
    Member = c(
      "Alex Arnaud BARRIOL",
      "Gayeon Seo",
      "Yunseo Yang",
      "Khairullina, Afina"
    ),
    Contribution = c(
      "At the beginning, we brainstormed with the whole team to choose the dataset, the questions we wanted to answer and the direction of every tab. Then we split the work. I worked with Afina on Data 1, Data 2 and the deployment. We worked together in calls, we wrote and reviewed the code together, chose the plots and discussed the results. We worked mostly on Data 1 (Explore, Weekday vs weekend, Pollution, Conclusion) and a bit on Data 2. We also deployed the app together.",
      "I reorganized Explain PCA into five sub-tabs. I added an interactive score map, a closer view of each eigenshoe, and a comparison of explained variance, rebuild error and leave-one-out accuracy to suggest K. I saved the PCA results as .rds files instead of recomputing them at every start to make the app faster. I wrote the CSS for the app's design. 
I also tried a PCA analysis of the satellite images. I subtracted the average image of the same month from each image to compare each day with its usual month. This showed a moderate relationship with PM2.5 and bike rentals, but we left it out of the final app because the criteria for judging and processing the data were not clear enough.",
      "At the beginning, we brainstormed together to choose the datasets, research questions and direction of the project. After splitting the work, I mainly worked on improving the three PCA sub-tabs in the Shiny app. I improved the shoe search, PCA visualizations, prediction results and performance analysis.

In addition, I preprocessed satellite images, extracted image features such as brightness, contrast and RGB values, and performed PCA. I also conducted correlation and regression analyses to explore the relationships between satellite images, air pollution and bike rentals while controlling for season. Although we decided not to include the satellite analysis in the final app, it was part of our exploratory analysis.

Finally, I worked on reducing the loading time by storing precomputed results.",
      "At the beginning, we brainstormed together to choose the dataset, research questions and direction of the project. After splitting the work, I mainly worked with Alex on Data 1, Data 2 and deployment. I contributed to the analysis, coding, selecting plots, checking results and discussing conclusions.

In addition, I was responsible for the overall design of the Shiny app. I created the CSS file, replaced inline styles with CSS classes, styled all tabs (Explore, Weekday vs. Weekend, Pollution, PCA, Data 2 and AI), chose the colours, cards and layout, and tested the design to make sure the functionality remained unchanged."
    )
  ), striped = TRUE, width = "100%")
}

shinyApp(ui, server)
