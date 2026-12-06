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

# beginning of our code for the PCA Explorer (computed once, when the app starts)
cat_cols <- c(Boots = "#F4A3A8", Sandals = "#A8C66C", Shoes = "#74C9D4", Slippers = "#C9A0F5")

variance <- pca$sdev^2 / sum(pca$sdev^2)
cum_var <- cumsum(variance)

# Average rebuild error
n_shoes <- nrow(mX)
remaining <- sum(pca$sdev^2) - cumsum(pca$sdev^2)
cat_rmse <- sqrt(pmax(remaining[1:100], 0) * (n_shoes - 1) / n_shoes / 4096)

# Leave-one-out 5-NN accuracy (fixed PCA)
Ks_loo <- c(1, 2, 3, 5, 10, 15, 20, 30, 40, 50, 70, 100)
loo_cache <- NULL

loo_accuracy <- function(K)
{
  S <- pca$x[, 1:K, drop = FALSE]
  sq <- rowSums(S^2)
  D <- outer(sq, sq, "+") - 2 * tcrossprod(S)
  diag(D) <- Inf
  
  prediction <- apply(
    D, 1,
    function(d)
      names(which.max(table(csv$category[order(d)[1:5]])))
  )
  
  mean(prediction == csv$category)
}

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

our_files <- list.files("our_shoes", pattern = "\\.(jpg|jpeg|png)$", ignore.case = TRUE)
n_our <- length(our_files)
if (n_our == 0) stop("No photos found in our_shoes/")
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
# Project each photo only once for each orientation.
our_scores <- sweep(our_mX, 2, pca$center, "-") %*% pca$rotation[, 1:100]
our_scores_mirror <- sweep(our_mX_mirror, 2, pca$center, "-") %*% pca$rotation[, 1:100]
our_K_grid <- c(1, 2, 3, 5, 10, 15, 20, 30, 40, 50, 70, 100)
our_curve_cache <- NULL

# Accuracy across K: reuse cumulative squared distances for each photo.
our_accuracy_curve <- function(scores)
{
  correct <- numeric(length(our_K_grid))
  for (i in seq_len(n_our))
  {
    d2 <- numeric(nrow(csv))
    for (k in 1:max(our_K_grid))
    {
      d2 <- d2 + (pca$x[, k] - scores[i, k])^2
      if (k %in% our_K_grid)
      {
        top <- order(d2)[1:5]
        pred <- names(which.max(table(csv$category[top])))
        j <- match(k, our_K_grid)
        correct[j] <- correct[j] + (pred == our_category[i])
      }
    }
  }
  100 * correct / n_our
}

# end of the code for tab3

ui <- navbarPage("TinyData",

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
            plotOutput("ex_photo", height = "260px"),
            h4("The K scores of your photo and of its best match"),
            p("The search compares these numbers instead of the 4,096 pixels."),
            plotOutput("ex_scores", height = "300px")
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
            plotOutput("ex_eigen_grid", height = "330px"),
            hr(),
            sliderInput("pc_pick", "Look closer at one PC", 1, 50, 1, width = "420px"),
            p("Average shoe moved by −2 and +2 standard deviations along this PC: what changes when only this score changes."),
            plotOutput("ex_eigen_big", height = "280px"),
            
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
                       
                       helpText(
                         "The prediction is based on the most common category among the five closest matches."
                       ),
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
                    helpText(
                      "Rows represent actual categories and columns represent predicted categories.",
                      "Green diagonal cells show correct predictions, while red off-diagonal cells show incorrect predictions.",
                      "Grey cells indicate zero observations."
                    ),                  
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
      step <- 2 * pca$sdev[k]
      
      par(mfrow = c(1, 4))
      
      draw_color(v, paste0("PC", k, " Loadings"))
      
      draw(pca$center - step * v)
      title("Average - 2 SD", cex.main = 1.5)
      
      draw(pca$center)
      title("Average", cex.main = 1.5)
      
      draw(pca$center + step * v)
      title("Average + 2 SD", cex.main = 1.5)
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
        rebuild <- pca$center + 
          pca$rotation[, 1:i, drop = FALSE] %*% scores[1:i]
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
  # leave-one-out accuracy, computed only the first time it is needed, then kept for every user
  loo <- reactive(
    {
      if (is.null(loo_cache))
      {
        accuracy <- numeric(length(Ks_loo))
        withProgress(message = "Leave-one-out 5-NN accuracy (fixed PCA)", value = 0,
                     {
                       for (j in seq_along(Ks_loo))
                       {
                         accuracy[j] <- loo_accuracy(Ks_loo[j])
                         incProgress(1 / length(Ks_loo), detail = paste("K =", Ks_loo[j]))
                       }
                     }
        )
        loo_cache <<- data.frame(K = Ks_loo, accuracy = accuracy)
      }
      loo_cache
    }
  )
  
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
    par(mar = c(0, 0, 0, 0))
    draw(our_current_photos()[our_index(), ])
  })

  output$our_best <- renderPlot({
    best <- our_search()$top5[1]
    par(mar = c(0, 0, 2, 0))
    draw(mX[best, ])
    title(paste("ID", csv$id[best], "-", csv$category[best]))
  })

  output$our_prediction_card <- renderUI({
    
    pred <- our_search()$prediction
    actual <- our_category[our_index()]
    ok <- pred == actual
    
    status <- if (ok) "Correct" else "Incorrect"
    status_color <- if (ok) "#419675" else "#C76B6B"
    status_icon <- if (ok) "check-circle" else "times-circle"
    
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
            pred,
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
            actual,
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
      paste0(
        "Top-5 votes: ",
        paste(names(votes), votes,
              sep = " = ", collapse = "; "),
        ". ",
        
        if (sum(votes == max(votes)) > 1)
          "Categories with the same highest vote count are resolved by the first category in the vote table. "
        else
          "",
        
        if (result$prediction != actual)
          "The predicted category differs from the actual label. Pose, background or shape may contribute."
        else
          "The predicted category matches the actual label."
      )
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

  our_curves <- reactive({
    if (is.null(our_curve_cache))
    {
      our_curve_cache <<- data.frame(K = our_K_grid,
        Original = our_accuracy_curve(our_scores),
        Mirrored = our_accuracy_curve(our_scores_mirror))
    }
    our_curve_cache
  })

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
}

shinyApp(ui, server)
