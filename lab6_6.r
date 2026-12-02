Sys.setenv(LANGUAGE="en")
install.packages("jsonlite")
library(jsonlite)
install.packages("randomForest")
library(randomForest)

restaurants=read.csv("CS438_buffet_team_project_demo/data/restaurants.csv")
restaurants$buffet=factor(restaurants$buffet,levels=c("No flag","Flagged"))
restaurants$cuisine=factor(restaurants$cuisine)
restaurants$price_tier=factor(ifelse(is.na(restaurants$price),"Unknown",as.character(restaurants$price)))
restaurants$log_reviews=log1p(restaurants$review_count)

# Split the training and test data
set.seed(438)
train=sample(1:nrow(restaurants),floor(0.8*nrow(restaurants)))
train_data=restaurants[train,]
test_data=restaurants[-train,]

# Group the cities
cities=names(sort(table(train_data$city),decreasing=TRUE))[1:10]
train_data$city_group=factor(ifelse(train_data$city %in% cities,train_data$city,"Other"),levels=c(cities,"Other"))
test_data$city_group=factor(ifelse(test_data$city %in% cities,test_data$city,"Other"),levels=c(cities,"Other"))

#restaurant <- stream_in(file("yelp_academic_dataset_business.json"))
#restaurant$isBuffet <- grepl("buffet", restaurant$categories)

#restaurant$cuisine <- "NA"
#restaurant$cuisine[grepl("Mexican|mexican|mexico|spanish|Spanish", restaurant$categories)] <- "Mexican"
#restaurant$cuisine[grepl("Italian|italian|italy", restaurant$categories)] <- "Italian"



library(shiny)
library(bslib)

# Serve the images folder and list the pictures for the summary gallery
addResourcePath("images", "images")
image_files <- list.files("images", pattern = "\\.(jpe?g|png|webp|gif)$", ignore.case = TRUE)
buffet_theme <- bs_theme(
  version = 5,
  bootswatch = "flatly",
  primary = "#d9480f",
  secondary = "#495057",
  base_font = font_google("Inter", local = FALSE),
  heading_font = font_google("Poppins", local = FALSE)
)

# Header card shown above each model: which model, what it predicts, and from what
model_header <- function(title, model, predicts, inputs, note = NULL) {
  card(
    class = "model-header border-0 shadow-sm",
    card_header(
      class = "model-header-title",
      span(class = "me-2", "\U0001F4CA"),
      title
    ),
    card_body(
      tags$dl(
        class = "row mb-0",
        tags$dt(class = "col-sm-3", "Model"),
        tags$dd(class = "col-sm-9", span(class = "badge bg-primary", model)),
        tags$dt(class = "col-sm-3", "Predicting"),
        tags$dd(class = "col-sm-9", predicts),
        tags$dt(class = "col-sm-3", "Using"),
        tags$dd(class = "col-sm-9", inputs),
        if (!is.null(note)) tagList(
          tags$dt(class = "col-sm-3", "Note"),
          tags$dd(class = "col-sm-9 text-muted mb-0", note)
        )
      )
    )
  )
}

# Wrap a model's output in a card
output_card <- function(...) {
  card(class = "border-0 shadow-sm", card_body(...))
}

# Define UI for the application
ui <- fluidPage(
    id = "main_page",
    theme = buffet_theme,
    tags$style(HTML("
    body { background-color: #f6f7f9; }
    .app-title {
      background: linear-gradient(135deg, #d9480f, #f59f00);
      color: white;
      padding: 1.5rem 2rem;
      border-radius: 0 0 1rem 1rem;
      margin: 0 -15px 1.5rem -15px;
      box-shadow: 0 4px 12px rgba(0,0,0,.15);
    }
    .app-title h1 { margin: 0; font-weight: 700; color: white; }
    .app-title p { margin: .25rem 0 0; opacity: .9; }
    .image-gallery {
      display: grid;
      grid-template-columns: repeat(auto-fit, minmax(220px, 1fr));
      gap: 1rem;
      margin-top: 1rem;
    }
    .gallery-item {
      aspect-ratio: 4 / 3;
      overflow: hidden;
      border-radius: .75rem;
      box-shadow: 0 2px 8px rgba(0,0,0,.15);
    }
    .gallery-item img { width: 100%; height: 100%; object-fit: cover; display: block; }
    .model-header { border-left: 6px solid #d9480f !important; }
    .model-header-title { font-weight: 600; font-size: 1.15rem; background: #fff4e6; }
    .well, .sidebar-card { border: 0; box-shadow: 0 1px 4px rgba(0,0,0,.1); border-radius: .75rem; }
    .nav-pills { flex-direction: column; flex-wrap: nowrap; gap: .25rem; }
    .nav-pills .nav-link, .nav-pills > li > a { border-radius: .5rem; font-weight: 500; }
    pre {
      white-space: pre-wrap;
      overflow-wrap: anywhere;
      background: #fbfbfc;
      border: 1px solid #e9ecef;
      border-radius: .5rem;
      font-size: .8rem;
      max-height: 600px;
      overflow-y: auto;
    }
    ")),
    # Application title
    div(class = "app-title",
        h1("\U0001F37D To Buffet or Not to Buffet"),
        p("Do buffets give you more bang for your buck than a la carte?")
    ),

    # Sidebar with a slider input for number of bins 
    sidebarLayout(
        sidebarPanel(
            width = 2,
            navset_pill_list(
              id = "active_tab",
              well = FALSE,
              widths = c(12, 12),
              nav_panel("Summary", value = "summary"),
              #stars lm from features
              nav_panel("Stars", value = "plot"),
              #ratio of open buffets vs open restaurants
              nav_panel("Open", value = "plot2"),
              #average rating by buffet or not
              nav_panel("Ratings", value = "plot3"),
              #k-means clustering (2)
              nav_panel("Cluster", value = "plot4"),
              #Random forest for cuisine
              nav_panel("Cuisine", value = "plot5")
            ),
            conditionalPanel(
            condition = "input.active_tab == 'plot2'"
            
            ),
            conditionalPanel(
            condition = "input.active_tab == 'plot3'"
            ),
            conditionalPanel(
            condition = "input.active_tab == 'plot4'"
            ),
            conditionalPanel(
            condition = "input.active_tab == 'plot5'",
            textInput("text", "Cuisine", placeholder = "e.g. American")
            )
        ),
        # Show a plot of the generated distribution
        mainPanel(
        width = 10,
        conditionalPanel(
          condition = "input.active_tab == 'summary'",
          card(
            class = "border-0 shadow-sm",
            card_header(class = "model-header-title", "About this project"),
            card_body(
              h3("To Buffet or Not to Buffet"),
              p(em("that is the question. Whether tis nobler of the mind to eat at a buffet or a la carte")),
              p("This project compares normal restaurants and buffet restaurants to see which one gives you a better bang for your buck."),
              p("Use the tabs on the left to explore each model. Every tab starts with a header that says which model is used and what it predicts.")
            )
          ),
          div(
            class = "image-gallery",
            lapply(image_files, function(f) {
              div(class = "gallery-item", tags$img(src = paste0("images/", f), alt = tools::file_path_sans_ext(f)))
            })
          )
          ),
        conditionalPanel(
          condition = "input.active_tab == 'plot'",
          model_header(
            "Stars: what drives a restaurant's rating?",
            "Linear regression (lm)",
            "Yelp star rating (1-5) of a restaurant",
            "Buffet flag, cuisine, city group (top 10 cities + Other), price tier, and log(review count)",
            "Trained on a random 80% of restaurants. Positive coefficients mean higher predicted stars."
          ),
          output_card(verbatimTextOutput("plot"))
        ),
        conditionalPanel(
          condition = "input.active_tab == 'plot2'",
          model_header(
            "Open: is the restaurant still in business?",
            "Logistic regression (glm, binomial)",
            "Probability that a restaurant is still open (is_open = 1)",
            "Buffet flag, cuisine, city group, price tier, stars, and log(review count)",
            "Coefficients are log-odds: positive values mean a higher chance of being open."
          ),
          output_card(verbatimTextOutput("plot2"))
        ), 
        conditionalPanel(
          condition = "input.active_tab == 'plot3'",
          model_header(
            "Ratings: buffet vs. regular restaurants",
            "Boxplot comparison (descriptive, not a fitted model)",
            "Nothing is predicted; it compares the distribution of Yelp stars between groups",
            "Yelp stars grouped by buffet flag"
          ),
          output_card(plotOutput("plot3"))
        ),
        conditionalPanel(
          condition = "input.active_tab == 'plot4'",
          model_header(
            "Cluster: do buffets group together?",
            "K-means clustering (k = 2, unsupervised)",
            "No target variable; it splits restaurants into 2 clusters to see if they separate buffets from non-buffets",
            "log(review count), price tier, and buffet flag on a sample of 100 buffets + 100 regular restaurants",
            "Output shows a summary of each cluster."
          ),
          output_card(verbatimTextOutput("plot4"))
        ),
        conditionalPanel(
          condition = "input.active_tab == 'plot5'",
          model_header(
            "Cuisine: ratings within one cuisine",
            "Linear regression (lm), fit separately for the chosen cuisine",
            "Yelp star rating (1-5) for restaurants of the selected cuisine",
            "Buffet flag, price tier, and log(review count)",
            "Type a cuisine name (e.g. American) in the box on the left."
          ),
          output_card(verbatimTextOutput("plot5"))
        )
        )
)
)

# Define server logic required to draw a histogram
server <- function(input, output, session) {
  
    output$cuisinePlot <- renderText({
	mycuisine <- input$text
     paste("Number of restuarants with this cuisine: ", sum(grepl(mycuisine, restaurant$categories)))
  })

  output$plot <- renderPrint({
    # Create the linear regression model stars from features
    lm.fit=lm(stars~buffet+cuisine+city_group+price_tier+log_reviews,data=train_data)
    lm.pred=predict(lm.fit,newdata=test_data)
    mean.pred=rep(mean(train_data$stars),nrow(test_data))
    
    print(summary(lm.fit))
    
  })
  output$plot2 <- renderPrint({
    #logistic open
    glm.fits=glm(is_open~buffet+cuisine+city_group+price_tier+stars+log_reviews,data=train_data,family=binomial)
    glm.probs=predict(glm.fits,newdata=test_data,type="response")
    glm.pred=ifelse(glm.probs>=0.5,1,0)
    open.pred=rep(as.integer(mean(train_data$is_open)>=0.5),nrow(test_data))
    print(summary(glm.fits))
  })
  output$plot3 <- renderPlot({
    restaurant_labels=c("Regular restaurants","Buffet restaurants")
    par(mfrow=c(1,1),mar=c(6.1,4.1,4.1,2.1))
    boxplot(stars~buffet,data=restaurants,names=restaurant_labels,
            main="Customer ratings: regular vs. buffet restaurants",
            xlab="Restaurant type",ylab="Yelp rating (stars)",ylim=c(1,5))
    mtext("Regular = no buffet/AYCE label found; buffet includes all-you-can-eat.",
          side=1,line=4.3,cex=0.75)
    
  })
  output$plot4 <- renderPrint({
    #How similar are buffet restaurants? If we divide the dataset into 2
    #does it separate buffet vs non buffet or by something else like cuisine
    buffets <- restaurants[restaurants$buffet == "Flagged", ]
    not_buffet <- restaurants[restaurants$buffet == "No flag", ]
    
    buffets_sample <- buffets[sample(nrow(buffets), 100), ]
    not_buffet_sample <- not_buffet[sample(nrow(not_buffet), 100), ]
    
    mix <- rbind(buffets_sample, not_buffet_sample)
    features <- mix[c("log_reviews", "price_tier")]
    features$log_reviews[is.na(features$log_reviews)] <- 0
    features$price_tier[is.na(features$price_tier)] <- "Unknown"
    
    features$price_tier <- as.character(features$price_tier)
    
    features$price_tier[features$price_tier == "Unknown"] <- "0"
    features$price_tier[features$price_tier == "$"] <- "1"
    features$price_tier[features$price_tier == "$$"] <- "2"
    features$price_tier[features$price_tier == "$$$"] <- "3"
    features$price_tier[features$price_tier == "$$$$"] <- "4"
    
    features$isBuffet <- 0
    features$isBuffet[mix$buffet == "Flagged"] <- 1
    km <- kmeans(features, 2, iter.max = 10)
    #sample 100 from each cluster
    c1 <- mix[km$cluster == 1, ]
    c2 <- mix[km$cluster == 2, ]
    sample_c1 <- c1
    sample_c2 <- c2
    #sample_c1 <- c1[sample(nrow(c1), size = 100, replace = FALSE), ]
    #sample_c2 <- c2[sample(nrow(c2), size = 100, replace = FALSE), ]
    cat("Cluster 1:\n")
    print(summary(sample_c1))
    cat("\nCluster 2:\n")
    print(summary(sample_c2))
  })
  output$plot5 <- renderPrint({
    #linear regression based on cuisine feature
    mycuisine <- input$text
    if (!nzchar(mycuisine)) {
      cat("Enter a cuisine in the box on the left to fit the model.\n")
      return(invisible())
    }
    plot5data <- droplevels(restaurants[restaurants$cuisine == mycuisine, ])
    if (nrow(plot5data) < 10) {
      cat("Not enough restaurants found for cuisine '", mycuisine, "'.\n", sep = "")
      return(invisible())
    }
    lm.fit=lm(stars~buffet+price_tier+log_reviews,data=plot5data)
    cat("Cuisine:", mycuisine, "(", nrow(plot5data), "restaurants )\n")
    print(summary(lm.fit))
    
  })

}
# Run the application 
shinyApp(ui = ui, server = server)





