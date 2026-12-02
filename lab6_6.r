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

# Define UI for application that draws a histogram
ui <- fluidPage(
    id = "main_page",
    tags$style(HTML("
    pre {
    white-space: pre-wrap;
    overflow-wrap: anywhere;
    }
    ")),
    # Application title
    titlePanel("To Buffet or Not to Buffet"),

    # Sidebar with a slider input for number of bins 
    sidebarLayout(
        sidebarPanel(
            navset_card_underline(
              id = "active_tab",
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
            textInput("text", "")
            )
        ),
        # Show a plot of the generated distribution
        mainPanel(
        conditionalPanel(
          condition = "input.active_tab == 'summary'",
          h1("To Buffet or Not to Buffet"),
          p("that is the question. Whether tis nobler of the mind to eat at a buffet or a la carte"),
          br(),
          p("This project compares normal restaurants and buffet restaurants to see which one gives you a better bang for your buck")
          ),
        conditionalPanel(
          condition = "input.active_tab == 'plot'",
          verbatimTextOutput("plot")
          
        ),
        conditionalPanel(
          condition = "input.active_tab == 'plot2'",
          verbatimTextOutput("plot2")
        ), 
        conditionalPanel(
          condition = "input.active_tab == 'plot3'",
          plotOutput("plot3")
        ),
        conditionalPanel(
          condition = "input.active_tab == 'plot4'",
          verbatimTextOutput("plot4")
        ),
        conditionalPanel(
          condition = "input.active_tab == 'plot5'",
          verbatimTextOutput("plot5")
        ),
        )
)
)

# Define server logic required to draw a histogram
server <- function(input, output) {
  
    output$cuisinePlot <- renderText({
	mycuisine <- input$text
     paste("Number of restuarants with this cuisine: ", sum(grepl(mycuisine, restaurant$categories)))
  })

  output$plot <- renderPrint({
    # Create the linear regression model stars from features
    lm.fit=lm(stars~buffet+cuisine+city_group+price_tier+log_reviews,data=train_data)
    lm.pred=predict(lm.fit,newdata=test_data)
    mean.pred=rep(mean(train_data$stars),nrow(test_data))
    
    printout <- capture.output({
    summary(lm.fit)
    })
    paste(printout)
    
  })
  output$plot2 <- renderPrint({
    #logistic open
    glm.fits=glm(is_open~buffet+cuisine+city_group+price_tier+stars+log_reviews,data=train_data,family=binomial)
    glm.probs=predict(glm.fits,newdata=test_data,type="response")
    glm.pred=ifelse(glm.probs>=0.5,1,0)
    open.pred=rep(as.integer(mean(train_data$is_open)>=0.5),nrow(test_data))
    printout2 <- capture.output({
    summary(glm.fits)
    })
    paste(printout2)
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
    my_out <- capture.output({
      cat("Summary1: \n")
      print(summary(sample_c1))
      cat("Summary2: \n")
      print(summary(sample_c2))
      })
    paste(my_out)
  })
  output$plot5 <- renderPrint({
    #linear regression based on cuisine feature
    mycuisine <- input$text
    plot5data <- restaurants[restaurants$cuisine == mycuisine, ]
    lm.fit=lm(stars~buffet+price_tier+log_reviews,data=plot5data)
    lm.pred=predict(lm.fit,newdata=test_data)
    mean.pred=rep(mean(train_data$stars),nrow(test_data))
    
    my_out2 <- capture.output({
    cat("Summary1: \n")
    print(summary(lm.fit))
    })
    paste(my_out2)
    
  })

}
# Run the application 
shinyApp(ui = ui, server = server)





