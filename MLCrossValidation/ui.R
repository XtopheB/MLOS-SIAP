
library(shiny)
library(ggplot2)

# Data
df <- data.frame(
  x = c( 13, 9, 11, 14, 6, 4, 12, 7, 5,10, 8),
  y = c( 7.5, 9, 8.5, 10, 7, 4, 11, 5, 5.5, 8, 7)
)
# Define UI
ui <- fluidPage(
  titlePanel("Visualizing Training and Validation Samples"),
  HTML("<h4>An exercise to understand how Machine Learning works</h4>"),
  HTML("<h4><font color='#2874A6'>Christophe Bontemps (2024)</font></h4>"),
 
  sidebarLayout(
    sidebarPanel(
      HTML("<h4><font color='#2874A6'> Select 2 validation</font><font color='#FFC0CB'>  points</font></h3>"),
      HTML("<h5>These <font color='#FFC0CB'>points</font> will be removed from the
           <font color='#2874A6'>regression</font> computation </h5>"),
      
      br(),
      numericInput("point1", "First Point", value = 0, min = 1, max = nrow(df)),
      numericInput("point2", "Second Point", value = 0, min = 1, max = nrow(df))
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("Linear",
                 plotOutput("plot")),
        tabPanel("Quadratic",
                 plotOutput("quad_plot")),
        
        tabPanel("Linear fit",
                 h4("Regression estimated on the training sample (N=9)"),
                 textOutput("formula"),
                 br(), 
                 h5("With this regression, we can compute the prediction on \n
                    the validation set (two points) "),
                 h4(" Predicted Values and Errors on Validation Set"),
                 tableOutput("selected_table"),
                 h4("How good is our model on the validation set?"),
                 h5("The Mean Squared Error for this validation sample is:"),
                 uiOutput("squared_error_sum"),
                 h5("Let's write this down and rerun for another validation set "),
                 br()),
        
        tabPanel("Quadratic fit",
                 h4("Qudratic Regression estimated on the training sample (N=9)"),
                 textOutput("quad_formula"),
                 br(), 
                 h5("With this regression, we can compute the prediction on \n
                    the validation set (two points) "),
                 h4(" Predicted Values and Errors on Validation Set"),
                 tableOutput("quad_selected_table"),
                 h4("How good is our model on the validation set?"),
                 h5("The Mean Squared Error for this validation sample is:"),
                 uiOutput("quad_squared_error_sum"),
                 h5("Let's write this down and rerun for another validation set "),
                 br()),
        
        tabPanel("Linear predictions",
                 h4("Table with Points, Linear Predictions and Errors"),
                 h5("Validation points highlighted "),
                 uiOutput("modified_table_UI")),
        
        tabPanel("Quadratic predictions",
                 h4("Table with Points, Quadratic Predictions and Errors"),
                 h5("Validation points highlighted "),
                 uiOutput("quad_modified_table_UI"))
        
      )
    )
  )
)