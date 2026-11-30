library(shiny)
library(ggplot2)

# Data
df <- data.frame(
  x = c( 13, 9, 11, 14, 6, 4, 12, 7, 5,10, 8),
  y = c( 7.5, 9, 8.5, 10, 7, 4, 11, 5, 5.5, 8, 7)
)

# My colors:
SIAP.color <- "#0385a8"

# Define Server logic
server <- function(input, output) {
  
  # Reactive to get the points to remove
  selected_points <- reactive({
    c(input$point1, input$point2)
  })
  
  # Reactive to fit the second model (after removing points)
  model2 <- reactive({
    df2 <- df[-selected_points(), ]  # Remove selected points
    lm(y ~ x, data = df2)
  })
  
  ## Construct the regression formula
  output$formula <- renderText({
    #  Adding a message if no point selected (no regression)
    validate(
      need(input$point1 != 0, "Please select validation points")
    )
    
    coeffs <- coef(model2())
    intercept <- round(coeffs[1], 2)
    slope <- round(coeffs[2], 2)
    paste("y = ", intercept, " + ", slope, "*x")
  })
  
  ## -- Prepare the modified table (horizontally) with predicted values, errors, and error squared
  output$modified_table <- renderTable({
    #  Adding a message if no point selected (no regression)
    validate(
      need(input$point1 != 0, "Please select validation points")
    )
    # Predicted values from model2
    predictions <- predict(model2(), newdata = df)
    
    # Calculate error and error squared
    error <- df$y - predictions
    error_squared <- error^2
    
    # Create a table with rows as x, y, predicted, error, and error squared
    table_data <-data.frame(
      x = df$x,
      y = df$y,
      predicted = round(predictions, 2),
      error = round(error, 2),
      error_squared = round(error_squared, 2),
      row.names = NULL
    )
    # Add a column to identify selected points
    selected <- selected_points()
    table_data$Validation <- ifelse(1:nrow(df) %in% selected, "yes", "no")
    table_data
    
  }, rownames = TRUE)
  
  ## -- Same table with pink lines for selected
  output$modified_table_UI <- renderUI({
    # Adding a message if no point selected (no regression)
    validate(
      need(input$point1 != 0, "Please select validation points")
    )
    
    # Predicted values from the quadratic model (or whichever model you are using)
    predictions <- predict(model2(), newdata = df)
    
    # Calculate error and error squared
    error <- df$y - predictions
    error_squared <- error^2
    
    # Create a table with rows as x, y, predicted, error, and error squared
    table_data <- data.frame(
      Row = 1:nrow(df),  # Add row numbers explicitly based on the original order
      x = df$x,
      y = df$y,
      predicted = round(predictions, 2),
      error = round(error, 2),
      error_squared = round(error_squared, 2),
      row.names = NULL
    )
    
    # Add a column to identify selected points
    selected <- selected_points()
    table_data$Validation <- ifelse(1:nrow(df) %in% selected, "yes", "no")
    
    # Create HTML table with pink rows for selected points
    table_html <- paste0(
      "<table class='table table-striped'>",
      "<thead><tr><th>Row</th><th>x</th><th>y</th><th>Predicted</th><th>Error</th><th>Error Squared</th><th>Validation</th></tr></thead>",
      "<tbody>",
      paste(
        apply(table_data, 1, function(row) {
          row_class <- ifelse(row["Validation"] == "yes", "style='background-color:lightpink;'", "")
          # Generate the HTML row without duplicating values
          paste0("<tr ", row_class, "><td>", row["Row"], "</td><td>", 
                 row["x"], "</td><td>", 
                 row["y"], "</td><td>", 
                 row["predicted"], "</td><td>", 
                 row["error"], "</td><td>", 
                 row["error_squared"], "</td><td>", 
                 row["Validation"], "</td></tr>")
        }),
        collapse = ""
      ),
      "</tbody></table>"
    )
    
    # Render the HTML table
    HTML(table_html)
  })
  
  ## --  Table of Validation set and predicted values
  output$selected_table <- renderTable({
    #  Adding a message if no point selected (no regression)
    validate(
      need(input$point1 != 0, "Please select validation points")
    )
    
    df_selected <- df[selected_points(), ]
    predictions <- predict(model2(), newdata = df_selected)
    df_selected$predicted <- predictions
    df_selected$errors <- round(predictions -  df_selected$y,2) 
    df_selected$errorsq <- round((predictions -  df_selected$y)^2, 2) 
    df_selected
  })
  
  ##-- Calculate and display the MSE on Validation set
  output$squared_error_sum <- renderUI({
    #  Adding a message if no point selected (no regression)
    validate(
      need(input$point1 != 0, "Please select validation points")
    )
    selected <- selected_points()
    predictions <- predict(model2(), newdata = df[selected, ])
    actual_values <- df[selected, "y"]
    errors <- actual_values - predictions
    sum_squared_errors <- 0.5* sum(errors^2) # MSE
    
    # Display the result
    # HTML(paste0( "<h4>Mean Squared Error on Validation Set: <b>",round(sum_squared_errors, 2),"</b>", "</h4>"))
    # paste("Mean Squared Error on Validation Set:", round(sum_squared_errors, 2))
    
    # Display the result as bold text using tags$b()
    tags$h4(tags$i(paste(round(sum_squared_errors, 2))))
  })  
  
  ## Plot the points and regression lines
  output$plot <- renderPlot({
    selected <- selected_points()
    
    # Create the base plot
    ggplot(df, aes(x = x, y = y)) +
      # Plot all points in dark grey
      geom_point(color = SIAP.color, size = 3) +
      # Highlight selected points in red
      geom_point(data = df[selected, ], aes(x = x, y = y), color = "pink", size = 4) +
      # Original regression line (blue)
      geom_smooth(method = "lm", color = "grey", linetype = 2 , se = FALSE, fullrange = TRUE) +
      # New regression line (red) without the selected points
      geom_smooth(data = df[-selected, ], aes(x = x, y = y), method = "lm", color = SIAP.color, se = FALSE, fullrange = TRUE) +
      scale_x_continuous(limits = c(3,15)) + 
      scale_y_continuous(limits = c(2,12)) + 
      theme_minimal() +
      labs(title = "Linear Regression on training sample", x = "X Values", y = "Y Values")
  })
  
  
  ### ---  Second  model: Quadratic  ---### 
  
  ## Plot the points and quadratic regression lines
  output$quad_plot <- renderPlot({
    selected <- selected_points()
    
    # Create the base plot
    ggplot(df, aes(x = x, y = y)) +
      # Plot all points in dark grey
      geom_point(color = SIAP.color, size = 3) +
      # Highlight selected points in red
      geom_point(data = df[selected, ], aes(x = x, y = y), color = "pink", size = 4) +
      # Original quadratic regression line (blue, dashed)
      geom_smooth(method = "lm", formula = y ~ poly(x, 2), color = "grey", linetype = 2, se = FALSE, fullrange = TRUE) +
      # New quadratic regression line (red) without the selected points
      geom_smooth(data = df[-selected, ], aes(x = x, y = y), method = "lm", formula = y ~ poly(x, 2), color = SIAP.color, se = FALSE, fullrange = TRUE) +
      scale_x_continuous(limits = c(3, 15)) + 
      scale_y_continuous(limits = c(2, 12)) + 
      theme_minimal() +
      labs(title = "Quadratic Regression on training sample", x = "X Values", y = "Y Values")
  })
  
  output$quad_formula <- renderText({
    # Adding a message if no point selected (no regression)
    validate(
      need(input$point1 != 0, "Please select validation points")
    )
    
    # Fit a quadratic model using poly(x, 2)
    model_quad <- lm(y ~ poly(x, 2), data = df[-selected_points(), ])
    coeffs <- coef(model_quad)
    intercept <- round(coeffs[1], 2)
    x_term <- round(coeffs[2], 2)
    x_squared_term <- round(coeffs[3], 2)
      paste0("y = ", intercept, 
                     ifelse(x_term >= 0, " + ", " - "), abs(x_term), "*x",
                     ifelse(x_squared_term >= 0, " + ", " - "), abs(x_squared_term), "*X^2")
  })
  
  output$quad_modified_table <- renderTable({
    # Adding a message if no point selected (no regression)
    validate(
      need(input$point1 != 0, "Please select validation points")
    )
    
    # Fit a quadratic model using poly(x, 2)
    model_quad <- lm(y ~ poly(x, 2), data = df[-selected_points(), ])
    
    # Predicted values from quadratic model
    predictions <- predict(model_quad, newdata = df)
    
    # Calculate error and error squared
    error <- df$y - predictions
    error_squared <- error^2
    
    # Create a table with x, y, predicted, error, and error squared
    table_data <- data.frame(
      x = df$x,
      y = df$y,
      predicted = round(predictions, 2),
      error = round(error, 2),
      error_squared = round(error_squared, 2),
      row.names = NULL
    )
    
    # Add a column to identify selected points
    selected <- selected_points()
    table_data$Validation <- ifelse(1:nrow(df) %in% selected, "yes", "no")
    table_data
  }, rownames = TRUE)
  
  output$quad_modified_table_UI <- renderUI({
    # Adding a message if no point selected (no regression)
    validate(
      need(input$point1 != 0, "Please select validation points")
    )
    
    # Fit a quadratic model using poly(x, 2)
    model_quad <- lm(y ~ poly(x, 2), data = df[-selected_points(), ])
    
    # Predicted values from quadratic model
    predictions <- predict(model_quad, newdata = df)
    
    # Calculate error and error squared
    error <- df$y - predictions
    error_squared <- error^2
    
    # Create a table with x, y, predicted, error, and error squared
    table_data <- data.frame(
      Row = 1:nrow(df),  # Add row numbers explicitly based on the original order
      x = df$x,
      y = df$y,
      predicted = round(predictions, 2),
      error = round(error, 2),
      error_squared = round(error_squared, 2),
      row.names = NULL
    )
    
    # Add a column to identify selected points
    selected <- selected_points()
    table_data$Validation <- ifelse(1:nrow(df) %in% selected, "yes", "no")
    # Create HTML table with pink rows for selected points
    table_html <- paste0(
      "<table class='table table-striped'>",
      "<thead><tr><th>Row</th><th>x</th><th>y</th><th>Predicted</th><th>Error</th><th>Error Squared</th><th>Validation</th></tr></thead>",
      "<tbody>",
      paste(
        apply(table_data, 1, function(row) {
          row_class <- ifelse(row["Validation"] == "yes", "style='background-color:lightpink;'", "")
          # Generate the HTML row without duplicating values
          paste0("<tr ", row_class, "><td>", row["Row"], "</td><td>", 
                 row["x"], "</td><td>", 
                 row["y"], "</td><td>", 
                 row["predicted"], "</td><td>", 
                 row["error"], "</td><td>", 
                 row["error_squared"], "</td><td>", 
                 row["Validation"], "</td></tr>")
        }),
        collapse = ""
      ),
      "</tbody></table>"
    )
    
    # Render the HTML table
    HTML(table_html)
  })
  

  
  output$quad_selected_table <- renderTable({
    # Adding a message if no point selected (no regression)
    validate(
      need(input$point1 != 0, "Please select validation points")
    )
    
    # Fit a quadratic model using poly(x, 2)
    model_quad <- lm(y ~ poly(x, 2), data = df[-selected_points(), ])
    
    df_selected <- df[selected_points(), ]
    predictions <- predict(model_quad, newdata = df_selected)
    df_selected$predicted <- predictions
    df_selected$errors <- round(predictions - df_selected$y, 2)
    df_selected$errorsq <- round((predictions - df_selected$y)^2, 2)
    df_selected
  })
  
  output$quad_squared_error_sum <- renderUI({
    # Adding a message if no point selected (no regression)
    validate(
      need(input$point1 != 0, "Please select validation points")
    )
    
    # Fit a quadratic model using poly(x, 2)
    model_quad <- lm(y ~ poly(x, 2), data = df[-selected_points(), ])
    
    selected <- selected_points()
    predictions <- predict(model_quad, newdata = df[selected, ])
    actual_values <- df[selected, "y"]
    errors <- actual_values - predictions
    sum_squared_errors <- 0.5 * sum(errors^2)  # MSE
    
    # Display the result as bold text using tags$b()
    tags$h4(tags$i(paste(round(sum_squared_errors, 2))))
  })
  
  
  
  
  
  
  
  
  
}
