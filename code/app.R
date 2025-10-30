# Loading libraries for Shiny app, data manipulation, and visualization
library(shiny)
library(tidyverse)
library(ggplot2)
library(plotly)
library(bslib)

# Loading cleaned data
# Here we have cleaned dataset before and loading the cleaned trained dataset
df <- read.csv("cleaned_trained_data.csv")
colnames(df) <- make.names(colnames(df))  # handles special characters

# Renaming for ease of use
df <- df %>%
  rename(
    daily_usage = daily_usage_time_.minutes.,
    emotion = dominant_emotion
  )

# Cleaning gender values
valid_genders <- c("female", "male", "non-binary")
df <- df %>%
  mutate(gender = tolower(gender)) %>%
  filter(gender %in% valid_genders) %>%
  mutate(gender = factor(gender, levels = valid_genders))

# Defining theme colors and fonts
emotion_colors <- c(
  "happiness" = "#FFD700", "sadness" = "#6495ED", "anxiety" = "#FF69B4",
  "neutral" = "#20B2AA", "boredom" = "#FF8C00", "anger" = "#DC143C"
)
# Defining fonts and colors for custom Bootstrap theme
title_font <- list(size = 20, family = "Poppins")
axis_font  <- list(size = 13, family = "Open Sans")
bg_color   <- "#FAFAFA"
# Creating a Bootstrap theme for a cleaner, modern UI
my_theme <- bs_theme(
  version = 5,
  bootswatch = "minty",
  base_font = font_google("Open Sans"),
  heading_font = font_google("Poppins"),
  bg = bg_color,
  fg = "#222",
  primary = "#1F77B4"
)
# Building the UI using navbar layout with two tabs
ui <- navbarPage(
  title = "Emotional Well-Being from Online Behavior",
  theme = my_theme,
  # First tab: Emotions and user activity actions
  tabPanel("Emotions and Actions",
           sidebarLayout(
             sidebarPanel(
               # Filters for gender, platform, emotion, and variable to plot
               selectInput("gender", "Select Gender:", choices = c("All", levels(df$gender))),
               selectInput("platform1", "Select Platform:", choices = c("All", unique(df$platform))),
               selectInput("emotion1", "Select Dominant Emotion:", choices = c("All", unique(df$emotion))),
               selectInput("x_var", "Choose X-axis variable:",
                           choices = c(
                             "Likes Received per Day" = "likes_received_per_day",
                             "Comments Received per Day" = "comments_received_per_day",
                             "Messages Sent per Day" = "messages_sent_per_day",
                             "Posts per Day" = "posts_per_day",
                             "Daily Usage Time (minutes)" = "daily_usage"
                           ), selected = "likes_received_per_day"),
               
               checkboxInput("show_3d", "Show 3D Plot", FALSE),
               checkboxInput("add_trend", "Add Trend Line / Plane", FALSE)
             ),
             mainPanel(
               # Conditional panels for 2D and 3D plots
               div(style = "background:white; padding:15px; border-radius:10px;",
                   conditionalPanel("!input.show_3d", plotlyOutput("scatterPlot", height = "700px")),
                   conditionalPanel("input.show_3d", plotlyOutput("scatter3D", height = "700px")),
                   br(), textOutput("summaryText")
               )
             )
           )
  ),
  # Second tab: Focused on screen time by emotion
  tabPanel("Screen Time & Emotion",
           sidebarLayout(
             sidebarPanel(
               # Platform filter for second tab
               selectInput("platform2", "Select Platform:", choices = c("All", unique(df$platform)))
             ),
             mainPanel(
               # Radial and box plot for screen time vs emotion
               div(style = "background:white; padding:15px; border-radius:10px;",
                   plotlyOutput("radialChart"),
                   br(), br(), h4("Distribution of Daily Usage by Emotion"),
                   plotlyOutput("boxPlot", height = "400px")
               )
             )
           )
  )
)
# Reactive: filter data based on sidebar inputs for tab 1
server <- function(input, output, session) {
  filtered_data1 <- reactive({
    temp <- df
    if (input$gender != "All") temp <- temp %>% filter(gender == input$gender)
    if (input$platform1 != "All") temp <- temp %>% filter(platform == input$platform1)
    if (input$emotion1 != "All") temp <- temp %>% filter(emotion == input$emotion1)
    temp
  })
  # 2D scatter plot
  output$scatterPlot <- renderPlotly({
    p <- ggplot(filtered_data1(), aes_string(x = input$x_var, y = "daily_usage")) +
      geom_point(aes(color = emotion), size = 4) +
      scale_color_manual(values = emotion_colors) +
      labs(x = input$x_var, y = "Daily Usage Time (minutes)", color = "Emotion") +
      theme_minimal(base_size = 18, base_family = "Open Sans") +
      theme(legend.title = element_text(size = 18),
            legend.text = element_text(size = 16),
            axis.title = element_text(size = 20),
            axis.text = element_text(size = 16))
    if (input$add_trend) p <- p + geom_smooth(method = "lm", se = FALSE, color = "black")
    ggplotly(p)
  })
  # 3D scatter plot
  output$scatter3D <- renderPlotly({
    temp_data <- filtered_data1()
    xvar <- temp_data[[input$x_var]]
    fig <- plot_ly(
      x = ~xvar, y = ~temp_data$daily_usage, z = ~temp_data$posts_per_day, data = temp_data,
      color = ~temp_data$emotion, colors = emotion_colors, type = "scatter3d", mode = "markers",
      marker = list(size = 5),
      text = ~paste("User ID:", user_id, "<br>Gender:", gender, "<br>Platform:", platform, "<br>Emotion:", emotion)
    ) %>% layout(
      scene = list(
        xaxis = list(title = input$x_var, titlefont = axis_font),
        yaxis = list(title = "Daily Usage", titlefont = axis_font),
        zaxis = list(title = "Posts per Day", titlefont = axis_font),
        bgcolor = "whitesmoke"
      ),
      paper_bgcolor = bg_color, plot_bgcolor = bg_color,
      legend = list(font = axis_font)
    )
    fig
  })
  # Display the number of users after filtering
  output$summaryText <- renderText({
    paste("Number of users after applying filters:", nrow(filtered_data1()))
  })
  # Reactive: filter data for second tab
  filtered_data2 <- reactive({
    if (input$platform2 == "All") df else df %>% filter(platform == input$platform2)
  })
  # Radial chart: Average screen time by emotion
  output$radialChart <- renderPlotly({
    summary_df <- filtered_data2() %>%
      filter(!is.na(daily_usage), !is.na(emotion)) %>%
      group_by(emotion) %>%
      summarise(avg_usage = mean(daily_usage, na.rm = TRUE)) %>%
      arrange(desc(avg_usage)) %>%
      mutate(angle = seq(0, 330, length.out = n()), color = emotion_colors[emotion])
    
    plot_ly(
      type = 'barpolar', r = summary_df$avg_usage, theta = summary_df$angle,
      text = summary_df$emotion,
      hovertext = paste(summary_df$emotion, "<br>", round(summary_df$avg_usage, 2), "min"),
      marker = list(color = summary_df$color, line = list(color = "white", width = 1)),
      hoverinfo = 'text'
    ) %>% layout(
      title = list(text = "Average Daily Usage by Emotion", font = title_font),
      polar = list(
        radialaxis = list(ticksuffix = " min", tickfont = axis_font),
        angularaxis = list(
          tickmode = 'array', tickvals = summary_df$angle,
          ticktext = summary_df$emotion, tickfont = axis_font,
          direction = "clockwise", rotation = 90
        )
      ), paper_bgcolor = bg_color, plot_bgcolor = bg_color, margin = list(t = 60)
    )
  })
  # Boxplot: Distribution of usage by emotion
  output$boxPlot <- renderPlotly({
    box_df <- filtered_data2() %>% filter(!is.na(daily_usage), !is.na(emotion))
    plot_ly(
      data = box_df, x = ~emotion, y = ~daily_usage,
      type = "box", color = ~emotion, colors = emotion_colors,
      boxpoints = "all", jitter = 0.3, pointpos = -1.8
    ) %>% layout(
      title = list(text = "Box Plot of Daily Usage Time by Emotion", font = title_font),
      yaxis = list(title = "Daily Usage (minutes)", tickfont = axis_font),
      xaxis = list(title = "Emotion", tickfont = axis_font),
      paper_bgcolor = bg_color, plot_bgcolor = bg_color
    )
  })
}
# Launching the app
shinyApp(ui = ui, server = server)
