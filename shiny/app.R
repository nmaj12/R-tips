library(shiny)
library(shinythemes)
library(plotly)
library(ggplot2)
library(dplyr)
library(DT)

dane <- read.csv("C:/Users/natal/Desktop/studia/programowanie/PwR (R)/projekt_pwr/projekt/data/tips.csv")
#setwd(dirname(rstudioapi::getSourceEditorContext()$path))
#getwd()
#library(here)
#dane <- read.csv(here("projekt/data", "tips.csv"))
#dane <- read.csv(here("projekt", "data", "tips.csv"), stringsAsFactors = FALSE)

ui <- fluidPage(
  titlePanel("Projekt Programowanie w R"),
  theme = shinytheme("flatly"),
  
  sidebarLayout(
    sidebarPanel(
      conditionalPanel(
        condition = "input.tabs == 'Bill and tip by sex'",
        selectInput("sex", "Select sex:", choices = c("Female", "Male"))
      ),
      conditionalPanel(
        condition = "input.tabs == 'Sum by Day and Time'",
        selectInput("day", "Select day:", choices = unique(dane$day)),
        selectInput("time", "Select time:", choices = unique(dane$time))
      ),
      conditionalPanel(
        condition = "input.tabs == 'Average Bill by Group Size'",
        sliderInput("group_size", "Select group size:", 
                    min = min(dane$size), max = max(dane$size), value = c(min(dane$size), max(dane$size)))
      )
    ),
    
    mainPanel(
      tabsetPanel(
        id = "tabs",
        tabPanel("Bill and tip by sex", plotlyOutput("plot_bill_tip_sex")),
        tabPanel("Sum by Day and Time", tableOutput("sum_day_time")),
        tabPanel("Count by Sex & Smoker", tableOutput("count_sex_smoker")),
        tabPanel("Top 10 Bills", DT::DTOutput("top10")),
        tabPanel("Top 10 Tips", DTOutput("top10_tips")),
        tabPanel("Tip Rate (%)", plotlyOutput("tip_rate_plot")),
        tabPanel("Bill vs Group Size", plotlyOutput("bill_size_plot")),
        tabPanel("Bill vs Tip (Correlation)", plotlyOutput("corr_plot")),
        tabPanel("Bill Distribution by Sex", plotlyOutput("boxplot_sex")),
        tabPanel("Heatmap: Avg Bill by Day & Time", plotlyOutput("heatmap")),
        tabPanel("Average Bill by Group Size", plotlyOutput("avg_bill_group"))
      )
    )
  )
)

server <- function(input, output) {
  
  # 1
  output$plot_bill_tip_sex <- renderPlotly({
    df <- dane %>%
      filter(sex == input$sex) %>%
      summarise(total_bill_sum = sum(total_bill),
                tip_sum = sum(tip))
    
    df_plot <- data.frame(
      type = c("Total Bill", "Tip"),
      amount = c(df$total_bill_sum, df$tip_sum)
    )
    
    p <- ggplot(df_plot, aes(x = type, y = amount, fill = type)) +
      geom_col(width = 0.4) +
      labs(x = "", y = "Amount ($)", title = paste("Bill and Tip Sum for", input$sex))
    
    ggplotly(p)
  })
  
  # 2
  output$sum_day_time <- renderTable({
    dane %>%
      filter(day == input$day, time == input$time) %>%
      summarise(
        `Sum Total Bill ($)` = sum(total_bill),
        `Sum Tip ($)` = sum(tip)
      ) %>%
      tidyr::pivot_longer(everything(), names_to = "Metric", values_to = "Value")
  })
  
  # 3
  output$count_sex_smoker <- renderTable({
    dane %>%
      group_by(sex, smoker) %>%
      summarise(count = n())
  })
  
  # 4
  output$top10 <- DT::renderDT({
    top <- dane %>%
      arrange(desc(total_bill)) %>%
      head(10) %>%
      select(total_bill, tip, sex, day, time, size)
    
    datatable(top) %>%
      formatStyle(
        'total_bill',
        color = 'red',
        fontWeight = 'bold'
      )
  })
  
  # 5
  output$top10_tips <- renderDT({
    top_tips <- dane %>%
      arrange(desc(tip)) %>%
      mutate(Rank = row_number()) %>%
      head(10) %>%
      select(Rank, tip, total_bill, sex, day, time, size)
    
    datatable(top_tips, options = list(pageLength = 10)) %>%
      formatStyle('tip', color = 'red', fontWeight = 'bold')
  })
  
  # 6
  output$tip_rate_plot <- renderPlotly({
    dane %>%
      mutate(tip_rate = tip / total_bill * 100) %>%
      group_by(sex) %>%
      summarise(avg_tip_rate = mean(tip_rate)) %>%
      ggplot(aes(x = sex, y = avg_tip_rate, fill = sex)) +
      geom_col(width = 0.3) +
      labs(x = "Sex", y = "Average Tip Rate (%)", title = "Average Tip Rate by Sex") -> p
    ggplotly(p)
  })
  
  # 7
  output$bill_size_plot <- renderPlotly({
    dane %>%
      group_by(size) %>%
      summarise(avg_bill = mean(total_bill)) %>%
      ggplot(aes(x = factor(size), y = avg_bill, fill = factor(size))) +
      geom_col() +
      labs(x = "Group Size", y = "Average Bill ($)", title = "Average Bill by Group Size") -> p
    ggplotly(p)
  })
  
  # 8
  output$corr_plot <- renderPlotly({
    p <- ggplot(dane, aes(x = total_bill, y = tip, color = sex)) +
      geom_point(size = 2, alpha = 0.7) +
      geom_smooth(method = "lm", se = FALSE) +
      labs(x = "Total Bill ($)", y = "Tip ($)", title = "Correlation: Bill vs Tip")
    ggplotly(p)
  })
  
  # 9
  output$boxplot_sex <- renderPlotly({
    p <- ggplot(dane, aes(x = sex, y = total_bill, fill = sex)) +
      geom_boxplot() +
      labs(x = "Sex", y = "Total Bill ($)", title = "Distribution of Bills by Sex")
    ggplotly(p)
  })
  
  # 10
  output$heatmap <- renderPlotly({
    dane %>%
      group_by(day, time) %>%
      summarise(avg_bill = mean(total_bill)) %>%
      ggplot(aes(x = day, y = time, fill = avg_bill)) +
      geom_tile(color = "white") +
      scale_fill_gradient(low = "lightblue", high = "darkblue")+
      labs(x = "Day", y = "Time", fill = "Avg Bill ($)", 
           title = "Average Bill by Day and Time") -> p
    ggplotly(p)
  })
  
  # 11
  output$avg_bill_group <- renderPlotly({
    dane %>%
      filter(size >= input$group_size[1], size <= input$group_size[2]) %>%
      group_by(size) %>%
      summarise(avg_bill = mean(total_bill)) %>%
      ggplot(aes(x = factor(size), y = avg_bill, fill = factor(size))) +
      geom_col() +
      labs(x = "Group Size", y = "Average Bill ($)", title = "Average Bill by Group Size") -> p
    ggplotly(p)
  })
  
}

shinyApp(ui = ui, server = server)
