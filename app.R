# app.R
library(shiny)
library(ggplot2)
library(dplyr)
library(readxl)
library(usmap)
library(plotly)  # 加载 plotly 包

# ---- Load and Prepare Data ----
data <- read_excel("data set.xlsx", sheet = "Merged_Health_Dataset") %>%
  rename(state = State) %>%
  mutate(
    disease = case_when(
      grepl("Diabetes", `ICD-10 113 Cause List`) ~ "Diabetes",
      grepl("heart", `ICD-10 113 Cause List`) ~ "Heart Disease",
      TRUE ~ "Other"
    ),
    state = tolower(state)
  ) %>%
  filter(disease %in% c("Diabetes", "Heart Disease"))

# Aggregate to ensure one row per state-year-disease
map_data <- data %>%
  group_by(state, Year, disease) %>%
  summarise(
    mortality = mean(`Age Adjusted Rate (%)`, na.rm = TRUE),
    .groups = "drop"
  )

# ---- UI ----
ui <- fluidPage(
  titlePanel("U.S. State-Level Mortality Rates by Disease and Year"),
  
  sidebarLayout(
    sidebarPanel(
      selectInput("year", "Select Year:",
                  choices = sort(unique(map_data$Year)),
                  selected = 2022),
      selectInput("disease", "Select Disease:",
                  choices = c("Heart Disease", "Diabetes"),
                  selected = "Heart Disease"),
      helpText("Data Source: CDC WONDER, processed by Yi Zhang.")
    ),
    
    mainPanel(
      plotlyOutput("mapPlot", height = "600px")  # 使用 plotlyOutput 替代 plotOutput
    )
  )
)

# ---- Server ----
server <- function(input, output) {
  output$mapPlot <- renderPlotly({
    filtered <- map_data %>%
      filter(Year == input$year, disease == input$disease)
    
    # 创建 ggplot 图表
    p <- plot_usmap(data = filtered, values = "mortality", color = "white") +
      scale_fill_gradientn(
        colors = c("yellow", "orange", "purple", "darkblue"),
        name = "Mortality Rate\n(per 100,000)",
        breaks = pretty(filtered$mortality, n = 5),
        guide = guide_colorbar(
          ticks = TRUE,
          ticks.colour = "black",
          frame.colour = "black",
          label.theme = element_text(size = 10)
        )
      ) +
      labs(
        title = paste(input$year, "Age-Adjusted", input$disease, "Mortality Rate by State"),
        caption = "Data source: CDC WONDER, processed by Yi Zhang"
      ) +
      theme(legend.position = "right")
    
    # 使用 ggplotly 转换为 plotly 图表，并启用鼠标悬停显示具体数值
    ggplotly(p) %>%
      layout(
        hoverlabel = list(bgcolor = "white", font = list(size = 12, color = "black"))
      )
  })
}

# ---- Run App ----
shinyApp(ui = ui, server = server)