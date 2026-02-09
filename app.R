library(shiny)
library(ggplot2)
library(plotly)
library(sf)
library(strayr)
library(scales)
library(ggiraph)
library(dplyr)
library(beepr)
library(shinipsum)

ui <- fluidPage(
  
  titlePanel("HTH Exhibition Screen Test"),

  tags$head(
    tags$script(HTML("
      (function () {
        const IDLE_MS = 30000; // 30 seconds
        let timer = null;
      
        function resetTimer() {
          if (timer) {
            clearTimeout(timer);
          }
          timer = setTimeout(function () {
            window.location.reload();
          }, IDLE_MS);
        }
      
        // Reset timer on user activity
        var events = [
          'click',
          'touchstart',
          'touchmove',
          'pointerdown',
          'pointermove',
          'mousemove',
          'keydown',
          'wheel',
          'scroll'
        ];
      
        events.forEach(function(evt) {
          document.addEventListener(evt, resetTimer, { passive: true, capture: true });
        });
      
        // Start timer initially
        resetTimer();
      })();
      "))
  ),
  
  tabsetPanel(
    
    ## ---- Plot tab ----
    tabPanel(id="tabset",
      "Home",
      
      h2("About this study"),
      helpText("Application Authors"),
      br(),
      imageOutput("home", height = "300px"),
      p("Lorem ipsum dolor sit amet consectetur adipiscing elit Quisque tellus urna placerat in tortor ac imperdiet sollicitudin mi Integer vel dolor mollis feugiat sem eu porttitor elit Sed aliquam urna sed placerat euismod In risus sem ornare nec malesuada eu ornare quis dui Nunc finibus fermentum sollicitudin Fusce vel imperdiet mi ac faucibus leo Cras massa massa ultricies et justo vitae molestie auctor turpis Vestibulum euismod porta risus euismod dapibus Nullam facilisis ipsum sed est tempor et aliquam sapien auctor Aliquam velit ligula convallis a dui id varius bibendum quam Cras malesuada nec justo sed aliquet Fusce urna magna malesuada")
      
    ),
    
    ## ---- Plot tab ----
    tabPanel(
      "Plot",
      plotlyOutput("scatter")
    ),
    
    ## ---- Map tab ----
    tabPanel(
      "Map",
      girafeOutput("map")
    ),
    
    ## ---- Inputs tab ----
    tabPanel(
      "Inputs",
      
      fluidRow(
        column(
          4,
          checkboxGroupInput(
            "series",
            "Select series",
            choices = c("Series A", "Series B", "Series C"),
            selected = c("Series A", "Series B")
          ),
          
          dateRangeInput(
            "dates",
            "Date range",
            start = "2023-01-01",
            end   = "2023-12-31"
          ),
          
          sliderInput(
            "amplitude",
            "Noise level",
            min = 0,
            max = 5,
            value = 1,
            step = 0.5
          )
        ),
        
        column(
          8,
          plotOutput("ts_plot", height = "400px")
        )
      )
    ),
    
    ## ---- Sound tab ----
    tabPanel(
      "Sound",
      h3("Sound tab"),
      
      fluidRow(
        column(
          4,
          actionButton("sound1", "Play Sound 1"),
          br(), br(),
          actionButton("sound2", "Play Sound 2"),
          br(), br(),
          actionButton("sound3", "Play Sound 3")
        )
      )
    )
  )
)

server <- function(input, output, session) {
  
  ## =========================
  ## Plot tab
  ## =========================
  output$home <- renderImage({
    shinipsum::random_image()
  }, deleteFile=TRUE)
    
    
  ## =========================
  ## Plot tab
  ## =========================
  output$scatter <- renderPlotly({
    
    p <- ggplot(
      cars,
      aes(
        x = speed,
        y = dist,
        text = paste(
          "Speed:", speed, "mph",
          "<br>Stopping distance:", dist, "ft"
        )
      )
    ) +
      geom_point(size = 3, alpha = 0.8) +
      labs(
        title = "Speed vs Stopping Distance",
        subtitle = "Try tapping a point",
        x = "Speed (mph)",
        y = "Stopping distance (ft)"
      ) +
      theme_minimal(base_size = 16)
    
    ggplotly(p, tooltip = "text") %>%
      layout(hovermode = "closest")
  })
  
  
  ## =========================
  ## Map tab
  ## =========================
  sa4 <- strayr::read_absmap("sa42021")
  
  output$map <- renderGirafe({
    
    gg_plt <- sa4 |> 
      ggplot(aes(geometry = geometry)) +
      geom_sf(aes(fill = sa4_name_2021)) +
      theme_void() +
      theme(legend.position = "none") +
      geom_sf_interactive(
        fill = NA,
        aes(
          data_id = sa4_name_2021,
          tooltip = sa4_name_2021
        ),
        linewidth = 0.1
      ) +
      labs(
        title = "Australian SA4 Regions",
        subtitle = "Try tapping a region"
      )
    
    girafe(ggobj = gg_plt)
  })
  
  
  ## =========================
  ## Inputs tab – data + logic
  ## =========================
  
  # Fake time-series data
  ts_data <- reactive({
    
    set.seed(123)
    
    expand.grid(
      date = seq.Date(
        as.Date("2023-01-01"),
        as.Date("2023-12-31"),
        by = "day"
      ),
      series = c("Series A", "Series B", "Series C")
    ) |>
      mutate(
        value = case_when(
          series == "Series A" ~ sin(as.numeric(date) / 20),
          series == "Series B" ~ cos(as.numeric(date) / 25),
          series == "Series C" ~ sin(as.numeric(date) / 15)
        ) +
          rnorm(n(), sd = input$amplitude)
      )
  })
  
  output$ts_plot <- renderPlot({
    
    req(input$series)
    
    df <- ts_data() |>
      filter(
        series %in% input$series,
        date >= input$dates[1],
        date <= input$dates[2]
      )
    
    p <- ggplot(df, aes(date, value, colour = series)) +
      geom_line(linewidth = 1) +
      labs(
        title = "Example Time Series",
        subtitle = "Driven by Shiny inputs",
        x = NULL,
        y = "Value"
      ) +
      theme_minimal(base_size = 16)
    
    p
  })
 

  # =========================
  # Sound tab logic
  # =========================
  
  observeEvent(input$sound1, {
    beepr::beep(sound = 1)
  })
  
  observeEvent(input$sound2, {
    beepr::beep(sound = 3)
  })
  
  observeEvent(input$sound3, {
    beepr::beep(sound = 7)
  })    
  
   
}

shinyApp(ui, server)
