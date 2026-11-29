#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)
library(png)

map_image <- readPNG("www/UCLA_Campus_Map.png.png")
image_height <- dim(map_image)[1]
image_width <- dim(map_image)[2]

ui <- fluidPage(
  sidebarLayout(
    sidebarPanel(
      width = 3,
      
      sliderInput(
        "map_zoom",
        "Map zoom:",
        min = 100,
        max = 400,
        value = 100,
        step = 10,
        post = "%"
      ),
      
      textOutput("x"),
      textOutput("y")
      
    ),
    
    mainPanel(
      width = 9,
      div(
        style = "height: 625px; overflow: auto;",
        uiOutput("map_container")
      )
    )
  )
)

server <- function(input, output, session) {
  
  # Increase the plot's displayed dimensions to zoom.
  output$map_container <- renderUI({
    zoom <- input$map_zoom / 100
    display_width <- round(680 * zoom)
    display_height <- round(display_width * image_height / image_width)
    
    plotOutput(
      "campus_map",
      width = paste0(display_width, "px"),
      height = paste0(display_height, "px"),
      click = clickOpts("map_click", clip = TRUE)
    )
  })
  
  output$campus_map <- renderPlot({
    par(mar = c(0, 0, 0, 0))
    
    plot(
      NA,
      xlim = c(0, image_width),
      ylim = c(0, image_height),
      xaxs = "i",
      yaxs = "i",
      asp = 1,
      axes = FALSE,
      xlab = "",
      ylab = ""
    )
    
    rasterImage(
      map_image,
      0, 0,
      image_width, image_height
    )
  })
  
  output$x <- renderText({
    req(input$map_click)
    
    sprintf(
      "X: %.1f",
      input$map_click$x
    )
  })
  output$y <- renderText({
    req(input$map_click)
    
    sprintf(
      "Y: %.1f",
      input$map_click$y
    )
  })
}

shinyApp(ui, server)