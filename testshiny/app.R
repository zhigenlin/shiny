library(shiny)

ui <- fluidPage(
  titlePanel("Shinylive iPhone Plot Test"),
  sliderInput("n", "Number of points",
              min = 10, max = 100, value = 50),
  imageOutput("myplot")
)

server <- function(input, output, session) {

  output$myplot <- renderImage({

    filename <- tempfile(fileext = ".png")

    png(filename, width = 600, height = 400)

    plot(
      seq_len(input$n),
      main = "Test Plot",
      col = "blue",
      pch = 19
    )

    dev.off()

    list(
      src = filename,
      contentType = "image/png",
      width = 600,
      height = 400
    )

  }, deleteFile = TRUE)

}

shinyApp(ui, server)