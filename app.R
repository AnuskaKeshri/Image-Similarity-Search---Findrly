library(shiny)
library(Findrly)   
library(shinycssloaders)

ui <- fluidPage(
  titlePanel("Image Similarity Search"),
  
  sidebarLayout(
    sidebarPanel(
      
      # ONLY text input now (no upload)
      textInput(
        "query_path",
        "Query Image Path",
        value = system.file("extdata/query.jpg", package = "Findrly")
      ),
      
      textInput(
        "dataset",
        "Dataset Folder Path",
        value = system.file("extdata/images", package = "Findrly")
      ),
      
      selectInput("method", "Dimensionality Reduction",
                  choices = c("pca", "umap")),
      
      checkboxInput("use_kmeans", "Use K-Means Clustering", value = FALSE),
      
      numericInput("clusters", "Number of Clusters", value = 5, min = 2),
      
      numericInput("k", "Number of Similar Images", value = 5, min = 1),
      
      actionButton("search", "Search")
    ),
    
    mainPanel(
      h3("Query Image"),
      withSpinner(imageOutput("query_img")),
      
      h3("Similar Images"),
      withSpinner(uiOutput("results"))
    )
  )
)

server <- function(input, output)
{
  
  search_results <- eventReactive(input$search, {
    
    # Just use the path directly
    query_path <- input$query_path
    
    # Optional safety check
    if (!file.exists(query_path)) {
      stop("Query image path does not exist")
    }
    
    results <- image_search(
      query_path = query_path,
      dataset_path = input$dataset,
      k = input$k,
      method = input$method,
      use_kmeans = input$use_kmeans,
      n_clusters = input$clusters
    )
    
    list(results = results, query_path = query_path)
  })
  
  # Query image
  output$query_img <- renderImage({
    req(search_results())
    
    query_path <- search_results()$query_path
    
    ext <- tools::file_ext(query_path)
    
    contentType <- switch(
      tolower(ext),
      "png" = "image/png",
      "jpg" = "image/jpeg",
      "jpeg" = "image/jpeg",
      "image/jpeg"
    )
    
    list(
      src = query_path,
      contentType = contentType,
      width = 250
    )
  }, deleteFile = FALSE)
  
  # Results
  output$results <- renderUI({
    req(search_results())
    
    results <- search_results()$results
    
    dir.create("www", showWarnings = FALSE)
    
    valid_imgs <- list()
    
    for(i in seq_along(results)) {
      
      if(file.exists(results[i])) {
        
        ext <- tools::file_ext(results[i])
        new_name <- paste0("result_", i, "_", as.integer(Sys.time()), ".", ext)
        new_path <- file.path("www", new_name)
        
        file.copy(results[i], new_path, overwrite = TRUE)
        
        valid_imgs[[length(valid_imgs) + 1]] <- tags$img(
          src = new_name,
          height = "220px",
          style = "margin:10px"
        )
      }
    }
    
    tags$div(style="display:flex; flex-wrap:wrap;", valid_imgs)
  })
}

shinyApp(ui, server)