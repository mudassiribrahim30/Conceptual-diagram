library(shiny)
library(DiagrammeR)
library(dplyr)
library(RColorBrewer)
library(shinyWidgets)
library(colourpicker)
library(visNetwork)

ui <- fluidPage(
  titlePanel("Advanced Stratified Sampling Diagram Generator"),
  tags$head(
    tags$style(HTML("
      .well {
        background-color: #f8f9fa;
        border-radius: 5px;
        box-shadow: 0 1px 3px rgba(0,0,0,0.1);
      }
      .bttn-gradient {
        font-weight: 600;
      }
      .main-container {
        max-width: 1400px;
        margin: 0 auto;
      }
      .footer {
        margin-top: 30px;
        padding: 15px 0;
        border-top: 1px solid #eee;
        text-align: center;
        font-size: 12px;
        color: #666;
      }
      .custom-node {
        border-radius: 4px;
        padding: 10px;
        background: #fff;
        border: 2px solid #1f77b4;
      }
      .shiny-input-container {
        margin-bottom: 10px;
      }
    "))
  ),
  
  div(class = "main-container",
      sidebarLayout(
        sidebarPanel(
          width = 4,
          h4("Stratum Parameters", style = "margin-top: 0;"),
          numericInput("n_strata", "Number of Strata", value = 3, min = 1, max = 20),
          uiOutput("strata_inputs"),
          
          hr(),
          h4("Sampling Parameters"),
          radioButtons("sampling_type", "Sampling Type",
                       choices = c("Fixed Sample Size per Stratum" = "fixed",
                                   "Proportional Sampling (percentage)" = "proportional",
                                   "Optimal Allocation" = "optimal")),
          conditionalPanel(
            condition = "input.sampling_type == 'fixed'",
            uiOutput("sample_size_inputs")
          ),
          conditionalPanel(
            condition = "input.sampling_type == 'proportional'",
            numericInput("sampling_fraction", "Sampling Percentage (%)", value = 10, min = 1, max = 100)
          ),
          conditionalPanel(
            condition = "input.sampling_type == 'optimal'",
            numericInput("total_sample_size", "Total Sample Size", value = 100, min = 1),
            uiOutput("sd_inputs")
          ),
          
          hr(),
          h4("Diagram Customization"),
          selectInput("layout_type", "Layout Type", 
                      choices = c("dot", "neato", "twopi", "circo", "fdp"), selected = "dot"),
          colourInput("node_color", "Node Color", value = "#E6F2FF"),
          colourInput("root_color", "Root Node Color", value = "#1f77b4"),
          colourInput("edge_color", "Edge Color", value = "#666666"),
          sliderInput("font_size", "Font Size", min = 8, max = 24, value = 14),
          sliderInput("arrow_size", "Arrow Size", min = 0.5, max = 2, value = 1, step = 0.1),
          checkboxInput("show_values", "Show Population/Sample Values", value = TRUE),
          
          hr(),
          downloadButton("download_png", "Download PNG", class = "bttn-gradient bttn-sm"),
          downloadButton("download_jpeg", "Download JPEG", class = "bttn-gradient bttn-sm"),
          downloadButton("download_pdf", "Download PDF", class = "bttn-gradient bttn-sm")
        ),
        
        mainPanel(
          width = 8,
          tabsetPanel(
            tabPanel("Interactive Diagram",
                     br(),
                     visNetworkOutput("network", height = "600px"),
                     fluidRow(
                       column(6,
                              textInput("node_label", "New Node Label:", placeholder = "Enter node label"),
                              actionButton("add_node", "Add Node", class = "bttn-gradient bttn-sm")
                       ),
                       column(6,
                              selectInput("from_node", "From Node:", choices = NULL),
                              selectInput("to_node", "To Node:", choices = NULL),
                              actionButton("add_edge", "Add Connection", class = "bttn-gradient bttn-sm")
                       )
                     )
            ),
            tabPanel("Data Summary",
                     br(),
                     tableOutput("summary_table")),
            tabPanel("Instructions",
                     br(),
                     includeMarkdown("instructions.md"))
          )
        )
      )),
  
  div(class = "footer",
      div("For suggestions or problems, contact: mudassiribrahim30@gmail.com"),
      div("Developer: Mudasir Mohammed Ibrahim | Version 2.0")
  )
)

server <- function(input, output, session) {
  
  # Reactive values for interactive diagram
  rv <- reactiveValues(
    nodes = data.frame(id = integer(), label = character(), 
                       color = character(), font.size = numeric(),
                       stringsAsFactors = FALSE),
    edges = data.frame(from = integer(), to = integer(),
                       arrows = character(), color = character(),
                       stringsAsFactors = FALSE)
  )
  
  # Dynamic UI for strata inputs
  output$strata_inputs <- renderUI({
    lapply(1:input$n_strata, function(i) {
      fluidRow(
        column(6, textInput(paste0("label_", i), paste("Stratum", i, "Label:"), 
                            value = paste("Stratum", LETTERS[i]))),
        column(6, numericInput(paste0("size_", i), paste("Size:"), value = 100 * i, min = 1))
      )
    })
  })
  
  # Dynamic UI for fixed sample sizes
  output$sample_size_inputs <- renderUI({
    lapply(1:input$n_strata, function(i) {
      numericInput(paste0("sample_", i), paste("Sample Size for Stratum", LETTERS[i], ":"), 
                   value = 10, min = 1)
    })
  })
  
  # Dynamic UI for standard deviations (optimal allocation)
  output$sd_inputs <- renderUI({
    lapply(1:input$n_strata, function(i) {
      numericInput(paste0("sd_", i), paste("SD for Stratum", LETTERS[i], ":"), 
                   value = 10, min = 0.1, step = 0.1)
    })
  })
  
  # Calculate sample sizes
  sample_sizes <- reactive({
    req(input$n_strata)
    
    sizes <- sapply(1:input$n_strata, function(i) {
      size_val <- input[[paste0("size_", i)]]
      if(is.null(size_val) || size_val == 0) return(NA)
      size_val
    })
    
    if (input$sampling_type == "fixed") {
      sapply(1:input$n_strata, function(i) {
        sample_val <- input[[paste0("sample_", i)]]
        if(is.null(sample_val) || sample_val == 0) return(NA)
        sample_val
      })
    } else if (input$sampling_type == "proportional") {
      sapply(1:input$n_strata, function(i) {
        if(is.na(sizes[i])) return(NA)
        round(sizes[i] * input$sampling_fraction / 100)
      })
    } else if (input$sampling_type == "optimal") {
      sds <- sapply(1:input$n_strata, function(i) {
        sd_val <- input[[paste0("sd_", i)]]
        if(is.null(sd_val) || sd_val == 0) return(NA)
        sd_val
      })
      
      if (any(is.na(sds)) || any(is.na(sizes))) {
        return(rep(NA, input$n_strata))
      }
      
      total_size <- input$total_sample_size
      optimal_allocation <- round(total_size * (sizes * sds) / sum(sizes * sds))
      pmax(optimal_allocation, 1)  # Ensure at least 1 sample per stratum
    }
  })
  
  # Generate summary table
  output$summary_table <- renderTable({
    req(input$n_strata)
    
    data.frame(
      Stratum = sapply(1:input$n_strata, function(i) input[[paste0("label_", i)]]),
      Population = sapply(1:input$n_strata, function(i) {
        val <- input[[paste0("size_", i)]]
        if (is.null(val) || val == 0) "NA" else val
      }),
      Sample = sapply(sample_sizes(), function(x) if (is.na(x)) "NA" else x),
      "Sampling Fraction (%)" = sapply(1:input$n_strata, function(i) {
        pop <- input[[paste0("size_", i)]]
        samp <- sample_sizes()[i]
        if (is.null(pop) || pop == 0 || is.na(samp)) "NA" 
        else round(samp / pop * 100, 1)
      })
    )
  }, striped = TRUE, bordered = TRUE, align = 'c')
  
    
    # Generate the initial diagram structure
    observe({
      req(input$n_strata)
      
      # Calculate total population and sample
      total_population <- sum(sapply(1:input$n_strata, function(i) {
        val <- input[[paste0("size_", i)]]
        if(is.null(val) || val == 0) 0 else val
      }))
      
      total_sample <- sum(sample_sizes(), na.rm = TRUE)
      
      # Create nodes data
      nodes <- data.frame(
        id = 0:input$n_strata,
        label = c(
          paste("Total Population", 
                if(input$show_values) {
                  pop_text <- if(total_population > 0) paste0("N = ", total_population) else "N = NA"
                  sample_text <- if(total_sample > 0) paste0(", n = ", total_sample) else ", n = NA"
                  paste0("\n(", pop_text, sample_text, ")")
                } else ""),
          sapply(1:input$n_strata, function(i) {
            pop_val <- input[[paste0("size_", i)]]
            sample_val <- sample_sizes()[i]
            
            pop_text <- if(is.null(pop_val) || pop_val == 0) "N = NA" else paste0("N = ", pop_val)
            sample_text <- if(is.na(sample_val)) "n = NA" else paste0("n = ", sample_val)
            
            paste0(input[[paste0("label_", i)]], 
                   if(input$show_values) paste0("\n(", pop_text, ", ", sample_text, ")") else "")
          })
        ),
        color = c(input$root_color, rep(input$node_color, input$n_strata)),
        font.size = input$font_size,
        stringsAsFactors = FALSE
      )
      
      # Create edges data
      edges <- data.frame(
        from = rep(0, input$n_strata),
        to = 1:input$n_strata,
        arrows = "to",
        color = input$edge_color,
        stringsAsFactors = FALSE
      )
      
      rv$nodes <- nodes
      rv$edges <- edges
    })
    
    # Render interactive network diagram
    output$network <- renderVisNetwork({
      visNetwork(rv$nodes, rv$edges) %>%
        visNodes(shape = "box", 
                 shadow = list(enabled = TRUE, size = 10),
                 borderWidth = 2) %>%
        visEdges(smooth = FALSE,
                 arrows = list(to = list(enabled = TRUE, scaleFactor = input$arrow_size)),
                 color = list(color = input$edge_color, highlight = "#FF6B6B")) %>%
        visLayout(randomSeed = 123) %>%
        visOptions(manipulation = TRUE) %>%
        visInteraction(navigationButtons = TRUE)
    })
    
    # Update node and edge dropdowns for manual connections
    observe({
      updateSelectInput(session, "from_node", choices = rv$nodes$id, selected = NULL)
      updateSelectInput(session, "to_node", choices = rv$nodes$id, selected = NULL)
    })
    
    # Add new node
    observeEvent(input$add_node, {
      if(nchar(input$node_label) > 0) {
        new_id <- ifelse(nrow(rv$nodes) == 0, 1, max(rv$nodes$id) + 1)
        new_node <- data.frame(
          id = new_id,
          label = input$node_label,
          color = input$node_color,
          font.size = input$font_size,
          stringsAsFactors = FALSE
        )
        rv$nodes <- rbind(rv$nodes, new_node)
        updateTextInput(session, "node_label", value = "")
      }
    })
    
    # Add new edge
    observeEvent(input$add_edge, {
      if(!is.null(input$from_node) && !is.null(input$to_node) && 
         input$from_node != "" && input$to_node != "") {
        new_edge <- data.frame(
          from = as.numeric(input$from_node),
          to = as.numeric(input$to_node),
          arrows = "to",
          color = input$edge_color,
          stringsAsFactors = FALSE
        )
        rv$edges <- rbind(rv$edges, new_edge)
      }
    })
    
    # Diagram download handlers
    output$download_png <- downloadHandler(
      filename = function() {
        paste("stratified-diagram-", Sys.Date(), ".png", sep = "")
      },
      content = function(file) {
        visNetwork(rv$nodes, rv$edges) %>%
          visExport(type = "png", name = "diagram", 
                    float = "right", label = "Save as PNG", 
                    background = "#fff", style = "") %>%
          visSave(file)
      }
    )
    
    output$download_jpeg <- downloadHandler(
      filename = function() {
        paste("stratified-diagram-", Sys.Date(), ".jpeg", sep = "")
      },
      content = function(file) {
        visNetwork(rv$nodes, rv$edges) %>%
          visExport(type = "jpeg", name = "diagram", 
                    float = "right", label = "Save as JPEG", 
                    background = "#fff", style = "") %>%
          visSave(file)
      }
    )
    
    output$download_pdf <- downloadHandler(
      filename = function() {
        paste("stratified-diagram-", Sys.Date(), ".pdf", sep = "")
      },
      content = function(file) {
        visNetwork(rv$nodes, rv$edges) %>%
          visExport(type = "pdf", name = "diagram", 
                    float = "right", label = "Save as PDF", 
                    background = "#fff", style = "") %>%
          visSave(file)
      }
    )
    
    # Create instructions markdown if file doesn't exist
    if (!file.exists("instructions.md")) {
      writeLines(
        c("## Application Instructions",
          "### How to Use This App",
          "1. **Specify Number of Strata**: Enter the number of strata in your design",
          "2. **Enter Stratum Details**: For each stratum, provide:",
          "   - A descriptive label",
          "   - The population size (enter 0 or leave blank to exclude from diagram)",
          "3. **Select Sampling Method**:",
          "   - *Fixed Sample Size*: Specify exact sample size for each stratum",
          "   - *Proportional*: Set a sampling percentage applied to each stratum",
          "   - *Optimal Allocation*: Provide standard deviations for optimal allocation",
          "4. **Interactive Diagram Features**:",
          "   - Add custom nodes and connections",
          "   - Drag nodes to rearrange the diagram",
          "   - Download in multiple formats (PNG, JPEG, PDF)",
          "5. **Customize Appearance**: Adjust colors, fonts, and layout",
          "",
          "### Advanced Features",
          "- Manually add nodes and connections in the Interactive Diagram tab",
          "- When population or sample size is 0 or empty, values won't appear in diagram",
          "- Diagram updates automatically when parameters change",
          "- Professional quality downloads suitable for publications",
          "",
          "### Contact",
          "For support or suggestions, contact: mudassiribrahim30@gmail.com",
          "Developer: Mudasir Mohammed Ibrahim | Version 2.0"),
        "instructions.md"
      )
    }
}

shinyApp(ui = ui, server = server)
