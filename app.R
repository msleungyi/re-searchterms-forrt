##############################################
## RE-SEARCHTERMS SHINY APP (FORRT EDITION) ##
##############################################

# Load libraries
library(shiny)
library(DT)
library(visNetwork)
library(plotly)
library(dplyr)
library(bslib)
library(tidytext)
library(widyr)
library(RColorBrewer)
library(tibble)

# Load datasets 
df_bydefinition <- read.csv("data/df_bydefinition.csv", stringsAsFactors = FALSE)
pairwise_cosine_similarity <- read.csv("data/pairwise_cosine_similarity.csv", stringsAsFactors = FALSE)
df_byterm <- read.csv("data/df_byterm.csv", stringsAsFactors = FALSE)
df_umap <- read.csv("data/umap_df.csv", stringsAsFactors = FALSE)

# Fix df_umap column names
df_umap <- df_umap %>%
  rename(term = `term...1`) %>% 
  select(-`term...4`)

# Basic hygiene (To standardise column names)
df_bydefinition <- df_bydefinition %>%
  mutate(
    def_ID = trimws(def_ID),
    term   = trimws(term),
    source = trimws(source)
  )

pairwise_cosine_similarity <- pairwise_cosine_similarity %>%
  mutate(
    def_ID1 = trimws(def_ID1),
    def_ID2 = trimws(def_ID2)
  )

####################
## USER INTERFACE ##
####################

ui <- fluidPage(
  
  # Logos header
  tags$div(
    style = "display: flex; justify-content: space-between; align-items: center; padding: 10px; background-color: #f9f9f9; border-bottom: 1px solid #ddd;",
    tags$div(style = "flex: 1;"),
    tags$div(
      style = "flex: 0 0 auto; display: flex; align-items: center;",
      tags$img(src = "forrt_logo.jpg", height = "50px", alt = "FORRT Logo", style = "margin-left: 10px;"),
    )
  ),
  
  navbarPage(
    title = "Re-SearchTerms (FORRT Edition)",
    theme = bs_theme(bootswatch = "flatly", primary = "#3A5A40", base_font = font_google("IBM Plex Sans"), font_scale = 1.1),
    
    tags$head(tags$style(HTML("
      h1 { font-size: 32px !important; }
      h2 { font-size: 24px !important; }

      table.dataTable tr { height: auto !important; }
      table.dataTable td, table.dataTable th {
        padding: 2px !important;
        vertical-align: middle !important;
      }
      table.dataTable { font-size: 12px !important; }
    "))),
    
    # Home #
    tabPanel("Home",
             div(style = "padding: 20px;",
                 h2("Welcome to Re-SearchTerms (FORRT Edition): A Shiny App for Navigating Open Scholarship Terminology!"),
                 p("This Shiny app helps you explore open-scholarship and research terms, definitions, and their relationships."),
                 p("Key Features:"),
                 tags$ul(
                   tags$li("Dataset: Explore and download the dataset."),
                   tags$li("Term-Level Analysis: Analyse relationships between terms."),
                   tags$li("Definition-Level Analysis: Investigate relationships between definitions."),
                   tags$li("Word-Level Analysis: Explore the wording of a term's definitions.")
                 ),
                 p("Use the navigation bar on the top to explore."),
                 tags$hr(),
                 p("Check out our short video tutorials!"),
                 p("We’ve created a playlist with quick guides that walk you through every feature of Re-SearchTerms. Click the link below to get started:"),
                 tags$a(
                   href = "https://www.youtube.com/playlist?list=PLSLpkUCilSvrPyKLTgc8KWtMx7tPiiLVp",
                   "▶ Re-SearchTerms Tutorial Playlist",
                   target = "_blank",
                   style = "font-weight: bold; font-size: 16px; color: darkgreen;"
                 )
             )
    ),
    
    # Dataset #
    tabPanel("Dataset",
             sidebarLayout(
               sidebarPanel(
                 h4("Filter Dataset"),
                 p("Use the filters below to explore the dataset:"),
                 tags$ul(
                   tags$li("Filter by cluster, term, or source."),
                   tags$li("Reset filters to view the entire dataset."),
                   tags$li("Download the filtered dataset for offline use.")
                 ),
                 hr(),
                 selectInput("filterCluster", "Cluster Name:", choices = NULL, multiple = TRUE),
                 selectInput("filterTerm", "Term:", choices = NULL, multiple = TRUE),
                 selectInput("filterSource", "Source:", choices = NULL, multiple = TRUE),
                 actionButton("resetFilters", "Reset Filters", icon = icon("redo")),
                 br(), br(),
                 downloadButton("downloadDatasetFiltered", "Download Filtered Dataset"),
                 width = 3
               ),
               mainPanel(
                 h4("Dataset Table"),
                 DTOutput("dataTable", width = "100%"),
                 width = 9
               )
             )
    ),
    
    # Word-Level Analysis #
    tabPanel("Word-Level Analysis",
             sidebarLayout(
               sidebarPanel(
                 width = 3,
                 h4("Word-Level Analysis"),
                 p("Explore word-level patterns across definitions of a term."),
                 tags$ul(
                   tags$li("Select a term."),
                   tags$li("Adjust the minimum co-occurrence frequency to filter the network."),
                   tags$li("If only one definition exists: word-frequency chart; otherwise: co-occurrence network.")
                 ),
                 br(),
                 selectizeInput("selectedTermWord", "Select Term:", choices = NULL, selected = ""),
                 sliderInput("frequencyThreshold", "Minimum Co-Occurrence Frequency:", min = 1, max = 20, value = 2),
                 helpText("If nothing shows, try lowering the threshold.")
               ),
               mainPanel(
                 width = 9,
                 h4("Word Co-Occurrence Visualisation"),
                 uiOutput("wordCooccurrencePlot", height = "600px")
               )
             )
    ),
    
    # Definition-Level Analysis #
    tabPanel("Definition-Level Analysis",
             sidebarLayout(
               sidebarPanel(
                 width = 3,
                 h4("Definition-Level Analysis"),
                 tags$ul(
                   tags$li("Select a term; the network updates automatically."),
                   tags$li("Edges reflect cosine similarity. Thicker = higher similarity."),
                   tags$li("Click a node to view the full definition.")
                 ),
                 tags$div(
                   style = "
    margin-top: 10px;
    padding: 10px;
    border-left: 4px solid #f39c12;
    background-color: #fff7e6;
    font-size: 13px;
  ",
                   tags$strong("Node legend"),
                   tags$ul(
                     tags$li(
                       HTML("⭐ <strong>Star-shaped node</strong>: definition sourced from FORRT")
                     ),
                     tags$li(
                       "Circular nodes: definitions from other sources (e.g., Wiktionary)"
                     )
                   )
                 ),
                 selectizeInput("selectedDefinitionTerm", "Select Term:", choices = NULL, selected = "")
               ),
               mainPanel(
                 width = 9,
                 h4("Definition Relationship Network"),
                 visNetworkOutput("definitionNetwork", height = "500px"),
                 h5("Selected Definition:"),
                 textOutput("nodeDefinition"),
                 br(),
                 strong("Source: "),
                 textOutput("nodeSource"),
                 br(),
                 strong("Link: "),
                 uiOutput("nodeHyperlink")
               )
             )
    ),
    
    # Term-Level Analysis #
    tabPanel("Term-Level Analysis",
             sidebarLayout(
               sidebarPanel(
                 width = 3,
                 h4("Term-Level Analysis"),
                 selectInput("termAnalysisMode", "Analysis Mode:",
                             choices = c("Word Co-Occurrence Network", "Clustering (Sentence Embeddings)", "Types & Tokens Analysis")
                 ),
                 
                 conditionalPanel(
                   condition = "input.termAnalysisMode == 'Word Co-Occurrence Network'",
                   tags$ul(
                     tags$li("Adjust the threshold to filter connections."),
                     tags$li("Select a term to highlight.")
                   ),
                   sliderInput("cooccurrenceThreshold", "Minimum Co-Occurrence:", min = 1, max = 50, value = 25),
                   selectizeInput("selectedTerm", "Highlight Term:", choices = NULL, selected = "")
                 ),
                 
                 conditionalPanel(
                   condition = "input.termAnalysisMode == 'Clustering (Sentence Embeddings)'",
                   tags$ul(tags$li("Select a term to highlight on the UMAP plot.")),
                   selectizeInput("highlightedTerm", "Highlight Term:", choices = NULL, selected = "")
                 ),
                 
                 conditionalPanel(
                   condition = "input.termAnalysisMode == 'Types & Tokens Analysis'",
                   div(
                     style = "margin: 10px 0;",
                     actionButton("generateTable", "Generate Table", icon = icon("table"),
                                  style = "width: 100%; font-size: 16px; padding: 10px 12px;")
                   ),
                   sliderInput("typesFilter", "Filter by Types:", min = 1, max = 100, value = c(1, 100)),
                   sliderInput("tokensFilter", "Filter by Tokens:", min = 1, max = 1000, value = c(1, 1000)),
                   sliderInput("ttrFilter", "Filter by Type-to-Token Ratio:", min = 0, max = 1, step = 0.01, value = c(0, 1))
                 )
               ),
               
               mainPanel(
                 width = 9,
                 
                 conditionalPanel(
                   condition = "input.termAnalysisMode == 'Word Co-Occurrence Network'",
                   h4("Word Co-Occurrence Network"),
                   visNetworkOutput("termNetwork", height = "500px"),
                   br(),
                   uiOutput("tableTitle"),
                   DTOutput("cooccurrenceTable", height = "400px")
                 ),
                 
                 conditionalPanel(
                   condition = "input.termAnalysisMode == 'Clustering (Sentence Embeddings)'",
                   h4("Clustering Visualisation"),
                   plotlyOutput("clusteringPlot", height = "400px"),
                   uiOutput("closestTermsTableTitle"),
                   DTOutput("closestTermsTable", height = "400px")
                 ),
                 
                 conditionalPanel(
                   condition = "input.termAnalysisMode == 'Types & Tokens Analysis'",
                   h4("Types & Tokens Analysis Visualisation"),
                   plotlyOutput("typesTokensPlot", height = "400px"),
                   hr(),
                   h4("Filtered data table"),
                   DTOutput("filteredTable")
                 )
               )
             )
    ),
    
    # About #
    tabPanel(
      "About",
      div(
        style = "padding: 20px;",
        
        h3("About Re-SearchTerms (FORRT Edition)"),
        
        p(
          "Re-SearchTerms (FORRT Edition) is an interactive Shiny application for exploring how key terms 
      in open scholarship, metascience, and research practice are defined across different sources."
        ),
        
        p(
          "The app enables users to compare definitions, examine relationships between terms and definitions, 
      and explore patterns in the language used to describe core concepts in contemporary research."
        ),
        
        tags$hr(),
        
        h3("Project Background"),
        
        p(
          "Re-SearchTerms was originally developed as part of the doctoral dissertation of Anna Yi Leung, 
      which examined conceptual variability and terminological ambiguity in open scholarship 
      and psychological science."
        ),
        
        p(
          "The FORRT Edition represents an adaptation of the original app for use with terminology 
      curated by the Framework for Open and Reproducible Research Training (FORRT), as well as entries from Wiktionary, 
      with the aim of supporting transparent discussion and reflection on research concepts."
        ),
        
        tags$hr(),
        
        h3("Preprint & Citation"),
        
        p(
          "A preprint describing the development and evaluation of Re-SearchTerms is available at:",
          tags$a(
            href = "https://osf.io/preprints/osf/qsp7x_v2",
            "https://osf.io/preprints/osf/qsp7x_v2",
            target = "_blank"
          )
        ),
        
        p("Suggested citation (APA):"),
        
        p(
          "Leung, A. Y., Kristanto, D., & Schmalz, X. (2025). Re-SearchTerms: A Shiny app for exploring terminology variations in psychology and metascience. OSF Preprints. https://osf.io/preprints/osf/qsp7x_v2"
        ),
        
        tags$hr(),
        
        h3("Project Leadership & Contributors"),
        
        p(
          strong("Project Lead: "),
          a("Anna Yi Leung", href = "https://msleungyi.github.io/mywebsite/", target = "_blank"),
          " (Ludwig-Maximilians-University of Munich, Germany)"
        ),
        
        p(
          strong("Co-Project Lead: "),
          a("Dr. Daniel Kristanto", href = "https://uol.de/psychologie/statistik/daniel-kristanto", target = "_blank"),
          " (Carl von Ossietzky Universität Oldenburg, Germany)"
        ),
        
        p(
          "Additional contributors may be acknowledged as the project evolves."
        )
      )
    )
  )
)

# Server #
server <- function(input, output, session) {
  
  # Define clusters' colours
  clusters <- sort(unique(df_byterm$cluster_name))
  if (length(clusters) <= 9) {
    pal <- brewer.pal(max(3, length(clusters)), "Set1")[seq_along(clusters)]
  } else {
    pal <- grDevices::hcl.colors(length(clusters), "Set 2")
  }
  cluster_colors <- setNames(pal, clusters)
  
  #################
  ## DATASET TAB ##
  #################
  
  filtered_data <- reactive({
    dat <- df_bydefinition %>%
      select(-def_clean, -source_type, everything()) %>%
      rename(
        "Definition ID" = def_ID,
        "ID" = ID,
        "Term" = term,
        "Source" = source,
        "Cluster Name" = cluster_name,
        "Retrieval Date" = retrieval_date,
        "Hyperlink" = hyperlink,
        "Definition" = definition
      )
    
    if (!is.null(input$filterCluster) && length(input$filterCluster) > 0) {
      dat <- dat %>% filter(`Cluster Name` %in% input$filterCluster)
    }
    if (!is.null(input$filterTerm) && length(input$filterTerm) > 0) {
      dat <- dat %>% filter(`Term` %in% input$filterTerm)
    }
    if (!is.null(input$filterSource) && length(input$filterSource) > 0) {
      dat <- dat %>% filter(`Source` %in% input$filterSource)
    }
    dat
  })
  
  observe({
    updateSelectInput(session, "filterCluster", choices = sort(unique(df_bydefinition$cluster_name)), selected = NULL)
  })
  
  observe({
    tmp <- df_bydefinition
    if (!is.null(input$filterCluster) && length(input$filterCluster) > 0) {
      tmp <- tmp %>% filter(cluster_name %in% input$filterCluster)
    }
    updateSelectInput(session, "filterTerm", choices = sort(unique(tmp$term)), selected = NULL)
  })
  
  observe({
    tmp <- df_bydefinition
    if (!is.null(input$filterCluster) && length(input$filterCluster) > 0) {
      tmp <- tmp %>% filter(cluster_name %in% input$filterCluster)
    }
    if (!is.null(input$filterTerm) && length(input$filterTerm) > 0) {
      tmp <- tmp %>% filter(term %in% input$filterTerm)
    }
    updateSelectInput(session, "filterSource", choices = sort(unique(tmp$source)), selected = NULL)
  })
  
  observeEvent(input$resetFilters, {
    updateSelectInput(session, "filterCluster", selected = NULL)
    updateSelectInput(session, "filterTerm", selected = NULL)
    updateSelectInput(session, "filterSource", selected = NULL)
  })
  
  output$dataTable <- renderDT({
    datatable(
      filtered_data(),
      options = list(
        pageLength = 10,
        scrollX = TRUE,
        dom = 'Blfrtip',
        buttons = c('copy', 'csv', 'excel', 'pdf'),
        columnDefs = list(list(targets = "_all", className = "dt-center"))
      ),
      rownames = FALSE
    )
  })
  
  output$downloadDatasetFiltered <- downloadHandler(
    filename = function() paste0("filtered_dataset_", Sys.Date(), ".csv"),
    content = function(file) write.csv(filtered_data(), file, row.names = FALSE)
  )
  
  #################################
  ## TERM CO-OCCURRENCE NETWORK  ##
  #################################
  
  term_pairs_full <- reactive({
    term_words <- df_bydefinition %>%
      group_by(term) %>%
      summarise(words = list(unique(unlist(strsplit(def_clean, "\\s+")))), .groups = "drop")
    
    term_pairs <- expand.grid(term_words$term, term_words$term, stringsAsFactors = FALSE)
    colnames(term_pairs) <- c("from", "to")
    term_pairs <- term_pairs[term_pairs$from != term_pairs$to, ]
    
    term_pairs <- term_pairs %>%
      rowwise() %>%
      mutate(pair_id = paste(sort(c(from, to)), collapse = "_")) %>%
      distinct(pair_id, .keep_all = TRUE) %>%
      ungroup() %>%
      select(-pair_id)
    
    term_pairs$weight <- mapply(function(x, y) {
      length(intersect(
        term_words$words[[which(term_words$term == x)]],
        term_words$words[[which(term_words$term == y)]]
      ))
    }, term_pairs$from, term_pairs$to)
    
    term_pairs
  })
  
  term_pairs_filtered <- reactive({
    req(input$cooccurrenceThreshold)
    term_pairs_full() %>% filter(weight >= input$cooccurrenceThreshold)
  })
  
  observe({
    cluster_terms <- df_byterm %>%
      filter(!is.na(cluster_name), cluster_name != "", !is.na(term), term != "") %>%
      group_by(cluster_name) %>%
      summarise(terms = list(sort(unique(as.character(term)))), .groups = "drop")
    
    choices_list <- list("(Select a term)" = "")
    for (i in seq_len(nrow(cluster_terms))) {
      choices_list[[cluster_terms$cluster_name[i]]] <- cluster_terms$terms[[i]]
    }
    
    updateSelectizeInput(session, "selectedTerm", choices = choices_list, selected = "", server = TRUE)
    updateSelectizeInput(session, "selectedDefinitionTerm", choices = choices_list, selected = "", server = TRUE)
    updateSelectizeInput(session, "selectedTermWord", choices = choices_list, selected = "", server = TRUE)
  })
  
  output$termNetwork <- renderVisNetwork({
    edges <- term_pairs_filtered()
    
    nodes <- df_byterm %>%
      select(term, cluster_name) %>%
      distinct() %>%
      rename(id = term) %>%
      mutate(
        label = id,
        group = cluster_name,
        color = cluster_colors[cluster_name],
        size = 15
      )
    
    visNetwork(nodes, edges, width = "100%", height = "800px") %>%
      visNodes(shape = "dot", font = list(size = 18), color = list(highlight = "orange")) %>%
      visEdges(smooth = FALSE, color = list(highlight = "orange")) %>%
      visOptions(highlightNearest = list(enabled = TRUE, degree = 1, hover = TRUE))
  })
  
  observeEvent(input$selectedTerm, {
    req(input$selectedTerm)
    if (input$selectedTerm == "") return()
    
    selected_edges <- term_pairs_full() %>%
      filter(from == input$selectedTerm | to == input$selectedTerm) %>%
      mutate(connected_term = ifelse(from == input$selectedTerm, to, from)) %>%
      filter(!is.na(connected_term) & weight > 0) %>%
      arrange(desc(weight))
    
    cooccurrence_data <- selected_edges %>%
      left_join(df_byterm, by = c("connected_term" = "term")) %>%
      select(
        Term = connected_term,
        `Cluster Name` = cluster_name,
        `No. of Co-Occurring Words` = weight
      )
    
    visNetworkProxy("termNetwork") %>%
      visSelectNodes(id = input$selectedTerm) %>%
      visFocus(id = input$selectedTerm, scale = 1.5)
    
    output$cooccurrenceTable <- renderDT({
      req(nrow(cooccurrence_data) > 0)
      datatable(
        cooccurrence_data,
        options = list(dom = 't', scrollX = TRUE, scrollY = "400px", paging = FALSE),
        rownames = FALSE
      )
    })
  })
  
  output$tableTitle <- renderUI({
    req(input$selectedTerm)
    if (input$selectedTerm == "") return(NULL)
    h3(paste("Terms with co-occurring words with", input$selectedTerm, "(frequency in descending order):"))
  })
  
  ######################
  ## CLUSTERING GRAPH ##
  ######################
  
  observe({
    df_umap2 <- df_umap %>%
      filter(!is.na(term), term != "", !is.na(cluster_name), cluster_name != "")
    
    dropdown_choices <- split(as.character(df_umap2$term), as.character(df_umap2$cluster_name))
    dropdown_choices <- c(list("(Select a term)" = ""), dropdown_choices)
    
    updateSelectizeInput(session, "highlightedTerm", choices = dropdown_choices, selected = "", server = TRUE)
  })
  
  filtered_umap <- reactive({
    req(input$highlightedTerm)
    df_umap %>% mutate(is_selected = term == input$highlightedTerm)
  })
  
  output$clusteringPlot <- renderPlotly({
    req(filtered_umap())
    d <- filtered_umap()
    
    plot_ly() %>%
      add_trace(
        data = d %>% filter(!is_selected),
        x = ~UMAP1, y = ~UMAP2,
        color = ~cluster_name,
        text = ~paste("Term:", term, "<br>Cluster:", cluster_name),
        hoverinfo = "text",
        type = "scatter", mode = "markers",
        marker = list(size = 10, opacity = 0.7)
      ) %>%
      add_trace(
        data = d %>% filter(is_selected),
        x = ~UMAP1, y = ~UMAP2,
        color = ~cluster_name,
        text = ~paste("Term:", term, "<br>Cluster:", cluster_name),
        hoverinfo = "text",
        type = "scatter", mode = "markers",
        marker = list(size = 15, opacity = 1, line = list(width = 3, color = "black"))
      ) %>%
      layout(
        title = "Clustering Graph of Terms (Dimensionality Reduced Using UMAP)",
        xaxis = list(title = "UMAP Dimension 1"),
        yaxis = list(title = "UMAP Dimension 2")
      )
  })
  
  output$closestTermsTableTitle <- renderUI({
    if (is.null(input$highlightedTerm) || input$highlightedTerm == "") return(h4("No term selected"))
    h4(paste("Closest terms to:", input$highlightedTerm))
  })
  
  output$closestTermsTable <- renderDT({
    req(input$highlightedTerm)
    if (input$highlightedTerm == "") return(datatable(data.frame()))
    
    # If cosine_similarity exists in df_umap, use it; otherwise just show same-cluster neighbors
    if ("cosine_similarity" %in% names(df_umap)) {
      closest_terms <- df_umap %>%
        filter(term != input$highlightedTerm) %>%
        arrange(desc(cosine_similarity)) %>%
        head(20) %>%
        select(term, cluster_name, cosine_similarity)
    } else {
      this_cluster <- df_umap %>%
        filter(term == input$highlightedTerm) %>%
        pull(cluster_name) %>%
        unique()
      
      closest_terms <- df_umap %>%
        filter(term != input$highlightedTerm, cluster_name %in% this_cluster) %>%
        head(20) %>%
        select(term, cluster_name)
    }
    
    datatable(
      closest_terms,
      options = list(dom = 't', scrollX = TRUE, scrollY = "400px", paging = FALSE),
      rownames = FALSE
    )
  })
  
  ####################
  ## TYPES & TOKENS ##
  ####################
  
  observe({
    if (!all(c("types", "tokens", "type_to_token_ratio") %in% names(df_byterm))) return()
    
    updateSliderInput(session, "typesFilter",
                      min = 1, max = max(df_byterm$types, na.rm = TRUE),
                      value = c(1, max(df_byterm$types, na.rm = TRUE))
    )
    updateSliderInput(session, "tokensFilter",
                      min = 1, max = max(df_byterm$tokens, na.rm = TRUE),
                      value = c(1, max(df_byterm$tokens, na.rm = TRUE))
    )
    updateSliderInput(session, "ttrFilter",
                      min = 0, max = max(df_byterm$type_to_token_ratio, na.rm = TRUE),
                      value = c(0, max(df_byterm$type_to_token_ratio, na.rm = TRUE))
    )
  })
  
  filtered3DData <- reactive({
    req(input$typesFilter, input$tokensFilter, input$ttrFilter)
    req(all(c("types", "tokens", "type_to_token_ratio") %in% names(df_byterm)))
    
    df_byterm %>%
      filter(
        types >= input$typesFilter[1], types <= input$typesFilter[2],
        tokens >= input$tokensFilter[1], tokens <= input$tokensFilter[2],
        type_to_token_ratio >= input$ttrFilter[1], type_to_token_ratio <= input$ttrFilter[2]
      )
  })
  
  output$typesTokensPlot <- renderPlotly({
    req(filtered3DData())
    d <- filtered3DData()
    
    plot_ly(
      data = d,
      x = ~tokens, y = ~types, z = ~type_to_token_ratio,
      color = ~cluster_name,
      text = ~paste("Term:", term, "<br>Cluster:", cluster_name),
      hoverinfo = "text",
      type = "scatter3d", mode = "markers",
      marker = list(opacity = 0.8, line = list(width = 1, color = "black"))
    ) %>%
      layout(
        title = list(
          text = "Types, Tokens & Type-to-Token Ratio",
          y = 0.95,
          yanchor = "top"
        ),
        margin = list(
          t = 40,   
          b = 20,
          l = 20,
          r = 20
        ),
        scene = list(
          aspectmode = "cube",
          aspectratio = list(x = 1.2, y = 1.2, z = 0.8),
          xaxis = list(title = "Tokens"),
          yaxis = list(title = "Types"),
          zaxis = list(title = "Type-to-Token Ratio")
        )
      )
  })
  
  observeEvent(input$generateTable, {
    d <- filtered3DData()
    
    output$filteredTable <- renderDT({
      req(nrow(d) > 0)
      datatable(
        d %>% select(term, cluster_name, total_definitions, types, tokens, type_to_token_ratio, avg_similarity),
        options = list(dom = 't', scrollX = TRUE, scrollY = "400px", paging = FALSE),
        rownames = FALSE
      )
    })
  })
  
  ########################
  ## DEFINITION NETWORK ##
  ########################
  
  clickedNode <- reactiveVal(NULL)
  
  filteredDefinitions <- reactive({
    req(input$selectedDefinitionTerm)
    if (input$selectedDefinitionTerm == "") return(NULL)
    
    defs_for_term <- df_bydefinition %>%
      filter(term == input$selectedDefinitionTerm) %>%
      pull(def_ID)
    
    pairwise_filtered <- pairwise_cosine_similarity %>%
      filter(def_ID1 %in% defs_for_term | def_ID2 %in% defs_for_term)
    
    if (nrow(pairwise_filtered) == 0) {
      # single-node fallback
      one_def <- df_bydefinition %>%
        filter(term == input$selectedDefinitionTerm) %>%
        slice(1) %>%
        select(def_ID, term, cluster_name)
      
      return(list(
        edges = data.frame(from = character(0), to = character(0), weight = numeric(0), width = numeric(0)),
        nodes = data.frame(
          id = one_def$def_ID,
          label = one_def$def_ID,
          title = input$selectedDefinitionTerm,
          cluster_name = one_def$cluster_name,
          color = cluster_colors[one_def$cluster_name],
          stringsAsFactors = FALSE
        )
      ))
    }
    
    edges <- pairwise_filtered %>%
      filter(!is.na(cosine_similarity)) %>%
      transmute(from = def_ID1, to = def_ID2, weight = cosine_similarity)
    
    if (nrow(edges) > 0 && max(edges$weight) > min(edges$weight)) {
      edges <- edges %>%
        mutate(width = 2 + (weight - min(weight)) / (max(weight) - min(weight)) * 15)
    } else {
      edges$width <- 2
    }
    
    node_ids <- unique(c(edges$from, edges$to))
    
    nodes <- df_bydefinition %>%
      filter(def_ID %in% c(edges$from, edges$to) | term == input$selectedDefinitionTerm) %>%
      transmute(
        id = def_ID,
        label = def_ID,
        title = paste0("Source: ", source),
        cluster_name = cluster_name,
        source = source,
        is_forrt = tolower(source) == "forrt"
      ) %>%
      mutate(
        color.background = unname(cluster_colors[cluster_name]),
        # give FORRT a strong outline
        color.border = ifelse(is_forrt, "black", "gray"),
        borderWidth = ifelse(is_forrt, 4, 1),
        size = ifelse(is_forrt, 28, 20),
        shape = ifelse(is_forrt, "star", "dot")
      )
    
    list(edges = edges, nodes = nodes)
  })
  
  output$definitionNetwork <- renderVisNetwork({
    net <- filteredDefinitions()
    req(net)
    
    visNetwork(net$nodes, net$edges, width = "100%", height = "500px") %>%
      visNodes(shape = "dot", size = 20, font = list(size = 16)) %>%
      visEdges(color = list(color = "gray", highlight = "pink"), smooth = TRUE, width = ~width) %>%
      visOptions(highlightNearest = list(enabled = TRUE, degree = 1, hover = TRUE)) %>%
      visInteraction(hover = TRUE, tooltipDelay = 0, dragNodes = FALSE) %>%
      visPhysics(stabilization = TRUE, solver = "forceAtlas2Based") %>%
      visEvents(click = "function(nodes){ Shiny.onInputChange('clicked_node', nodes.nodes[0]); }")
  })
  
  observeEvent(input$clicked_node, {
    clickedNode(input$clicked_node)
    if (!is.null(input$clicked_node) && input$clicked_node != "") {
      visNetworkProxy("definitionNetwork") %>%
        visUpdateNodes(nodes = data.frame(id = input$clicked_node, color = "orange"))
    }
  })
  
  output$nodeDefinition <- renderText({
    req(clickedNode())
    df_bydefinition %>%
      filter(def_ID == clickedNode()) %>%
      pull(definition) %>%
      { if (length(.) == 0) "No definition available." else .[1] }
  })
  
  output$nodeSource <- renderText({
    req(clickedNode())
    src <- df_bydefinition %>%
      filter(def_ID == clickedNode()) %>%
      pull(source)
    
    if (length(src) == 0 || is.na(src) || !nzchar(src)) return("Unknown")
    src
  })
  
  output$nodeHyperlink <- renderUI({
    req(clickedNode())
    url <- df_bydefinition %>%
      filter(def_ID == clickedNode()) %>%
      pull(hyperlink)
    
    if (length(url) == 0 || is.na(url) || !nzchar(url)) {
      return(tags$span("No link available"))
    }
    
    tags$div(
      tags$a("Open original source", href = url, target = "_blank", rel = "noopener"),
      tags$br(),
      tags$small(url)
    )
  })
  
  ################################
  ## WORD CO-OCCURRENCE (TERM)  ##
  ################################
  
  wordCooccurrence <- reactive({
    req(input$selectedTermWord)
    req(input$frequencyThreshold)
    
    defs <- df_bydefinition %>%
      filter(term == input$selectedTermWord) %>%
      mutate(def_clean = trimws(as.character(def_clean))) %>%
      filter(!is.na(def_clean) & nzchar(def_clean)) %>%
      transmute(def_id = def_ID, text = def_clean)
    
    # Show message if no usable cleaned definition is available for a given term
    if (nrow(defs) == 0) {
      return(list(type = "empty", data = NULL, msg = "No usable cleaned definition text for this term."))
    }
    
    tokens <- tibble::tibble(def_id = defs$def_id, text = defs$text) %>%
      tidytext::unnest_tokens(word, text)
    
    if (nrow(tokens) == 0) {
      return(list(type = "empty", data = NULL, msg = "No tokens extracted for this term."))
    }
    
    # 1 definition => frequency chart
    if (dplyr::n_distinct(defs$def_id) == 1) {
      freqs <- tokens %>%
        count(word, sort = TRUE) %>%
        slice_head(n = 30)
      return(list(type = "frequency", data = freqs))
    }
    
    # 2+ definitions => co-occurrence network across definitions of the same term
    cooc <- tokens %>%
      widyr::pairwise_count(word, def_id, sort = TRUE) %>%
      filter(n >= input$frequencyThreshold)
    
    if (nrow(cooc) == 0) {
      return(list(type = "empty", data = NULL,
                  msg = "No co-occurrences at this threshold. Try lowering the slider."))
    }
    
    list(type = "network", data = cooc)
  })
  
  output$frequencyPlot <- renderPlotly({
    res <- wordCooccurrence()
    req(res)
    req(res$type == "frequency")
    
    selected_cluster <- df_bydefinition %>%
      filter(term == input$selectedTermWord) %>%
      pull(cluster_name) %>%
      unique()
    
    bar_color <- if (length(selected_cluster) > 0 && selected_cluster[1] %in% names(cluster_colors)) {
      cluster_colors[selected_cluster[1]]
    } else "gray"
    
    plot_ly(
      data = res$data,
      x = ~reorder(word, -n),
      y = ~n,
      type = "bar",
      marker = list(color = bar_color),
      text = ~paste("Frequency:", n),
      hoverinfo = "text"
    ) %>%
      layout(
        title = paste("Word Frequency for Term:", input$selectedTermWord),
        xaxis = list(title = "Words"),
        yaxis = list(title = "Frequency", tickformat = ",d")
      )
  })
  
  output$cooccurrenceNetwork <- renderVisNetwork({
    res <- wordCooccurrence()
    req(res)
    req(res$type == "network")
    
    coocc <- res$data
    nodes <- tibble(id = unique(c(coocc$item1, coocc$item2))) %>%
      mutate(label = id, size = 10)
    
    selected_cluster <- df_bydefinition %>%
      filter(term == input$selectedTermWord) %>%
      pull(cluster_name) %>%
      unique()
    
    node_color <- if (length(selected_cluster) > 0 && selected_cluster[1] %in% names(cluster_colors)) {
      cluster_colors[selected_cluster[1]]
    } else "gray"
    
    nodes <- nodes %>% mutate(color = node_color)
    
    edges <- coocc %>% rename(from = item1, to = item2, width = n)
    
    visNetwork(nodes, edges) %>%
      visNodes(shape = "dot", color = list(background = nodes$color, border = "black"), font = list(size = 14)) %>%
      visEdges(smooth = TRUE, color = list(color = "gray", highlight = "orange")) %>%
      visOptions(highlightNearest = list(enabled = TRUE, degree = 1)) %>%
      visInteraction(navigationButtons = TRUE)
  })
  
  output$wordCooccurrencePlot <- renderUI({
    result <- wordCooccurrence()
    
    if (result$type == "frequency") {
      plotlyOutput("frequencyPlot", height = "600px")
    } else if (result$type == "network") {
      visNetworkOutput("cooccurrenceNetwork", height = "600px")
    } else {
      div(style = "padding: 10px; color: #555;", result$msg)
    }
  })
}

#############
## RUN APP ##
#############
shinyApp(ui = ui, server = server)
