# app.R
library(shiny)
library(quanteda)
library(quanteda.textplots)
library(rsconnect)

# load precomputed artifacts (zero Google auth here)
dfm_all <- readRDS("data/dfm_all.rds")
meta    <- readRDS("data/meta.rds")


# Labels shown to users
preg_label <- c(
  "positivo_dir"   = "¿Qué aspectos positivos destacas del trabajo del actual Directorio?",
  "mejora_dir"     = "¿Qué aspectos creen que se podrían mejorar en el funcionamiento del actual Directorio?",
  "positivo_grupo" = "¿Qué aspectos positivos destacan del trabajo realizado por su Grupo?",
  "mejora_grupo"   = "¿Qué aspectos creen que se podrían mejorar en el funcionamiento de su Grupo de Trabajo?",
  "opion_club"     = "¿Cuál es tu opinión respecto al funcionamiento del club?",  # typo-safe below
  "opinion_club"   = "¿Cuál es tu opinión respecto al funcionamiento del club?",
  "mejora_club"    = "¿Qué crees que debería mejorar en el actual funcionamiento del club?"
)
# choices for dropdown
preg_choices <- setNames(names(preg_label), preg_label)

# domain → preguntas
domain_map <- list(
  grupo = c("positivo_grupo", "mejora_grupo"),
  dir   = c("positivo_dir",   "mejora_dir"),
  club  = c("opinion_club",   "mejora_club")
)

# helper: map a single pregunta key to its domain
preg_domain <- function(key) {
  if (grepl("_grupo$", key)) return("grupo")
  if (grepl("_dir$",   key)) return("dir")
  if (grepl("_club$",  key)) return("club")
  return(NA_character_)
}

ui <- fluidPage(
  tags$head(tags$style(HTML("
    .app-subtitle { margin-top: -10px; margin-left: 14px; color: #6c757d; }
  "))),
  titlePanel("Asamblea CSD ER 06/09/2025", windowTitle = "Nubes de palabras"),
  div(class = "app-subtitle",
      "Explorador de resultados cualitativos de preguntas abiertas a través de nubes por pregunta y dominios (grupo / directorio / club)."),
  sidebarLayout(
    sidebarPanel(
      selectInput("preg", "Pregunta:", choices = preg_choices,
                  selected = "positivo_grupo"),
      checkboxInput("combinar_dominio", "Combinar (mismo dominio: preguntas sobre directorio, grupos de trabajo, o el club en general)", FALSE),
      checkboxInput("combinar_todo", "Combinar todas las preguntas", FALSE),
      sliderInput("max_words", "Máx. palabras",
                  min = 20, max = 120, value = 100, step = 5)
    ),
    mainPanel(plotOutput("cloud", height = 520))
  )
)

server <- function(input, output, session) {
  
  # which preguntas are currently selected (single, domain-combined, or all)
  selected_preguntas <- reactive({
    # combine-all overrides domain combine
    if (isTRUE(input$combinar_todo)) {
      # unname to drop list names; flatten to a character vector
      return(unname(unlist(domain_map, use.names = FALSE)))
    }
    
    if (isTRUE(input$combinar_dominio)) {
      dom <- preg_domain(input$preg)
      if (!is.na(dom)) return(domain_map[[dom]])
    }
    
    # default: just the single selected pregunta
    input$preg
  }) %>% bindCache(input$preg, input$combinar_dominio, input$combinar_todo)
  
  sub_dfm <- reactive({
    keys <- selected_preguntas()
    
    # subset by selected preguntas
    x <- dfm_subset(dfm_all, pregunta %in% keys)
    
    # auto-exclude "No participo..." ONLY if any *_grupo is in play
    if (any(grepl("_grupo$", keys))) {
      x <- dfm_subset(x, equipo != "No participo en ningún equipo de trabajo")
    }
    
    x
  }) %>% bindCache(input$preg, input$combinar_dominio, input$combinar_todo)
  
  output$cloud <- renderPlot({
    x <- sub_dfm()
    validate(need(nfeat(x) > 0, "No hay términos suficientes para mostrar."))
    
    textplot_wordcloud(x, max_words = input$max_words)
    
    # dynamic title
    lab <- if (isTRUE(input$combinar_todo)) {
      "Todas las preguntas (combinadas)"
    } else if (isTRUE(input$combinar_dominio)) {
      dom <- preg_domain(input$preg)
      switch(dom,
             "grupo" = "Grupo: positivo + mejora",
             "dir"   = "Directorio: positivo + mejora",
             "club"  = "Club: opinión + mejora",
             preg_label[[input$preg]]
      )
    } else {
      preg_label[[input$preg]]
    }
  
  }) %>% bindCache(input$preg, input$combinar_dominio, input$combinar_todo, input$max_words)
}

shinyApp(ui, server)



