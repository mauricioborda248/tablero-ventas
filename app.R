library(shiny)
library(ggplot2)

# Función propia en R base para leer archivos .xlsx sin depender de paquetes externos
leer_excel_base <- function(ruta) {
  temp_dir <- tempfile()
  unzip(ruta, exdir = temp_dir)
  
  # Leer textos compartidos (sharedStrings.xml) si existen
  ss_path <- file.path(temp_dir, "xl", "sharedStrings.xml")
  strings <- character(0)
  if (file.exists(ss_path)) {
    ss_txt <- paste(readLines(ss_path, warn = FALSE, encoding = "UTF-8"), collapse = "")
    si_matches <- gregexpr("<si>.*?</si>", ss_txt)
    si_blocks <- regmatches(ss_txt, si_matches)[[1]]
    strings <- sapply(si_blocks, function(b) {
      t_matches <- gregexpr("<t[^>]*>(.*?)</t>", b)
      t_parts <- regmatches(b, t_matches)[[1]]
      clean <- gsub("<[^>]+>", "", t_parts)
      paste(clean, collapse = "")
    }, USE.NAMES = FALSE)
  }
  
  # Leer la primera hoja (sheet1.xml)
  sheet_path <- file.path(temp_dir, "xl", "worksheets", "sheet1.xml")
  sh_txt <- paste(readLines(sheet_path, warn = FALSE, encoding = "UTF-8"), collapse = "")
  row_matches <- gregexpr("<row[^>]*>.*?</row>", sh_txt)
  rows <- regmatches(sh_txt, row_matches)[[1]]
  
  tabla <- lapply(rows, function(r) {
    c_matches <- gregexpr("<c[^>]*>.*?</c>", r)
    cells <- regmatches(r, c_matches)[[1]]
    sapply(cells, function(cell) {
      val <- sub(".*<v>(.*?)</v>.*", "\\1", cell)
      if (!grepl("<v>", cell)) return("")
      if (grepl('t="s"', cell)) {
        return(strings[as.integer(val) + 1])
      } else {
        return(val)
      }
    }, USE.NAMES = FALSE)
  })
  
  df <- as.data.frame(do.call(rbind, tabla[-1]), stringsAsFactors = FALSE)
  names(df) <- tabla[[1]]
  return(df)
}

# 1. INTERFAZ DE USUARIO
ui <- fluidPage(
  titlePanel("Tablero de Control de Ventas"),
  
  sidebarLayout(
    sidebarPanel(
      fileInput("archivo", "1. Sube tu archivo de ventas (Excel o CSV):", 
                accept = c(".xlsx", ".csv")),
      uiOutput("filtro_categoria"),
      helpText("Usa la plantilla oficial con las columnas: Fecha, Categoria, Producto, Unidades, Precio_Unitario")
    ),
    
    mainPanel(
      h3("Resumen Ejecutivo"),
      fluidRow(
        column(6, wellPanel(h4("Ingresos Totales:"), textOutput("total_ingresos"))),
        column(6, wellPanel(h4("Unidades Vendidas:"), textOutput("total_unidades")))
      ),
      h3("Ingresos por Producto"),
      plotOutput("grafico_ventas"),
      h3("Detalle de Datos"),
      tableOutput("tabla_datos")
    )
  )
)

# 2. SERVIDOR
server <- function(input, output) {
  
  datos_crudos <- reactive({
    req(input$archivo)
    ext <- tolower(tools::file_ext(input$archivo$name))
    
    if (ext == "xlsx") {
      df <- leer_excel_base(input$archivo$datapath)
    } else {
      primera_linea <- readLines(input$archivo$datapath, n = 1)
      sep <- ifelse(grepl(";", primera_linea), ";", ",")
      df <- read.csv(input$archivo$datapath, sep = sep)
    }
    
    df$Unidades <- as.numeric(df$Unidades)
    df$Precio_Unitario <- as.numeric(df$Precio_Unitario)
    df$Total <- df$Unidades * df$Precio_Unitario
    return(df)
  })
  
  output$filtro_categoria <- renderUI({
    req(datos_crudos())
    categorias <- c("Todas", unique(datos_crudos()$Categoria))
    selectInput("cat_elegida", "2. Filtrar por Categoría:", choices = categorias)
  })
  
  datos_filtrados <- reactive({
    req(datos_crudos(), input$cat_elegida)
    df <- datos_crudos()
    if (input$cat_elegida == "Todas") {
      return(df)
    } else {
      return(df[df$Categoria == input$cat_elegida, ])
    }
  })
  
  output$total_ingresos <- renderText({
    total <- sum(datos_filtrados()$Total, na.rm = TRUE)
    paste0("$", format(total, big.mark = ",", scientific = FALSE))
  })
  
  output$total_unidades <- renderText({
    sum(datos_filtrados()$Unidades, na.rm = TRUE)
  })
  
  output$grafico_ventas <- renderPlot({
    ggplot(datos_filtrados(), aes(x = reorder(Producto, Total), y = Total, fill = Categoria)) +
      geom_col() +
      coord_flip() +
      labs(x = "Producto", y = "Ingresos ($)", title = "Rendimiento por Producto") +
      theme_minimal(base_size = 14)
  })
  
  output$tabla_datos <- renderTable({
    datos_filtrados()
  })
}

# 3. EJECUTAR LA APLICACIÓN
shinyApp(ui = ui, server = server)
