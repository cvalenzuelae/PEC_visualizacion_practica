# app.R
library(shiny)
library(plotly)
library(dplyr)
library(tidyr)
library(readxl)
library(stringr)
library(shinythemes)

# ---------- Utilidades ----------
ajustar_eje_y <- function(valores, titulo = "Cantidad") {
  max_val <- suppressWarnings(max(valores, na.rm = TRUE))
  if (is.infinite(max_val) || is.na(max_val)) {
    list(title = titulo)
  } else if (max_val > 12000000) {
    list(title = titulo, range = c(0, 1000000))
  } else {
    list(title = titulo)
  }
}
first_non_na <- function(x) {
  idx <- which(!is.na(x))
  if (length(idx) == 0) return(NA)
  x[idx[1]]
}

# ---------- Carga de datos ----------
df <- read_excel("archivo_final_practica2.xlsx")

# ---------- Limpieza ----------
df <- df %>%
  mutate(
    comuna = tolower(str_trim(COMUNA)),
    nombre_candidato = str_trim(as.character(nombre_candidato)),
    votos_preliminares = suppressWarnings(as.numeric(votos_preliminares)),
    mujeres = suppressWarnings(as.numeric(`Cantidad de Mujeres`)),
    hombres = suppressWarnings(as.numeric(`Cantidad de Hombres`)),
    tasa = suppressWarnings(as.numeric(gsub(",", ".", tasa))),
    idh = suppressWarnings(as.numeric(IDH)),
    densidad = suppressWarnings(as.numeric(Densidad)),
    poblacion = suppressWarnings(as.numeric(Población)),
    electores = suppressWarnings(as.numeric(electores))
  ) %>%
  filter(!is.na(comuna), comuna != "",
         !is.na(nombre_candidato), nombre_candidato != "",
         !is.na(votos_preliminares))

cols_edades <- names(df)[grepl("^Edad", names(df))]

# ---------- UI ----------
ui <- fluidPage(
  theme = shinytheme("cerulean"),
  tags$head(tags$style(HTML("
    .tabbable > .nav-tabs {margin-bottom: 20px;}
    .well {background-color: #f8f9fa; border: 1px solid #e5e5e5;}
    .shiny-output-error {color: #b00020;}
  "))),
  titlePanel(div(
    style = "display:flex; align-items:center; gap:10px;",
    tags$span(icon("chart-bar"), style = "font-size:24px;"),
    tags$span("Dashboard Electoral y Demográfico")
  )),
  sidebarLayout(
    sidebarPanel(
      h4(tags$span(icon("filter")), "Filtros"),
      selectizeInput("comunas", "Selecciona comuna(s):",
                     choices = c("Todas", sort(unique(df$comuna))),
                     multiple = TRUE, selected = "Todas"),
      selectizeInput("candidatos", "Selecciona candidato(s):",
                     choices = c("Todos", sort(unique(df$nombre_candidato))),
                     multiple = TRUE, selected = "Todos"),
      hr(),
      helpText("Usa los filtros para explorar patrones por comuna y candidato.")
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("Resumen", verbatimTextOutput("resumen")),
        tabPanel("Electores por sexo", plotlyOutput("plot_sexo")),
        tabPanel("Distribución etaria", plotlyOutput("plot_edades")),
        tabPanel("Votos por candidato", plotlyOutput("plot_votos")),
        tabPanel("Votos vs tasa", plotlyOutput("plot_votos_tasa")),
        tabPanel("Votos vs IDH", plotlyOutput("plot_votos_idh")),
        tabPanel("Votos vs población", plotlyOutput("plot_votos_poblacion")),
        tabPanel("Votos vs densidad", plotlyOutput("plot_votos_densidad")),
        tabPanel("Participación (boxplot)", plotlyOutput("plot_participacion")),
        tabPanel("Estructura etaria apilada", plotlyOutput("plot_etaria_apilada")),
        tabPanel("Votos vs electores", plotlyOutput("plot_votos_electores")),
        tabPanel("Correlación por candidato", verbatimTextOutput("correlacion"))
      )
    )
  )
)

# ---------- Server ----------
server <- function(input, output, session) {
  
  base_filtrada <- reactive({
    d <- df
    if (!("Todas" %in% input$comunas)) {
      d <- d %>% filter(comuna %in% input$comunas)
    }
    if (!("Todos" %in% input$candidatos)) {
      d <- d %>% filter(nombre_candidato %in% input$candidatos)
    }
    d
  })
  
  interpretar <- function(r) {
    if (is.na(r)) return("Sin datos suficientes")
    if (abs(r) < 0.3) "Débil"
    else if (abs(r) < 0.6) "Media"
    else "Fuerte"
  }
  
  # ---------- Resumen ----------
  output$resumen <- renderPrint({
    d <- base_filtrada()
    total_votos <- sum(d$votos_preliminares, na.rm = TRUE)
    total_electores <- d %>%
      group_by(comuna) %>%
      summarise(e = first_non_na(electores), .groups = "drop") %>%
      summarise(total = sum(e, na.rm = TRUE), .groups = "drop") %>%
      pull(total)
    
    cat("Comunas seleccionadas:", paste(unique(d$comuna), collapse = ", "), "\n",
        "Candidatos seleccionados:", paste(unique(d$nombre_candidato), collapse = ", "), "\n",
        "Total votos preliminares:", format(total_votos, big.mark = ","), "\n",
        "Total electores:", format(total_electores, big.mark = ","))
  })
  
  # ---------- Electores por sexo ----------
  output$plot_sexo <- renderPlotly({
    d <- base_filtrada() %>%
      group_by(comuna) %>%
      summarise(Hombres = first_non_na(hombres),
                Mujeres = first_non_na(mujeres),
                .groups = "drop") %>%
      pivot_longer(cols = c(Hombres, Mujeres), names_to = "sexo", values_to = "cantidad")
    
    plot_ly(d, x = ~comuna, y = ~cantidad, color = ~sexo, colors = c("#1f77b4", "#e377c2")) %>%
      add_bars() %>%
      layout(title = "Electores por sexo por comuna",
             xaxis = list(title = "Comuna"),
             yaxis = ajustar_eje_y(d$cantidad, "Cantidad"),
             legend = list(orientation = "h", x = 0.3, y = -0.2))
  })
  
  # ---------- Distribución etaria ----------
  output$plot_edades <- renderPlotly({
    validate(need(length(cols_edades) > 0, "No hay columnas de edad en el dataset."))
    d <- base_filtrada() %>%
      group_by(comuna) %>%
      summarise(across(all_of(cols_edades), ~first_non_na(as.numeric(.)), .names = "{.col}"),
                .groups = "drop") %>%
      pivot_longer(cols = all_of(cols_edades), names_to = "rango", values_to = "cantidad")
    
    plot_ly(d, x = ~cantidad, y = ~rango, color = ~comuna, colors = "Set2") %>%
      add_bars(orientation = "h") %>%
      layout(title = "Distribución etaria por comuna",
             xaxis = ajustar_eje_y(d$cantidad, "Cantidad"),
             yaxis = list(title = "Rango etario"),
             legend = list(orientation = "h", x = 0.3, y = -0.2))
  })
  
  # ---------- Votos por candidato ----------
  output$plot_votos <- renderPlotly({
    d <- base_filtrada() %>%
      group_by(nombre_candidato) %>%
      summarise(votos = sum(votos_preliminares, na.rm = TRUE), .groups = "drop")
    
    plot_ly(d, x = ~nombre_candidato, y = ~votos, color = ~nombre_candidato, colors = "Dark2") %>%
      add_bars() %>%
      layout(title = "Votos por candidato",
             xaxis = list(title = "Candidato"),
             yaxis = ajustar_eje_y(d$votos, "Votos"),
             showlegend = FALSE)
  })
  
  # ---------- Helper: correlación ----------
  correlacion_plot <- function(var, titulo, xlabel) {
    d <- base_filtrada() %>%
      group_by(nombre_candidato, comuna) %>%
      summarise(votos = sum(votos_preliminares, na.rm = TRUE),
                indicador = first_non_na(.data[[var]]),
                .groups = "drop") %>%
      filter(!is.na(indicador), votos > 0)
    
    if (nrow(d) == 0) {
      plotly_empty(type = "scatter", mode = "markers") %>%
        layout(title = paste0(titulo, " (sin datos suficientes)"),
               xaxis = list(title = xlabel),
               yaxis = list(title = "Votos"))
    } else {
      r <- suppressWarnings(cor(d$votos, d$indicador, use = "complete.obs"))
      plot_ly(d, x = ~indicador, y = ~votos, text = ~comuna) %>%
        add_markers(color = ~nombre_candidato, colors = "Set1") %>%
        layout(title = paste0(titulo, " (r=", round(r, 3), " - ", interpretar(r), ")"),
               xaxis = list(title = xlabel),
               yaxis = ajustar_eje_y(d$votos, "Votos"),
               legend = list(orientation = "h", x = 0.3, y = -0.2))
    }
  }
  
  # ---------- Gráficos de correlación ----------
  output$plot_votos_tasa <- renderPlotly({
    correlacion_plot("tasa", "Relación votos vs tasa", "Tasa promedio por comuna")
  })
  output$plot_votos_idh <- renderPlotly({
    correlacion_plot("idh", "Relación votos vs IDH", "IDH promedio por comuna")
  })
  output$plot_votos_poblacion <- renderPlotly({
    correlacion_plot("poblacion", "Relación votos vs población", "Población total por comuna")
  })
  output$plot_votos_densidad <- renderPlotly({
    correlacion_plot("densidad", "Relación votos vs densidad", "Densidad promedio por comuna")
  })
  
  # ---------- Participación (boxplot) ----------
  output$plot_participacion <- renderPlotly({
    d <- base_filtrada() %>%
      group_by(comuna) %>%
      summarise(
        votos = sum(votos_preliminares, na.rm = TRUE),
        electores = first_non_na(electores),
        .groups = "drop"
      ) %>%
      mutate(participacion = ifelse(electores > 0, votos / electores * 100, NA_real_)) %>%
      filter(!is.na(participacion))
    
    plot_ly(d, y = ~participacion, x = ~comuna, type = "box", boxpoints = "all",
            jitter = 0.3, pointpos = -1.8) %>%
      layout(title = "Participación electoral (%) por comuna",
             xaxis = list(title = "Comuna"),
             yaxis = list(title = "Participación (%)"))
  })
  
  # ---------- Estructura etaria apilada ----------
  output$plot_etaria_apilada <- renderPlotly({
    validate(need(length(cols_edades) > 0, "No hay columnas de edad en el dataset."))
    d <- base_filtrada() %>%
      group_by(comuna) %>%
      summarise(across(all_of(cols_edades), ~first_non_na(as.numeric(.)), .names = "{.col}"),
                .groups = "drop") %>%
      pivot_longer(cols = all_of(cols_edades), names_to = "rango", values_to = "cantidad") %>%
      group_by(comuna) %>%
      mutate(total = sum(cantidad, na.rm = TRUE),
             pct = ifelse(total > 0, cantidad / total * 100, NA_real_)) %>%
      ungroup()
    
    plot_ly(d, x = ~comuna, y = ~pct, color = ~rango, type = "bar") %>%
      layout(barmode = "stack",
             title = "Estructura etaria apilada (% por comuna)",
             xaxis = list(title = "Comuna"),
             yaxis = list(title = "Porcentaje (%)"),
             legend = list(orientation = "h", x = 0.2, y = -0.2))
  })
  
  # ---------- Votos vs electores (dispersión) ----------
  output$plot_votos_electores <- renderPlotly({
    d <- base_filtrada() %>%
      group_by(comuna) %>%
      summarise(
        votos = sum(votos_preliminares, na.rm = TRUE),
        electores = first_non_na(electores),
        .groups = "drop"
      ) %>%
      filter(!is.na(electores), electores > 0)
    
    plot_ly(d, x = ~electores, y = ~votos, text = ~comuna, mode = "markers",
            marker = list(size = 10, color = "#1f77b4")) %>%
      layout(title = "Relación votos vs electores por comuna",
             xaxis = list(title = "Electores"),
             yaxis = ajustar_eje_y(d$votos, "Votos"))
  })
  
  # ---------- Correlación por candidato (texto) ----------
  output$correlacion <- renderPrint({
    d <- base_filtrada() %>%
      group_by(comuna, nombre_candidato) %>%
      summarise(
        votos = sum(votos_preliminares, na.rm = TRUE),
        tasa = first_non_na(tasa),
        idh = first_non_na(idh),
        poblacion = first_non_na(poblacion),
        densidad = first_non_na(densidad),
        .groups = "drop"
      )
    
    resultados <- d %>%
      group_by(nombre_candidato) %>%
      summarise(
        cor_tasa = suppressWarnings(cor(votos, tasa, use = "complete.obs")),
        cor_idh  = suppressWarnings(cor(votos, idh, use = "complete.obs")),
        cor_pob  = suppressWarnings(cor(votos, poblacion, use = "complete.obs")),
        cor_den  = suppressWarnings(cor(votos, densidad, use = "complete.obs")),
        .groups = "drop"
      )
    
    for (i in 1:nrow(resultados)) {
      cat("\nCandidato:", resultados$nombre_candidato[i], "\n",
          "Tasa:", round(resultados$cor_tasa[i], 3), "-", interpretar(resultados$cor_tasa[i]), "\n",
          "IDH:", round(resultados$cor_idh[i], 3), "-", interpretar(resultados$cor_idh[i]), "\n",
          "Población:", round(resultados$cor_pob[i], 3), "-", interpretar(resultados$cor_pob[i]), "\n",
          "Densidad:", round(resultados$cor_den[i], 3), "-", interpretar(resultados$cor_den[i]), "\n")
    }
  })
}

# ---------- Lanzar app ----------
shinyApp(ui = ui, server = server)


