# app.R — SEF Vet Carbon Calculator (MVP, AU clinics)
# License: CC BY 4.0 for code; factors © their original sources

if (!requireNamespace("shiny", quietly = TRUE)) install.packages("shiny")
if (!requireNamespace("bslib", quietly = TRUE)) install.packages("bslib")
if (!requireNamespace("readr", quietly = TRUE)) install.packages("readr")
if (!requireNamespace("dplyr", quietly = TRUE)) install.packages("dplyr")
if (!requireNamespace("tidyr", quietly = TRUE)) install.packages("tidyr")
if (!requireNamespace("stringr", quietly = TRUE)) install.packages("stringr")
if (!requireNamespace("ggplot2", quietly = TRUE)) install.packages("ggplot2")
if (!requireNamespace("DT", quietly = TRUE)) install.packages("DT")

library(shiny); library(bslib); library(readr); library(dplyr)
library(tidyr); library(stringr); library(ggplot2); library(DT)

FACTORS <- readr::read_csv(file.path("data", "factors.csv"), show_col_types = FALSE)

state_levels <- FACTORS %>% dplyr::filter(category == "electricity") %>% dplyr::pull(key)

ui <- page_fixed(
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  titlePanel("SEF Vet Carbon Calculator (MVP) — Australia"),
  layout_sidebar(
    sidebar = sidebar(
      h4("Clinic profile"),
      selectInput("state", "State/Territory (for grid factor)", choices = state_levels, selected = ifelse("QLD" %in% state_levels, "QLD", state_levels[1])),
      numericInput("fte", "FTE staff (for intensity)", value = 10, min = 0, step = 1),
      hr(),
      h4("Electricity (Scope 2)"),
      numericInput("kwh", "Grid electricity used (kWh, annual)", value = 25000, min = 0),
      numericInput("solar_export", "Solar exported to grid (kWh, annual, optional)", value = 0, min = 0),
      helpText("Use net kWh if your bills already net-out solar. This is for clarity only."),
      hr(),
      h4("Fuels & Travel (Scope 1)"),
      numericInput("diesel_l", "Diesel (L/yr)", value = 4000, min = 0),
      numericInput("petrol_l", "Petrol (L/yr)", value = 1000, min = 0),
      numericInput("lpg_l", "LPG vehicle (L/yr)", value = 0, min = 0),
      hr(),
      h4("Anaesthetic gases (Scope 1)"),
      numericInput("n2o_kg", "N2O (kg/yr) or leave 0", value = 0, min = 0),
      numericInput("des_kg", "Desflurane (kg/yr)", value = 0, min = 0),
      numericInput("iso_kg", "Isoflurane (kg/yr)", value = 0, min = 0),
      numericInput("sev_kg", "Sevoflurane (kg/yr)", value = 0, min = 0),
      hr(),
      h4("Refrigerants (Scope 1)"),
      numericInput("r134a_kg", "R134a top-up (kg/yr)", value = 0, min = 0),
      numericInput("r410a_kg", "R410A top-up (kg/yr)", value = 0, min = 0),
      hr(),
      h4("Waste (Scope 3 — optional)"),
      numericInput("clinical_waste_kg", "Clinical waste (kg/yr)", value = 0, min = 0),
      numericInput("general_waste_kg",  "General waste (kg/yr)",  value = 0, min = 0),
      hr(),
      downloadButton("download_csv", "Download results CSV"),
      width = 350
    ),
    main = navset_tab(
      nav_panel("Results",
        fluidRow(
          column(6, plotOutput("hotspots_plot")),
          column(6, plotOutput("scopes_plot"))
        ),
        br(),
        fluidRow(
          column(6, plotOutput("pie_plot")),
          column(6, downloadButton("download_pie_png","Download pie as PNG"))
        ),
        br(),
        DTOutput("summary_table"),
        br(),
        div(class = "text-muted small",
            HTML('Factors loaded from <code>data/factors.csv</code>. Replace with NGA 2024 / IPCC AR6. See Methods tab.'))
      ),
      nav_panel("Methods & Factors",
        h4("Methodology (MVP)"),
        tags$ul(
          tags$li("Scope 1: direct fuels, refrigerant top-ups, anaesthetic gases; Scope 2: purchased electricity (location-based)."),
          tags$li("Electricity factors: state/territory grid factors (kg CO2e/kWh)."),
          tags$li("Fuel factors: NGA (kg CO2e per litre)."),
          tags$li("Anaesthetic gases: IPCC AR6 GWP100 default."),
          tags$li("Waste (optional Scope 3 starter): NGA where available; indicative only.")
        ),
        h5("Current factor table"),
        DTOutput("factors_table")
      ),
      nav_panel("About",
        h4("SEF Vet Carbon Calculator"),
        p("Open, simple tool to estimate operational emissions for Australian vet clinics. ",
          "Built with Shiny; factors externalised for annual updates.")
      )
    )
  )
)

get_factor <- function(cat, key) {
  FACTORS %>% filter(category == cat, key == key) %>% slice(1) %>% pull(factor)
}

server <- function(input, output, session) {
  calc <- reactive({
    elect_kg <- (input$kwh - input$solar_export) * get_factor("electricity", input$state)
    elect_kg <- ifelse(is.na(elect_kg) || elect_kg < 0, 0, elect_kg)

    diesel_kg <- input$diesel_l * get_factor("fuel","diesel")
    petrol_kg <- input$petrol_l * get_factor("fuel","petrol")
    lpg_kg    <- input$lpg_l    * get_factor("fuel","lpg")

    n2o_kgco2e <- input$n2o_kg * get_factor("anaesthetic","N2O")
    des_kgco2e <- input$des_kg * get_factor("anaesthetic","desflurane")
    iso_kgco2e <- input$iso_kg * get_factor("anaesthetic","isoflurane")
    sev_kgco2e <- input$sev_kg * get_factor("anaesthetic","sevoflurane")

    r134a_kgco2e <- input$r134a_kg * get_factor("refrigerant","R134a")
    r410a_kgco2e <- input$r410a_kg * get_factor("refrigerant","R410A")

    clin_kg <- input$clinical_waste_kg * get_factor("waste","clinical")
    gen_kg  <- input$general_waste_kg  * get_factor("waste","general")

    scope1 <- sum(diesel_kg, petrol_kg, lpg_kg, n2o_kgco2e, des_kgco2e, iso_kgco2e, sev_kgco2e, r134a_kgco2e, r410a_kgco2e, na.rm = TRUE)
    scope2 <- elect_kg
    scope3 <- sum(clin_kg, gen_kg, na.rm = TRUE)
    total  <- scope1 + scope2 + scope3

    list(
      summary = tibble::tibble(
        metric = c("Scope 1","Scope 2","Scope 3 (opt)","Total"),
        kgCO2e = c(scope1, scope2, scope3, total),
        tCO2e  = c(scope1, scope2, scope3, total) / 1000
      ),
      hotspots = tibble::tibble(
        item = c("Electricity","Diesel","Petrol","LPG","N2O","Desflurane","Isoflurane","Sevoflurane","R134a","R410A","Clinical waste","General waste"),
        kgCO2e = c(elect_kg, diesel_kg, petrol_kg, lpg_kg, n2o_kgco2e, des_kgco2e, iso_kgco2e, sev_kgco2e, r134a_kgco2e, r410a_kgco2e, clin_kg, gen_kg)
      )
    )
  })

  output$hotspots_plot <- renderPlot({
    hp <- calc()$hotspots %>% arrange(desc(kgCO2e)) %>% head(8)
    ggplot(hp, aes(x = reorder(item, kgCO2e), y = kgCO2e)) +
      geom_col() +
      coord_flip() +
      labs(title = "Top emission hotspots", x = NULL, y = "kg CO2e/year")
  })

  output$scopes_plot <- renderPlot({
    df <- calc()$summary %>% filter(metric != "Total")
    ggplot(df, aes(x = metric, y = tCO2e)) +
      geom_col() +
      labs(title = "Emissions by scope", x = NULL, y = "t CO2e/year")
  })

  output$pie_plot <- renderPlot({
    df <- calc()$hotspots %>% filter(kgCO2e > 0) %>% mutate(perc = kgCO2e / sum(kgCO2e) * 100)
    ggplot(df, aes(x = "", y = perc, fill = item)) +
      geom_col(width = 1, color = "white") +
      coord_polar(theta = "y") +
      labs(title = "Emission share by source", x = NULL, y = NULL) +
      theme_void() +
      theme(legend.position = "right")
  })

  output$summary_table <- renderDT({
    calc()$summary %>% mutate(tCO2e = round(tCO2e, 3), kgCO2e = round(kgCO2e, 0))
  }, options = list(pageLength = 5), rownames = FALSE)

  output$factors_table <- renderDT({
    FACTORS %>% mutate(factor = signif(factor, 5))
  }, options = list(pageLength = 10), rownames = FALSE)

  output$download_csv <- downloadHandler(
    filename = function() paste0("sef_vet_calculator_results_", Sys.Date(), ".csv"),
    content = function(file) {
      summary <- calc()$summary %>% mutate(across(where(is.numeric), round, 3))
      readr::write_csv(summary, file)
    }
  )
  output$download_pie_png <- downloadHandler(
    filename = function() paste0("emission_share_pie_", Sys.Date(), ".png"),
    content = function(file) {
      df <- calc()$hotspots %>% filter(kgCO2e > 0) %>% mutate(perc = kgCO2e / sum(kgCO2e) * 100)
      p <- ggplot(df, aes(x = "", y = perc, fill = item)) +
        geom_col(width = 1, color = "white") +
        coord_polar(theta = "y") +
        labs(title = "Emission share by source", x = NULL, y = NULL) +
        theme_void() +
        theme(legend.position = "right")
      ggsave(file, plot = p, width = 8, height = 6, dpi = 120)
    }
  )
}

shinyApp(ui, server)
