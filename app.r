library(shiny)
library(tidyverse)
library(lubridate)
library(plotly)
library(DT)
source("helpers.R")  

model <- readRDS("model_artifact.rds") 
thr   <- readRDS("threshold.rds")

future_raw <- read_csv("future_appointments.csv", show_col_types = FALSE)

cast_df <- function(df){
  df %>%
    mutate(
      appt_time   = ymd_hms(appt_time, quiet = TRUE),
      appt_made   = ymd(appt_made, quiet = TRUE),
      provider_id = as.factor(provider_id),
      address     = as.factor(address),
      specialty   = as.factor(specialty),
      id          = as.integer(id),
      age         = as.numeric(age)
    )
}

future <- future_raw %>% cast_df()

future <- future %>%
  mutate(is_weekend = as.integer(wday(appt_time) %in% c(1, 7)))

future_for_model <- future %>%
  select(provider_id, address, age, specialty, is_weekend)

p_ns <- predict(model, newdata = future_for_model, type = "response")

future <- future %>%
  mutate(p_ns = p_ns)

ui <- fluidPage(
  titlePanel("Clinic Overbooking Assistant"),
  sidebarLayout(
    sidebarPanel(
      dateInput("week_start", "Week starting:", value = as_date(min(future$appt_time, na.rm = TRUE))),
      sliderInput("buffer", "Safety buffer (b):", min = 0, max = 3, value = 0.75, step = 0.1),
      sliderInput("thr", "Classification threshold:", min = 0, max = 1, value = thr, step = 0.01),
      numericInput("kmax", "Max overbooks per hour (Kmax):", value = 2, min = 0, max = 10, step = 1),
      selectInput("provider", "Provider:", choices = sort(unique(future$provider_id))),
      checkboxInput("veto", "Provider veto overbooking for selected provider", FALSE),
      helpText("OBS: k = max(0, min(Kmax, round(E[A] - b)))")
    ),
    mainPanel(
      fluidRow(
        column(
          width = 7,
          h4("One-week view: Overbooking heatmap"),
          plotlyOutput("heatmap", height = "520px"),
          br(),
          DTOutput("slot_table")
        ),
        column(
          width = 5,
          h4("Provider expected load (per day)"),
          plotlyOutput("provider_load", height = "250px"),
          h5("Explanation of Recommendation"),
          verbatimTextOutput("explain_obs")
        )
      )
    )
  )
)

server <- function(input, output, session){
  
  week_df <- reactive({
    req(input$week_start, input$thr)
    weekify(future, input$week_start) %>%
      add_slot_keys() %>%
      mutate(pred_ns = as.integer(p_ns >= input$thr))
  })

  tiles <- reactive({
    df <- week_df() %>%
      group_by(appt_day, appt_hour) %>%
      summarise(
        n_appointments = n(),
        EA = sum(p_ns, na.rm = TRUE),
        p_vec = list(p_ns),
        .groups = "drop"
      ) %>%
      mutate(k_raw = map_int(p_vec, ~ obs_recommend(.x, Kmax = input$kmax, buffer = input$buffer)))
    
    if (isTRUE(input$veto)) {
      veto_hours <- week_df() %>%
        filter(provider_id == input$provider) %>%
        distinct(appt_day, appt_hour)
      df <- df %>%
        left_join(veto_hours %>% mutate(veto_flag = TRUE), by = c("appt_day", "appt_hour")) %>%
        mutate(k = if_else(isTRUE(veto_flag), 0L, k_raw, 0L)) %>%
        select(-veto_flag)
    } else {
      df <- df %>% mutate(k = k_raw)
    }
    
    df
  })
  
  output$heatmap <- renderPlotly({
    df <- tiles() %>%
      mutate(
        dow = wday(appt_day, label = TRUE, week_start = 1),
        hour_lbl = sprintf("%02d:00", appt_hour)
      )
    
    p <- ggplot(df, aes(dow, hour_lbl, fill = k, text = paste0(
      "Day: ", appt_day, "<br>",
      "Hour: ", hour_lbl, "<br>",
      "E[A]: ", round(EA, 2), "<br>",
      "k: ", k, " (Kmax=", input$kmax, ", b=", input$buffer, ")"
    ))) +
      geom_tile(color = "white") +
      scale_fill_viridis_c(name = "k (overbooks)", option = "C") +
      labs(x = "Day", y = "Hour") +
      theme(panel.grid = element_blank())
    
    ggplotly(p, tooltip = "text")
  })
  
  output$provider_load <- renderPlotly({
    df <- week_df() %>%
      filter(provider_id == input$provider) %>%
      group_by(appt_day) %>%
      summarise(
        scheduled = n(),
        expected_shows = sum(1 - p_ns),
        expected_noshows = sum(p_ns),
        .groups = "drop"
      )
    
    p <- ggplot(df, aes(appt_day, expected_shows)) +
      geom_col() +
      labs(x = "Day", y = "Expected shows",
           title = paste("Expected shows for provider", as.character(input$provider)))
    ggplotly(p)
  })

  output$slot_table <- renderDT({
    week_df() %>%
      transmute(
        appt_day = as_date(appt_time),
        appt_hour = sprintf("%02d:00", hour(appt_time)),
        id, provider_id, address, specialty, age,
        p_no_show = round(p_ns, 3),
        pred_no_show = pred_ns
      ) %>%
      arrange(appt_day, appt_hour, desc(p_no_show))
  }, options = list(pageLength = 10))
  
  output$explain_obs <- renderText({
    df <- tiles()
    top <- df %>% arrange(desc(k), desc(EA)) %>% slice_head(n = 5)
    if (nrow(top) == 0) return("No appointments in selected week.")
    paste0(
      "Top hour-blocks by recommended overbooks (k):\n",
      paste0(
        format(top$appt_day), " @ ", sprintf("%02d:00", top$appt_hour),
        " — E[A]=", round(top$EA, 2), ", k=", top$k,
        collapse = "\n"
      ),
      "\n\nFormula: k = max(0, min(Kmax, round(E[A] - b)))"
    )
  })
}

shinyApp(ui, server)
