# RUN THE DATA ANALYSIS CODE BEFORE RUNNING THE APP
# Double check that regional_trends_data.xlsx and regional_associations_data.xlsx
# are present in the Data folder. **DO NOT MOVE THEM**

library(shiny)
library(dplyr)
library(readxl)
library(readr)
library(ggplot2)
library(patchwork)


# 1. DATA & CONFIGURATION

trends_data <- read_excel("Data/regional_trends_data.xlsx")
associations_data <- read_excel("Data/regional_associations_data.xlsx")

stopifnot(all(c("Year", "State", "Region", "Indicator", "Prevalence", "CI_Low", "CI_High") %in% names(trends_data)))
stopifnot(all(c(
  "Year", "State", "Region", "Stroke", "Diabetes", "Obesity", "Physical Inactivity",
  "Heavy Drinking", "Hypertension", "High Blood Cholesterol"
) %in% names(associations_data)))

regions <- c("Northeast", "Midwest", "South", "West")

region_states <- list(
  "Northeast" = c("New York", "Connecticut", "Massachusetts"),
  "Midwest"   = c("Illinois", "Ohio", "Michigan"),
  "South"     = c("Virginia", "Maryland", "Texas"),
  "West"      = c("Oregon", "Washington", "Colorado")
)

state_order <- unlist(region_states, use.names = FALSE)

indicators <- c(
  "Stroke",
  "Obesity",
  "Physical Inactivity",
  "Heavy Drinking",
  "Diabetes",
  "Hypertension",
  "High Blood Cholesterol"
)

risk_factors <- c(
  "Obesity",
  "Physical Inactivity",
  "Heavy Drinking",
  "Diabetes",
  "Hypertension",
  "High Blood Cholesterol"
)


color_states <- c(
  "New York"      = "#0044FF",
  "Connecticut"   = "#1E88E5",
  "Massachusetts" = "#002B80",
  "Illinois"      = "#D55E00",
  "Ohio"          = "#FF7F00",
  "Michigan"      = "#8C2D04",
  "Virginia"      = "#007A53",
  "Maryland"      = "#2CA02C",
  "Texas"         = "#004D40",
  "Oregon"        = "#7B3294",
  "Washington"    = "#B552B8",
  "Colorado"      = "#4A148C"
)

state_bg <- c(
  "New York"      = "#EBF1FF",
  "Connecticut"   = "#EBF5FF",
  "Massachusetts" = "#E6ECF7",
  "Illinois"      = "#FBECE6",
  "Ohio"          = "#FFF3E6",
  "Michigan"      = "#F5EAE6",
  "Virginia"      = "#E6F4EF",
  "Maryland"      = "#EAF7EA",
  "Texas"         = "#E6F0EE",
  "Oregon"        = "#F3EBF7",
  "Washington"    = "#F8EFF9",
  "Colorado"      = "#EFE8F5"
)

shape_states <- c(
  "New York"      = 16,
  "Connecticut"   = 17,
  "Massachusetts" = 15,
  "Illinois"      = 16,
  "Ohio"          = 17,
  "Michigan"      = 15,
  "Virginia"      = 16,
  "Maryland"      = 17,
  "Texas"         = 15,
  "Oregon"        = 16,
  "Washington"    = 17,
  "Colorado"      = 15
)

linestyle_states <- c(
  "New York"      = "solid",
  "Connecticut"   = "dashed",
  "Massachusetts" = "dotdash",
  "Illinois"      = "solid",
  "Ohio"          = "dashed",
  "Michigan"      = "dotdash",
  "Virginia"      = "solid",
  "Maryland"      = "dashed",
  "Texas"         = "dotdash",
  "Oregon"        = "solid",
  "Washington"    = "dashed",
  "Colorado"      = "twodash"
)

region_colors <- c(
  "Northeast" = "#0044FF",
  "Midwest"   = "#D55E00",
  "South"     = "#007A53",
  "West"      = "#7B3294"
)

region_bg <- c(
  "Northeast" = "#E8EFFF",
  "Midwest"   = "#FBECE6",
  "South"     = "#E6F4EF",
  "West"      = "#F3EBF7"
)


# 2. UI setup

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body, .container-fluid {
        font-size: 12.5px;
        line-height: 1.32;
      }
      h2 {
        font-size: 18px;
        margin-top: 6px;
        margin-bottom: 3px;
      }
      h3 {
        font-size: 15px;
        margin-top: 4px;
        margin-bottom: 4px;
      }
      h4 {
        font-size: 13px;
        margin-top: 8px;
        margin-bottom: 4px;
      }
      .note {
        font-size: 11.5px;
        line-height: 1.35;
        color: #374151;
      }
      .sidebar-table-scroll {
        max-height: 250px;
        overflow-y: auto;
        overflow-x: auto;
        border: 1px solid #D1D5DB;
        border-radius: 4px;
        background: #FFFFFF;
        padding: 3px 5px;
        margin-top: 4px;
      }
      .sidebar-table-scroll table {
        margin-bottom: 0;
        font-size: 10.5px;
      }
      .sidebar-table-scroll th, .sidebar-table-scroll td {
        padding: 2px 4px !important;
        white-space: nowrap;
      }
      .indicator-grid {
        display: grid;
        grid-template-columns: repeat(auto-fit, minmax(310px, 1fr));
        gap: 6px;
        margin-top: 4px;
      }
    "))
  ),
  titlePanel("CDC Behavioral Risk Factor Surveillance System (BRFSS) Health Indicators Dashboard"),
  p("Northeast, Midwest, South, and West (3 states each)- USA | 2016-2025 | Adults 18+"),
  p(
    strong("About: "),
    "Explore prevalence trends and associations between stroke and selected various health indicators across four regions (3 states each)."
  ),
  div(
    style = paste(
      "background-color: #FFF8DB;",
      "border-left: 4px solid #F0B400;",
      "padding: 5px 10px;",
      "margin: 4px 0 8px 0;",
      "border-radius: 4px;",
      "color: #5C4400;",
      "font-size: 11.5px;"
    ),
    strong("Important: "),
    "Aggregated location-level estimates. DOES NOT ESTABLISH CAUSATION OR INDIVIDUAL HEALTH RISK, AND SHOULD NOT BE USED FOR MAKING MEDICAL DECISIONS."
  ),
  tabsetPanel(
    
    
    # VIEW 1: TRENDS
    tabPanel(
      "View 1: Trends",
      sidebarLayout(
        sidebarPanel(
          width = 3,
          selectInput("indicator", "Health indicator:", choices = indicators, selected = "Stroke"),
          selectInput(
            "trend_region", "Census region:",
            choices = c("All Regions", regions), selected = "All Regions"
          ),
          selectInput(
            "trend_state", "State:",
            choices = c("All States", state_order),
            selected = "All States"
          ),
          downloadButton("download_trends", "Download displayed data (CSV)", class = "btn-sm"),
          hr(style = "margin: 8px 0;"),
          h4("Detailed Prevalence Estimates", style = "margin-top: 2px;"),
          div(class = "sidebar-table-scroll", tableOutput("trend_table"))
        ),
        mainPanel(
          width = 9,
          h3("Prevalence Trends"),
          plotOutput("trend_plot", height = "500px"),
          p(
            class = "note", style = "margin-top: 4px;",
            strong("95% confidence intervals: "),
            "Vertical error bars show CDC-reported uncertainty around each prevalence estimate. ",
            "Wider intervals indicate less precision. Lines connect observed years only. ",
            textOutput("trend_note", inline = TRUE)
          )
        )
      )
    ),
    
    
    # VIEW 2: ASSOCIATIONS
    tabPanel(
      "View 2: Associations with Stroke",
      sidebarLayout(
        sidebarPanel(
          width = 3,
          selectInput(
            "risk_factor", "Health indicator:", choices = risk_factors,
            selected = "Obesity"
          ),
          selectInput(
            "association_region", "Census region:",
            choices = c("All Regions", regions), selected = "All Regions"
          ),
          selectInput(
            "association_state", "State:",
            choices = c("All States", state_order),
            selected = "All States"
          ),
          p(class = "note", "Each dot represents one matched state-year pair of prevalence estimates."),
          downloadButton("download_associations", "Download displayed data (CSV)", class = "btn-sm"),
          hr(style = "margin: 8px 0;"),
          h4("Matched State-Year Observations", style = "margin-top: 2px;"),
          div(class = "sidebar-table-scroll", tableOutput("association_table"))
        ),
        mainPanel(
          width = 9,
          h3("Health Indicator vs. Stroke Prevalence"),
          plotOutput("association_plot", height = "480px"),
          h4("State-Adjusted Regional Regression Summary"),
          uiOutput("regional_color_indicators"),
          p(
            class = "note", style = "margin-top: 6px;",
            strong("Interpretation: "),
            "Dashed/patterned lines are fitted separately for each state (descriptive only, not significance tests). ",
            "Regional cards fit Stroke ~ selected indicator + State when all 3 states in a region have complete matched years ",
            "(n = 30 for annual indicators; n = 15 for Hypertension and High Blood Cholesterol). ",
            "Repeated years within a state are not independent; no causal or individual risk claims are made."
          )
        )
      )
    )
  )
)


# 3. SERVER

server <- function(input, output, session) {
  
  
  observeEvent(input$trend_region, {
    choices <- if (input$trend_region == "All Regions") state_order else region_states[[input$trend_region]]
    updateSelectInput(session, "trend_state", choices = c("All States", choices), selected = "All States")
  }, ignoreInit = TRUE)
  
  observeEvent(input$association_region, {
    choices <- if (input$association_region == "All Regions") state_order else region_states[[input$association_region]]
    updateSelectInput(session, "association_state", choices = c("All States", choices), selected = "All States")
  }, ignoreInit = TRUE)
  
  
  # VIEW 1
  filtered_trends <- reactive({
    req(input$indicator, input$trend_region, input$trend_state)
    d <- trends_data %>% filter(Indicator == input$indicator)
    if (input$trend_region != "All Regions") d <- d %>% filter(Region == input$trend_region)
    if (input$trend_state != "All States") d <- d %>% filter(State == input$trend_state)
    d %>% arrange(Region, State, Year)
  })
  
  build_single_trend_plot <- function(df, panel_title = NULL, show_x_title = TRUE, show_y_title = TRUE) {
    st_levels <- intersect(state_order, unique(df$State))
    ggplot(df, aes(
      x = Year, y = Prevalence,
      color = factor(State, levels = st_levels),
      shape = factor(State, levels = st_levels),
      linetype = factor(State, levels = st_levels),
      group = State
    )) +
      geom_line(linewidth = 0.9) +
      geom_point(size = 2.4) +
      geom_errorbar(
        aes(ymin = CI_Low, ymax = CI_High, color = factor(State, levels = st_levels)),
        width = 0.14, linetype = "solid", alpha = 1
      ) +
      scale_color_manual(values = color_states, limits = st_levels, drop = FALSE) +
      scale_shape_manual(values = shape_states, limits = st_levels, drop = FALSE) +
      scale_linetype_manual(values = linestyle_states, limits = st_levels, drop = FALSE) +
      scale_x_continuous(breaks = 2016:2025) +
      labs(
        title = panel_title,
        x = if (show_x_title) "Year" else NULL,
        y = if (show_y_title) "Prevalence (%)" else NULL,
        color = "Legend",
        shape = "Legend",
        linetype = "Legend"
      ) +
      theme_minimal() +
      theme(
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "right",
        legend.box.margin = margin(l = 2, r = 6),
        legend.key.width = unit(1.1, "cm"),
        plot.title = element_text(size = 11, face = "bold", hjust = 0.5)
      )
  }
  
  output$trend_plot <- renderPlot({
    d <- filtered_trends()
    validate(need(nrow(d) > 0, "No prevalence estimates for this selection."))
    
    if (input$trend_region == "All Regions" && input$trend_state == "All States") {
      region_plots <- lapply(seq_along(regions), function(idx) {
        reg <- regions[idx]
        sub_d <- d %>% filter(Region == reg)
        build_single_trend_plot(
          sub_d,
          panel_title = reg,
          show_x_title = idx %in% c(3, 4),
          show_y_title = idx %in% c(1, 3)
        )
      })
      (region_plots[[1]] | region_plots[[2]]) /
        (region_plots[[3]] | region_plots[[4]]) +
        plot_annotation(
          title = paste(input$indicator, "Prevalence"),
          subtitle = "All Regions | 2016–2025 (available years)"
        )
    } else {
      build_single_trend_plot(d) +
        labs(
          title = paste(input$indicator, "Prevalence"),
          subtitle = paste(input$trend_region, "| 2016–2025 (available years)")
        )
    }
  }, alt = reactive({
    d <- filtered_trends()
    paste(
      "Line chart of", input$indicator, "prevalence for",
      length(unique(d$State)), "selected states in", input$trend_region,
      "covering available years 2016–2025.",
      "Points represent state-year prevalence estimates; vertical bars show solid 95 percent confidence intervals.",
      "Each regional graph includes its own legend."
    )
  }))
  
  output$trend_note <- renderText({
    d <- filtered_trends()
    yrs <- sort(unique(d$Year))
    if (!length(yrs)) return("No available years.")
    paste(
      "Available years in this selection:", paste(yrs, collapse = ", "),
      "| Records:", nrow(d),
      "| States:", n_distinct(d$State)
    )
  })
  
  output$trend_table <- renderTable({
    filtered_trends() %>%
      mutate(
        Year = as.character(as.integer(Year)),
        across(c(Prevalence, CI_Low, CI_High), ~sprintf("%.2f", .x))
      ) %>%
      select(Year, State, Prevalence, CI_Low, CI_High)
  }, striped = TRUE)
  
  output$download_trends <- downloadHandler(
    filename = function() {
      paste0("BRFSS_Trends_", gsub("[^A-Za-z0-9]+", "_", input$indicator), ".csv")
    },
    content = function(file) {
      write_csv(
        filtered_trends() %>%
          select(Year, Region, State, Indicator, Prevalence, CI_Low, CI_High),
        file
      )
    }
  )
  
  
  # VIEW 2
  filtered_associations <- reactive({
    req(input$risk_factor, input$association_region, input$association_state)
    d <- associations_data %>%
      filter(!is.na(.data[[input$risk_factor]]), !is.na(Stroke))
    if (input$association_region != "All Regions") {
      d <- d %>% filter(Region == input$association_region)
    }
    if (input$association_state != "All States") {
      d <- d %>% filter(State == input$association_state)
    }
    d %>% arrange(Region, State, Year)
  })
  
  regression_results <- reactive({
    d <- filtered_associations()
    if (nrow(d) == 0) {
      return(tibble(
        Region = character(), State = character(),
        Observations = integer(), R2 = double(), Slope = double()
      ))
    }
    d %>%
      group_by(Region, State) %>%
      group_modify(~{
        x <- .x[[input$risk_factor]]
        y <- .x$Stroke
        n <- length(x)
        if (n < 3 || n_distinct(x) < 2 || n_distinct(y) < 2) {
          return(tibble(Observations = n, R2 = NA_real_, Slope = NA_real_))
        }
        model <- lm(y ~ x)
        tibble(
          Observations = n,
          R2 = unname(summary(model)$r.squared),
          Slope = unname(coef(model)[2])
        )
      }) %>%
      ungroup()
  })
  
  regional_regression <- reactive({
    d <- filtered_associations() %>%
      mutate(Risk = .data[[input$risk_factor]])
    
    if (nrow(d) == 0) {
      return(tibble(
        Region = character(), n = integer(),
        R2 = double(), Slope = double(), Status = character()
      ))
    }
    
    minimum_n <- if (input$risk_factor %in% c(
      "Hypertension", "High Blood Cholesterol"
    )) 15L else 30L
    
    d %>%
      group_by(Region) %>%
      group_modify(~ {
        n <- nrow(.x)
        states <- n_distinct(.x$State)
        risk_values <- n_distinct(.x$Risk)
        
        if (n < minimum_n || states < 3 || risk_values < 2) {
          return(tibble(
            n = n,
            R2 = NA_real_,
            Slope = NA_real_,
            Status = paste0("Need ", minimum_n, " matched points across all 3 states")
          ))
        }
        
        model <- lm(Stroke ~ Risk + factor(State), data = .x)
        slope <- unname(coef(model)["Risk"])
        
        if (is.na(slope)) {
          return(tibble(
            n = n, R2 = NA_real_, Slope = NA_real_,
            Status = "Indicator coefficient not estimable"
          ))
        }
        
        tibble(
          n = n,
          R2 = unname(summary(model)$r.squared),
          Slope = slope,
          Status = "Fitted"
        )
      }) %>%
      ungroup()
  })
  
  
  output$regional_color_indicators <- renderUI({
    r <- regional_regression()
    if (nrow(r) == 0) {
      return(p(class = "note", "No matched observations available."))
    }
    
    cards <- lapply(seq_len(nrow(r)), function(i) {
      reg <- r$Region[i]
      n_obs <- r$n[i]
      r2 <- r$R2[i]
      slope <- r$Slope[i]
      status <- r$Status[i]
      
      border_col <- if (reg %in% names(region_colors)) region_colors[[reg]] else "#9CA3AF"
      bg_col <- if (reg %in% names(region_bg)) region_bg[[reg]] else "#F3F4F6"
      
      card_style <- paste0(
        "background-color: ", bg_col, "; ",
        "border-left: 5px solid ", border_col, "; ",
        "padding: 5px 9px; ",
        "border-radius: 4px; ",
        "color: #111827; ",
        "font-size: 11.5px;"
      )
      
      if (is.na(r2) || is.na(slope)) {
        return(
          tags$div(
            style = card_style,
            tags$strong(paste0(reg, " region: ")),
            paste0("Not fitted (n = ", n_obs, "; ", status, ").")
          )
        )
      }
      
      strength <- if (r2 >= 0.5) "strong" else if (r2 >= 0.2) "moderate" else "weak"
      dir_label <- if (slope > 0) "positive" else if (slope < 0) "negative" else "flat"
      
      tags$div(
        style = card_style,
        tags$strong(paste0(reg, " region: ")),
        paste0(
          "State-adjusted model shows a ", strength, " ", dir_label,
          " association (R² = ", sprintf("%.3f", r2), ", n = ", n_obs, ")."
        )
      )
    })
    
    tags$div(class = "indicator-grid", cards)
  })
  
  build_single_assoc_plot <- function(df, panel_title = NULL, show_x_title = TRUE, show_y_title = TRUE) {
    st_levels <- intersect(state_order, unique(df$State))
    valid_states <- regression_results() %>%
      filter(State %in% st_levels, !is.na(R2)) %>%
      pull(State)
    
    p <- ggplot(df, aes(
      x = .data[[input$risk_factor]], y = Stroke,
      color = factor(State, levels = st_levels),
      shape = factor(State, levels = st_levels),
      linetype = factor(State, levels = st_levels)
    )) +
      geom_point(size = 2.8, alpha = 0.85) +
      scale_color_manual(values = color_states, limits = st_levels, drop = FALSE) +
      scale_shape_manual(values = shape_states, limits = st_levels, drop = FALSE) +
      scale_linetype_manual(values = linestyle_states, limits = st_levels, drop = FALSE) +
      labs(
        title = panel_title,
        x = if (show_x_title) paste(input$risk_factor, "Prevalence (%)") else NULL,
        y = if (show_y_title) "Stroke Prevalence (%)" else NULL,
        color = "Legend",
        shape = "Legend",
        linetype = "Legend"
      ) +
      theme_minimal() +
      theme(
        legend.position = "right",
        legend.box.margin = margin(l = 2, r = 6),
        legend.key.width = unit(1.1, "cm"),
        plot.title = element_text(size = 11, face = "bold", hjust = 0.5)
      )
    
    if (length(valid_states)) {
      p <- p + geom_smooth(
        data = df %>% filter(State %in% valid_states),
        aes(
          group = State,
          color = factor(State, levels = st_levels),
          linetype = factor(State, levels = st_levels)
        ),
        method = "lm", formula = y ~ x,
        se = FALSE, linewidth = 0.85
      )
    }
    p
  }
  
  output$association_plot <- renderPlot({
    d <- filtered_associations()
    validate(need(nrow(d) > 0, "No matched observations available."))
    
    if (input$association_region == "All Regions" && input$association_state == "All States") {
      region_plots <- lapply(seq_along(regions), function(idx) {
        reg <- regions[idx]
        sub_d <- d %>% filter(Region == reg)
        build_single_assoc_plot(
          sub_d,
          panel_title = reg,
          show_x_title = idx %in% c(3, 4),
          show_y_title = idx %in% c(1, 3)
        )
      })
      (region_plots[[1]] | region_plots[[2]]) /
        (region_plots[[3]] | region_plots[[4]]) +
        plot_annotation(
          title = paste(input$risk_factor, "vs. Stroke Prevalence"),
          subtitle = "All Regions | 2016–2025 (matched years)"
        )
    } else {
      build_single_assoc_plot(d) +
        labs(
          title = paste(input$risk_factor, "vs. Stroke Prevalence"),
          subtitle = paste(input$association_region, "| 2016–2025 (matched years)")
        )
    }
  }, alt = reactive({
    d <- filtered_associations()
    paste(
      "Scatterplot of", input$risk_factor, "versus stroke prevalence for",
      nrow(d), "matched state-year observations across",
      n_distinct(d$State), "states.",
      "Each regional graph includes its own legend with distinct colors, shapes, and line styles.",
      "R-squared is reported per region; no causal or significance claim is made."
    )
  }))
  
  output$association_table <- renderTable({
    filtered_associations() %>%
      mutate(
        Year = as.character(as.integer(Year)),
        across(all_of(c("Stroke", input$risk_factor)), ~sprintf("%.2f", .x))
      ) %>%
      select(Year, State, Stroke, all_of(input$risk_factor))
  }, striped = TRUE)
  
  output$download_associations <- downloadHandler(
    filename = function() {
      paste0("BRFSS_Associations_", gsub("[^A-Za-z0-9]+", "_", input$risk_factor), ".csv")
    },
    content = function(file) {
      write_csv(
        filtered_associations() %>%
          select(Year, Region, State, Stroke, all_of(input$risk_factor)),
        file
      )
    }
  )
}

shinyApp(ui, server)