# app.R
# Shiny app: Country-level affective polarization scores
# Date: Fall 2025
# Authors: LB

rm(list = ls())

library(shiny)
library(plotly)
library(tidyverse)
library(readr)
library(forcats)
library(scales)

# -----------------------
# Params / colors
# -----------------------
colors10 <- c("#A8322D", "#D88039", "#EFCA08", "#03440C", "#73A580",
              "#202C59", "#2E86AB", "#A1B5D8", "#B594B6", "#731D84")

# -----------------------
# Data
# -----------------------
dt <- read_rds("polarization_country_year.rds")
# dt <- read_rds("01_Data/polarization_country_year.rds")

# Basic cleaning / helpers
dt <- dt %>%
  mutate(
    waves = as.factor(waves),
    country = as.factor(country)
  )

countries <- dt %>% distinct(country) %>% arrange(country) %>% pull(country)
countries_chr <- sort(unique(as.character(countries)))  
year_min <- min(dt$year, na.rm = TRUE)-1
year_max <- max(dt$year, na.rm = TRUE)
major_year_ticks <- c(2000, 2005, 2010, 2015, 2020)
major_year_ticks <- major_year_ticks[major_year_ticks >= year_min & major_year_ticks <= year_max]

year_seq_all <- seq(year_min, year_max, by = 1)

# data for the vertical guide lines
grid_df <- tibble::tibble(
  x    = year_seq_all,
  xend = year_seq_all,
  y    = 0,
  yend = 1
)

metric_choices <- c(
  "Affective Polarization Share" = "polarization_share",
  "Hater share"        = "hater_share",
  "Lover share"        = "lover_share",
  "Emotionally engaged share"   = "activation_share"
)

x_choices <- c(
  "Lover share" = "lover_share",
  "Hater share" = "hater_share",
  "Emotionally engaged share" = "activation_share",
  "GDP growth" = "gdp_growth_electionyear",
  "Freedom House (lower=freer)" = "freedomhouse_rating",
  "HDI" = "hdi",
  "Population" = "population",
  "Unemployment" = "unemployment",
  "Disproportionality" = "dis_rel",
  "Effective parties" = "effpar_leg",
  "Direct democracy" = "bv.dd"
)

y_choices <- c(
  "Polarization share" = "polarization_share",
  "Hater share"        = "hater_share",
  "Lover share"        = "lover_share",
  "Emotionally engaged share"   = "activation_share"
)

# -----------------------
# Variable explanations (drafts — feel free to edit)
# -----------------------
var_expl <- list(
  polarization_share = "Percentage share of respondents who can be categorized as affectivley polarized.",
  lover_share        = "Percentage share of respondents strongly liking one or more parties.",
  hater_share        = "Percentage share of respondents strongly disliking one or more parties.",
  activation_share   = "Percentage share of respondents who are emotionally engaged. This corresponds to somewhat liking or disliking all parties but not being indifferent to any party.",
  gdp_growth_electionyear = "Real GDP growth (%) in the election year.",
  freedomhouse_rating = "Freedom House aggregate rating (lower = more free).",
  hdi               = "UN Human Development Index.",
  population        = "Country population (level).",
  unemployment      = "Unemployment rate (%).",
  dis_rel           = "Relative disproportionality of electoral system.",
  effpar_leg        = "Effective number of parties in the legislature.",
  `bv.dd`           = "XX",
  waves             = "Aggregated year groups used for visualization. These correspond to CSES modules.",
  country           = "Country name.",
  year              = "Calendar year."
)

# -----------------------
# UI
# -----------------------
ui <- fluidPage(
  tags$head(
    tags$title("Country-level Affective Polarization"),
    tags$style(HTML("
  html, body { height: 100%; }
  .main-row { height: calc(100vh - 140px); } /* keep right side normal */
  .left-col { overflow-y: auto; }            /* scroll just the left card */
  .right-col { height: 100%; display: flex; flex-direction: column; gap: 16px; } 
  .right-col .half + .half { margin-top: 16px; }
  .half      { flex: 1; }
  .card { border: 1px solid #eee; border-radius: 10px; padding: 10px; background: #fff; height: 100%; }
  .footer-card { border: 1px solid #eee; border-radius: 10px; padding: 12px; background: #fafafa; }

  /* Let plotly fill containers by default */
  .plotly, .js-plotly-plot, .plot-container { height: 100% !important; }

  #left_plot { height: 1225px !important; }                /* pick your favorite number */
  #left_plot .html-widget { height: 1225px !important; }   /* ensure inner widget follows */
  
  /* --- Title panel styles --- */
  .title-panel {
    background: #f5f5f7;           /* light grey */
    border: 1px solid #e6e8eb;
    border-radius: 10px;
    padding: 14px 18px;
    margin-bottom: 12px;           /* space below the header */
  }
  .title-panel h1 {
    font-size: 26px;               /* “big ass” but still tidy */
    font-weight: 700;
    margin: 0 0 6px 0;
  }
  .title-panel .sub {
    font-size: 14px;
    color: #444;
    margin: 0 0 4px 0;
  }
  .title-panel .source {
    font-size: 13px;
    color: #555;
    margin: 0;
  }
  .title-panel .source a {
    color: #2E86AB;                /* matches your palette */
    text-decoration: none;
  }
  .title-panel .source a:hover { text-decoration: underline; }
  
    /* email icon next to name */
  .title-panel .email-link {
    display: inline-flex;
    align-items: center;
    margin-left: 6px;
    vertical-align: middle;
    color: #2E86AB;
    text-decoration: none;
  }
  .title-panel .email-link:hover { color: #1f5f7d; }
  .title-panel .email-link svg {
    width: 15px; height: 15px;
  }
  
  /* university icon link next to department */
  .title-panel .org-link {
    display: inline-flex;
    align-items: center;
    margin-left: 6px;
    vertical-align: middle;
    color: #2E86AB;
    text-decoration: none;
  }
  .title-panel .org-link:hover { color: #1f5f7d; }
  .title-panel .org-link svg { width: 16px; height: 16px; }

  
  
"))
  ),
  
  # --- Title panel ---
  fluidRow(
    column(
      12,
      div(class = "title-panel",
          h1("Affective polarization levels in comparison"),
          
          div(
            class = "sub",
            HTML(
              'By Departement of Political Science
     <a class="org-link" href="https://www.ipz.uzh.ch/de.html" target="_blank" rel="noopener"
        aria-label="Institute of Political Science (UZH)">
       <!-- tiny university/columns icon (inline SVG) -->
       <svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" aria-hidden="true" focusable="false">
         <path d="M3 10h18M6 10v8M10 10v8M14 10v8M18 10v8M2 18h20" fill="none" stroke="currentColor" stroke-width="1.6"/>
         <path d="M12 4l9 4H3l9-4z" fill="none" stroke="currentColor" stroke-width="1.6"/>
       </svg>
     </a>,
     University of Zurich, Dr. Laurence Brandenberger
     <a class="email-link" href="mailto:laurence.brandenberger@ipz.uzh.ch" aria-label="Email Dr. Laurence Brandenberger">
       <!-- tiny envelope icon -->
       <svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" aria-hidden="true" focusable="false">
         <path d="M3 5h18v14H3z" fill="none" stroke="currentColor" stroke-width="1.6"/>
         <path d="M21 7l-9 6L3 7" fill="none" stroke="currentColor" stroke-width="1.6"/>
       </svg>
     </a>'
            )
          ),
          
          div(class = "source",
              HTML('Data source: CSES data (modules 1–5), <a href="https://cses.org" target="_blank" rel="noopener">cses.org</a>.'))
      )
    )
  ),
  
  # --- Controls row (compact) ---
  fluidRow(
    column(
      6,
      div(class="card",
          h4("Left Panel Figure"),
          radioButtons(
            "left_mode", label = NULL,
            inline = TRUE,
            choices = c("Dots by country × waves" = "dots",
                        "Heatmap (avg by country × waves)" = "heat"),
            selected = "dots"
          )
      )
    )
  ),
  # --- Main row: left long panel + right stacked ---
  fluidRow(class = "main-row",
           column(
             width = 6,
             div(class="card left-col",
                 plotlyOutput("left_plot", height = "200%")
             )
           ),
           column(
             width = 6,
             
             div(class = "half card",
                 div(class = "controls-above",
                     fluidRow(
                       column(4, selectInput("country",  "Country",
                                             choices = countries, selected = countries[1])),
                       column(4, selectInput(
                         "country2", "Compare to",
                         choices  = c("None" = "None", setNames(countries_chr, countries_chr)),
                         selected = "None"
                       )),
                       column(4, selectInput("metric",   "Metric",
                                             choices = metric_choices, selected = "polarization_share"))
                     )
                 ),
                 div(class = "plot-wrap",
                     h4("Country trend over time", style = "margin-top:0;"),
                     plotlyOutput("top_right_plot", height = "100%")
                 )
             ), 
             
             div(style = "height: 18px;"),
             
             div(class = "half card",
                 div(class = "controls-above",
                     fluidRow(
                       column(6, selectInput("xvar", "X-axis", choices = x_choices, selected = "unemployment")),
                       column(6, selectInput("yvar", "Y-axis", choices = y_choices, selected = "polarization_share"))
                     ),
                     fluidRow(
                       column(4, selectInput("color_by", "Color by",
                                             choices = c("None" = "none", "Region" = "region_grouped", "Waves" = "waves"),
                                             selected = "region_grouped")),
                       column(4, selectInput("size_by", "Size by",
                                             choices = c("None" = "none", "Population (log10)" = "population_ln"),
                                             selected = "population_ln")),
                       column(4, checkboxInput("add_lm", "Add regression line", TRUE))
                     )
                 ),
                 div(class = "plot-wrap",
                     h4("Country-year correlation", style = "margin-top:0;"),
                     plotlyOutput("bottom_right_plot", height = "100%")
                 )
             )
           )
  ),
  # --- Bottom full-width explainer ---
  fluidRow(
    column(
      12,
      div(class="footer-card",
          h4("Variable explainer"),
          fluidRow(
            column(4,
                   selectInput(
                     "var_explain",
                     "Choose a variable",
                     choices = c(
                       "polarization_share","hater_share","lover_share","activation_share",
                       "gdp_growth_electionyear","freedomhouse_rating","hdi","population",
                       "unemployment","dis_rel","effpar_leg","bv.dd","waves","country","year"
                     ),
                     selected = "polarization_share"
                   )),
            column(8,
                   uiOutput("var_expl_text"))
          )
      )
    )
  )
)

# -----------------------
# Server
# -----------------------
server <- function(input, output, session) {
  
  # Color map for waves (up to 6). If more levels exist, we recycle.
  wave_levels <- levels(dt$waves)
  wave_cols <- setNames(rep(colors10[c(1,2,3,5,6,9)], length.out = length(wave_levels)), wave_levels)
  
  # -------- Left panel: two modes --------
  left_data_dots <- reactive({
    dt %>%
      group_by(country) %>%
      mutate(max_pol = max(polarization_share, na.rm = TRUE)) %>%
      ungroup() %>%
      mutate(country = fct_reorder(country, max_pol))
  })
  
  
  # 1) helper: are we comparing?
  is_compare <- reactive({
    !is.null(input$country2) && input$country2 != "None"
  })
  
  # 2) keep "Compare to" choices in sync and default to "None"
  observe({
    cc  <- dt %>% distinct(country) %>% arrange(country) %>% pull(country) %>% as.character()
    cur <- isolate(input$country2)
    sel <- if (!is.null(cur) && cur %in% c("None", cc)) cur else "None"
    updateSelectInput(session, "country2",
                      choices  = c("None" = "None", setNames(cc, cc)),
                      selected = sel)
  })
  
  # 3) when primary country changes, optionally auto-clear compare back to None
  observeEvent(input$country, ignoreInit = TRUE, {
    if (is_compare()) updateSelectInput(session, "country2", selected = "None")
  })
  

  left_plot_dots <- reactive({
    p <- ggplot(left_data_dots(), aes(x = polarization_share, y = country, color = waves,
                                      text = paste0(
                                        "<b>", country, "</b><br>",
                                        "Waves: ", waves, "<br>",
                                        "Polarization: ", percent(polarization_share, accuracy = 0.1), "<br>"
                                      ))) +
      geom_point(size = 2) +
      scale_color_manual(values = wave_cols) +
      theme_minimal(base_size = 12) +
      theme(legend.position = "bottom") +
      scale_x_continuous(labels = percent_format(accuracy = 1)) +
      labs(x = NULL, y = NULL, color = "Waves")
    ggplotly(p, tooltip = "text") %>% layout(legend = list(orientation = "h"))
  })
  
  left_data_heat <- reactive({
    dt %>%
      group_by(country) %>%
      mutate(max_pol = max(polarization_share, na.rm = TRUE)) %>%
      ungroup() %>%
      mutate(country = fct_reorder(country, max_pol)) %>%
      group_by(country, waves) %>%
      summarise(polarization_share = mean(polarization_share, na.rm = TRUE), .groups = "drop") %>%
      mutate(
        polarization_bin = cut(
          polarization_share,
          breaks = c(seq(0, 0.5, 0.05)),
          labels = c("0–5%","6–10%","11–15%","16–20%","21–25%","26–30%","31–35%","36–40%","41–45%","45–50%"),
          include.lowest = TRUE
        )
      )
  })
  
  left_plot_heat <- reactive({
    p <- ggplot(left_data_heat(),
                aes(x = waves, y = country, fill = polarization_bin,
                    text = paste0(
                      "<b>", country, "</b><br>",
                      "Waves: ", waves, "<br>",
                      "Polarization: ", round(polarization_share*100, 1), "%<br>",
                      "Bin: ", polarization_bin
                    ))) +
      geom_tile(color = "white", linewidth = 0.1) +
      geom_text(aes(label = paste0(round(polarization_share * 100, 0), "%")),
                color = "white", size = 3) +
      scale_fill_manual(values = rev(colors10), drop = FALSE) +
      labs(x = "Aggregated years (waves)", y = NULL, fill = NULL) +
      theme_minimal(base_size = 12) +
      theme(
        axis.text.x = element_text(angle = 45, hjust = 1),
        panel.grid = element_blank(),
        legend.position = "bottom"
      )
    ggplotly(p, tooltip = "text") %>% layout(legend = list(orientation = "h"))
  })
  
  output$left_plot <- renderPlotly({
    if (identical(input$left_mode, "heat")) left_plot_heat() else left_plot_dots()
  })
  
  # -------- Top-right: country trend over time (select country + metric) --------
  # trend_data <- reactive({
  #   req(input$country, input$metric)
  #   dt %>%
  #     filter(country == input$country) %>%
  #     arrange(year) %>%
  #     mutate(val = .data[[input$metric]])
  # })
  # 
  is_compare <- reactive({
    !is.null(input$country2) && input$country2 != "None"
  })
  trend_data <- reactive({
    req(input$country, input$metric)
    sel <- if (is_compare()) unique(c(input$country, input$country2)) else input$country
    td <- dt %>%
      mutate(country_chr = as.character(country)) %>%
      filter(country_chr %in% sel) %>%
      arrange(country, year) %>%
      mutate(val = .data[[input$metric]])
  })
  
  # output$top_right_plot <- renderPlotly({
  #   lab_y <- names(metric_choices)[match(input$metric, metric_choices)]
  #   p <- ggplot(trend_data(),
  #               aes(x = year, y = val,
  #                   text = paste0(
  #                     "<b>", country, "</b><br>",
  #                     "Year: ", year, "<br>",
  #                     lab_y, ": ", if (input$metric %in% c("polarization_share","lover_share","hater_share","activation_share"))
  #                       paste0(round(val*100,1), "%") else round(val, 2)
  #                   ))) +
  #     geom_line(color = "gray60", linewidth = 1) +
  #     geom_point(color = "steelblue") +
  #     labs(x = "Year", y = lab_y,
  #          title = paste0("Trend in ", lab_y, " — ", input$country)) +
  #     theme_minimal(base_size = 12)
  #   
  #   ggplotly(p, tooltip = "text")

  output$top_right_plot <- renderPlotly({
    lab_y <- names(metric_choices)[match(input$metric, metric_choices)]
    td <- trend_data()
    two <- dplyr::n_distinct(td$country) > 1
    
    # Title adapts automatically
    title_txt <- if (two)
      paste0("Trend in ", lab_y, " — ", input$country, " vs ", input$country2)
    else
      paste0("Trend in ", lab_y, " — ", input$country)
    
    if (two) {
      p <- ggplot(
        td,
        aes(x = year, y = val, color = country, group = country,
            text = paste0("<b>", country, "</b><br>",
                          "Year: ", year, "<br>",
                          lab_y, ": ", sprintf("%.1f%%", val*100)))
      ) +
        geom_line(linewidth = 1.2) +
        geom_point(size = 3.4, alpha = 0.95) +
        labs(color = NULL)
    } else {
      p <- ggplot(
        td,
        aes(x = year, y = val, group = 1,
            text = paste0("<b>", country, "</b><br>",
                          "Year: ", year, "<br>",
                          lab_y, ": ", sprintf("%.1f%%", val*100)))
      ) +
        geom_line(color = "steelblue", linewidth = 1.3) +
        geom_point(color = "steelblue", size = 3.6, alpha = 0.95)
    }
    
    p <- p +
      scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                         limits = c(0, 1)) +
      scale_x_continuous(
        limits = c(year_min, year_max),
        breaks = major_year_ticks,       # 2000/2005/2010/2015/2020 (as you defined)
        minor_breaks = year_seq_all,     # every year
        expand = expansion(mult = c(0.01, 0.03))
      ) +
      labs(x = "Year", y = lab_y, title = title_txt) +
      theme_minimal(base_size = 12) +
      theme(panel.grid.minor = element_line(color = "grey90", linewidth = 0.3)) +
      theme(legend.position = 'bottom')
    
    gp <- ggplotly(p, tooltip = "text") %>%
      layout(
        yaxis = list(range = c(0, 1), tickformat = ".0%"),
        xaxis = list(range = c(year_min, year_max),
                     tickmode = "array",
                     tickvals = major_year_ticks)
      ) %>%
      # faint yearly guides (uses your grid_df defined earlier)
      add_segments(
        data = grid_df, x = ~x, xend = ~xend, y = ~y, yend = ~yend,
        hoverinfo = "skip",
        line = list(color = "rgba(0,0,0,0.12)", width = 1),
        showlegend = FALSE,
        inherit = FALSE
      ) %>%
      layout(
        legend = list(
          orientation = "v",          # vertical stack
          x = 1,  xanchor = "right",  # right edge of legend aligns to right of plot
          y = 1,  yanchor = "top",    # top aligns to top
          bgcolor = "rgba(255,255,255,0.75)",
          bordercolor = "rgba(0,0,0,0.15)",
          borderwidth = 1
        ),
        margin = list(r = 20)         # a touch of right padding
      ) %>% 
      config(displaylogo = FALSE,
             modeBarButtonsToRemove = c("autoScale2d","lasso2d","select2d","zoomIn2d","zoomOut2d","resetScale2d"))
    
    if (!two) gp <- gp %>% layout(showlegend = FALSE)
    gp
  })
  
  
    # output$top_right_plot <- renderPlotly({
  #   lab_y <- names(metric_choices)[match(input$metric, metric_choices)]
  # 
  #   p <- ggplot(trend_data(),
  #               aes(x = year, y = val,
  #                   text = paste0(
  #                     "<b>", country, "</b><br>",
  #                     "Year: ", year, "<br>",
  #                     lab_y, ": ", sprintf("%.1f%%", val*100)
  #                   ))) +
  #     geom_line(aes(group = 1), color = "gray40", linewidth = 1.3, na.rm = TRUE) + 
  #     geom_point(color = "steelblue", size = 3, alpha = 0.95) +  # << bigger dots
  #     scale_y_continuous(labels = scales::percent_format(accuracy = 1),
  #                        limits = c(0, 1)) +
  #     scale_x_continuous(
  #       limits = c(year_min, year_max),
  #       breaks = major_year_ticks,                 # labels only at 2000/05/10/15/20
  #       minor_breaks = year_seq_all,               # a break for every year
  #       expand = expansion(mult = c(0.01, 0.03))
  #     ) +
  #     theme_minimal(base_size = 12) +
  #     theme(
  #       panel.grid.minor = element_line(color = "grey90", linewidth = 0.3)  # show minor grid in static ggplot
  #     ) + 
  #     labs(x = "Year", y = lab_y,
  #          title = paste0("Trend in ", lab_y, " — ", input$country)) +
  #     theme_minimal(base_size = 12)
  #   
  #   ggplotly(p, tooltip = "text") %>%
  #     layout(
  #       yaxis = list(range = c(0, 1), tickformat = ".0%"),
  #       xaxis = list(
  #         range = c(year_min, year_max),
  #         tickmode = "array",
  #         tickvals = major_year_ticks
  #       )
  #     ) %>%
  #     # draw a faint vertical line for every year using our own data frame
  #     add_segments(
  #       data = grid_df,
  #       x = ~x, xend = ~xend,
  #       y = ~y, yend = ~yend,
  #       hoverinfo = "skip",
  #       line = list(color = "rgba(0,0,0,0.12)", width = 1),
  #       showlegend = FALSE,
  #       inherit = FALSE
  #     ) %>%
  #     config(
  #       displaylogo = FALSE,
  #       modeBarButtonsToRemove = c("autoScale2d","lasso2d","select2d","zoomIn2d","zoomOut2d","resetScale2d")
  #     )
  #   
  #   
  #   # ggplotly(p, tooltip = "text") %>%
  #   #   layout(
  #   #     yaxis = list(range = c(0, 1), tickformat = ".0%"),
  #   #     xaxis = list(
  #   #       range = c(year_min, year_max),
  #   #       tickmode = "array",
  #   #       tickvals = major_year_ticks            # labels only at selected years
  #   #     ),
  #   #     # draw a faint vertical line for every year across the plotting area
  #   #     shapes = lapply(year_seq_all, function(x) {
  #   #       list(
  #   #         type = "line",
  #   #         x0 = x, x1 = x,
  #   #         y0 = 0, y1 = 1,
  #   #         xref = "x", yref = "paper",
  #   #         line = list(color = "rgba(0,0,0,0.10)", width = 1)
  #   #       )
  #   #     })
  #   #   ) %>%
  #   #   config(
  #   #     displaylogo = FALSE,
  #   #     modeBarButtonsToRemove = c("autoScale2d","lasso2d","select2d","zoomIn2d","zoomOut2d","resetScale2d")
  #   #   )
  # })
  
  # -------- Bottom-right: correlation scatter (choose X and Y) --------
  # scatter_data <- reactive({
  #   req(input$xvar, input$yvar)
  #   dt %>% mutate(
  #     x = .data[[input$xvar]],
  #     y = .data[[input$yvar]]
  #   )
  # })
  scatter_data <- reactive({
    req(input$xvar, input$yvar)
    dt %>%
      mutate(x = .data[[input$xvar]], y = .data[[input$yvar]]) %>%
      filter(!is.na(x), !is.na(y))
  })
  
  # output$bottom_right_plot <- renderPlotly({
  #   xlab <- names(x_choices)[match(input$xvar, x_choices)]
  #   ylab <- names(y_choices)[match(input$yvar, y_choices)]
  #   
  #   show_x_pct <- input$xvar %in% c("lover_share","hater_share","activation_share","polarization_share")
  #   show_y_pct <- input$yvar %in% c("lover_share","hater_share","activation_share","polarization_share")
  #   
  #   tooltip_txt <- with(scatter_data(), paste0(
  #     "<b>", country, "</b> (", year, ")<br>",
  #     xlab, ": ", if (show_x_pct) paste0(round(x*100,1), "%") else round(x,3), "<br>",
  #     ylab, ": ", if (show_y_pct) paste0(round(y*100,1), "%") else round(y,3)
  #   ))
  #   
  #   p <- ggplot(scatter_data(), aes(x = x, y = y, text = tooltip_txt)) +
  #     geom_point(alpha = 0.6) +
  #     labs(x = xlab, y = ylab) +
  #     theme_minimal(base_size = 12)
  #   
  #   # Convert to Plotly and optionally format axes as percents
  #   gp <- ggplotly(p, tooltip = "text")
  #   if (show_x_pct) gp <- gp %>% layout(xaxis = list(tickformat = ".0%"))
  #   if (show_y_pct) gp <- gp %>% layout(yaxis = list(tickformat = ".0%"))
  #   gp
  # })
  
  fit_df <- reactive({
    d <- scatter_data()
    if (nrow(d) < 2) return(NULL)
    m  <- lm(y ~ x, data = d)
    xs <- seq(min(d$x, na.rm = TRUE), max(d$x, na.rm = TRUE), length.out = 200)
    tibble::tibble(x = xs, y = predict(m, newdata = data.frame(x = xs)))
  })
  
  output$bottom_right_plot <- renderPlotly({
    xlab <- names(x_choices)[match(input$xvar, x_choices)]
    ylab <- names(y_choices)[match(input$yvar, y_choices)]
    
    show_x_pct <- input$xvar %in% c("lover_share","hater_share","activation_share","polarization_share")
    show_y_pct <- input$yvar %in% c("lover_share","hater_share","activation_share","polarization_share")
    
    data <- scatter_data()
    
    aes_color <- if (input$color_by == "none") NULL else rlang::sym(input$color_by)
    aes_size  <- if (input$size_by  == "none") NULL else rlang::sym(input$size_by)
    
    p <- ggplot(data, aes(x = x, y = y,
                          text = paste0(
                            "<b>", country, "</b> (", year, ")<br>",
                            xlab, ": ", if (show_x_pct) paste0(round(x*100,1), "%") else round(x,3), "<br>",
                            ylab, ": ", if (show_y_pct) paste0(round(y*100,1), "%") else round(y,3), "<br>",
                            "Region: ", region_grouped, "<br>",
                            "Waves: ", waves, "<br>",
                            "Population (log10): ", round(population_ln,2)
                          ))) +
      scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
      coord_cartesian(ylim = c(0, 1)) +
      { if (is.null(aes_color) && is.null(aes_size)) ggplot2::geom_point(alpha = 0.6, size = 2) else NULL } +
      { if (!is.null(aes_color) && is.null(aes_size)) ggplot2::geom_point(aes(color = !!aes_color), alpha = 0.7, size = 2.2) else NULL } +
      { if (is.null(aes_color) && !is.null(aes_size)) ggplot2::geom_point(aes(size  = !!aes_size), alpha = 0.6) else NULL } +
      { if (!is.null(aes_color) && !is.null(aes_size)) ggplot2::geom_point(aes(color = !!aes_color, size = !!aes_size), alpha = 0.7) else NULL } +
      labs(x = xlab, y = ylab, color = NULL, size = NULL) +
      theme_minimal(base_size = 12)
    
    if (isTRUE(input$add_lm)) {
      p <- p + ggplot2::geom_smooth(method = "lm", se = FALSE, linewidth = 0.8, color = "gray40")
    }
    
    gp <- ggplotly(p, tooltip = "text") %>%
      config(displaylogo = FALSE,
             modeBarButtonsToRemove = c("autoScale2d","lasso2d","select2d","zoomIn2d","zoomOut2d","resetScale2d"))
    
    if (show_x_pct) gp <- gp %>% layout(xaxis = list(tickformat = ".0%"))
    if (show_y_pct) gp <- gp %>% layout(yaxis = list(tickformat = ".0%"))
    
    if (isTRUE(input$add_lm)) {
      fd <- fit_df()
      if (!is.null(fd)) {
        gp <- gp %>%
          plotly::add_lines(
            data = fd,
            x = ~x, y = ~y,
            name = "OLS",
            inherit = FALSE,
            line = list(color = "rgba(60,60,60,1)", width = 2),
            hoverinfo = "skip",
            showlegend = TRUE
          )
      }
    }
    
    gp
  })
  
  # -------- Variable explainer --------
  output$var_expl_text <- renderUI({
    v <- input$var_explain
    txt <- var_expl[[v]]
    if (is.null(txt)) txt <- "No description yet — add to the codebook list."
    HTML(paste0("<p style='font-size:16px;margin-top:8px;'>", htmltools::htmlEscape(txt), "</p>"))
  })
}

shinyApp(ui, server)
