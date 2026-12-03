# ============================================================
# KENYA MAIZE PRODUCTION INTELLIGENCE DASHBOARD
# ============================================================
{
library(shiny)
library(bslib)
library(bsicons)
library(plotly)
library(dplyr)
library(tidyr)
library(readr)
library(scales)
library(ggplot2)
library(ggrepel)
library(sf)
library(purrr)
library(fitdistrplus)
library(ggridges)
library(viridis)
library(leaflet)
library(gganimate)
}



# ============================================================
# 1. GLOBAL SETTINGS & PALETTE (KENYAN FLAG + AGRI ANALYTICS)
# ============================================================

options(
  scipen = 999,
  shiny.maxRequestSize = 50 * 1024^2
)

PALETTE <- list(
  forest_dark   = "#143D1B",
  forest_green  = "#1B5E20",
  maize_leaf    = "#2E7D32",
  crimson_red   = "#BB0000",
  crimson_soft  = "#E57373",
  ochre_gold    = "#C68B2C",
  sun_amber     = "#E0A82E",
  obsidian      = "#141816",
  slate_ink     = "#37413B",
  surface_bg    = "#F6F8F5",
  card_bg       = "#FFFFFF",
  border_subtle = "rgba(20, 61, 27, 0.14)",
  quadrants = c(
    "Structural Anchors"     = "#1B5E20",
    "Hidden Gems"            = "#C68B2C",
    "Emerging Opportunities" = "#2D6A4F",
    "Structural Deficit"     = "#BB0000"
  ),
  multi_county = c(
    "#1B5E20", "#BB0000", "#C68B2C", "#1D4ED8",
    "#0F766E", "#7C2D12", "#4D7C0F", "#9333EA"
  )
)

metric_label_text <- function(var_name) {
  switch(
    var_name,
    "production_mt" = "Production",
    "yield_mt_ha"   = "Yield",
    "area_ha"       = "Cultivated Area",
    "norm_yield"    = "Normalised Yield",
    tools::toTitleCase(gsub("_", " ", var_name))
  )
}

metric_axis_label <- function(var_name) {
  switch(
    var_name,
    "production_mt" = "Production (Metric Tonnes)",
    "yield_mt_ha"   = "Yield (Mt/Ha)",
    "area_ha"       = "Cultivated Area (Ha)",
    "norm_yield"    = "Normalised Yield (Mt/Ha)",
    tools::toTitleCase(gsub("_", " ", var_name))
  )
}

compute_metric_series <- function(df, var_name, group_cols = "year") {
  df |>
    group_by(across(all_of(group_cols))) |>
    summarise(
      value = if (var_name %in% c("yield_mt_ha", "norm_yield")) {
        col_use <- if (var_name == "norm_yield" && "norm_yield" %in% names(df)) {
          "norm_yield"
        } else {
          "yield_mt_ha"
        }
        if (col_use == "yield_mt_ha") {
          sum(production_mt, na.rm = TRUE) / sum(area_ha, na.rm = TRUE)
        } else {
          mean(norm_yield, na.rm = TRUE)
        }
      } else {
        sum(.data[[var_name]], na.rm = TRUE)
      },
      .groups = "drop"
    )
}

apply_agri_plotly_theme <- function(fig, title = NULL, x_title = NULL, y_title = NULL) {
  fig |>
    layout(
      title = if (!is.null(title)) {
        list(
          text = title,
          font = list(family = "Inter, Roboto, sans-serif", size = 15, color = PALETTE$obsidian),
          x = 0.01,
          xanchor = "left"
        )
      } else {
        NULL
      },
      paper_bgcolor = PALETTE$card_bg,
      plot_bgcolor  = PALETTE$card_bg,
      font = list(family = "Inter, Roboto, sans-serif", size = 12, color = PALETTE$slate_ink),
      xaxis = list(
        title = x_title,
        gridcolor = "rgba(20, 61, 27, 0.08)",
        zerolinecolor = "rgba(20, 61, 27, 0.2)"
      ),
      yaxis = list(
        title = y_title,
        gridcolor = "rgba(20, 61, 27, 0.08)",
        zerolinecolor = "rgba(20, 61, 27, 0.2)"
      ),
      hovermode = "closest"
    )
}


# ============================================================
# 2. DATA PREPARATION
# ============================================================

prepare_production_data <- function(path) {
  production <- read_csv(path, show_col_types = FALSE) |>
    janitor::clean_names()

  production <- production |>
    mutate(
      county = case_when(
        county %in% c("Elgeyo/Marakwet", "Elgeyo Marakwet") ~ "Elgeyo-Marakwet",
        county == "Homabay" ~ "Homa Bay",
        county == "Taita/Taveta" ~ "Taita Taveta",
        county %in% c("Tharaka-Nthi", "Tharaka Nithi") ~ "Tharaka-Nithi",
        TRUE ~ county
      ),
      year = as.integer(year),
      area_ha = as.numeric(area_ha),
      production_mt = as.numeric(production_mt),
      yield_mt_ha = as.numeric(yield_mt_ha),
      yield_mt_ha = if_else(yield_mt_ha <= 0, NA_real_, yield_mt_ha)
    )

  production
}


# ============================================================
# 3. NORMALISATION
# ============================================================

calculate_normalisation <- function(production) {
  annual_production <- production |>
    group_by(year) |>
    summarise(
      area = sum(area_ha, na.rm = TRUE),
      production = sum(production_mt, na.rm = TRUE),
      yield = production / area,
      .groups = "drop"
    )

  loess_model <- loess(yield ~ year, data = annual_production, span = 0.75)

  annual_production <- annual_production |>
    mutate(
      predicted_yield = predict(loess_model, newdata = data.frame(year = year))
    )

  reference_yield <- tail(annual_production$predicted_yield, 1)

  annual_production <- annual_production |>
    mutate(norm_factor = reference_yield / predicted_yield)

  production_normalised <- production |>
    left_join(
      annual_production |> dplyr::select(year, norm_factor),
      by = "year"
    ) |>
    mutate(norm_yield = yield_mt_ha * norm_factor)

  list(
    production = production_normalised,
    annual = annual_production
  )
}


# ============================================================
# 4. COUNTY PRODUCTION LANDSCAPE
# ============================================================

calculate_landscape <- function(production) {
  county_summary <- production |>
    filter(!is.na(area_ha), area_ha > 0) |>
    group_by(county) |>
    summarise(
      land_scale = exp(mean(log(area_ha), na.rm = TRUE)),
      tech_efficiency = mean(norm_yield, na.rm = TRUE),
      .groups = "drop"
    )

  median_land_scale <- median(county_summary$land_scale, na.rm = TRUE)

  homa_bay_eff <- county_summary |>
    filter(county == "Homa Bay") |>
    pull(tech_efficiency)

  if (length(homa_bay_eff) == 0 || is.na(homa_bay_eff)) {
    homa_bay_eff <- median(county_summary$tech_efficiency, na.rm = TRUE)
  }

  anchor <- county_summary |>
    mutate(
      quadrant = case_when(
        land_scale >= median_land_scale & tech_efficiency >= homa_bay_eff ~ "Structural Anchors",
        land_scale < median_land_scale  & tech_efficiency >= homa_bay_eff ~ "Hidden Gems",
        land_scale < median_land_scale  & tech_efficiency < homa_bay_eff  ~ "Emerging Opportunities",
        land_scale >= median_land_scale & tech_efficiency < homa_bay_eff  ~ "Structural Deficit",
        TRUE ~ NA_character_
      )
    )

  list(
    data = anchor,
    median_land_scale = median_land_scale,
    homa_bay_eff = homa_bay_eff
  )
}


# ============================================================
# 5. GLOBAL DATA & SPATIAL LAYER
# ============================================================

production_raw <- prepare_production_data("data/maize-production-2012-2024-Combined.csv")
normalised     <- calculate_normalisation(production_raw)
landscape      <- calculate_landscape(normalised$production)

production        <- normalised$production
anchor            <- landscape$data
median_land_scale <- landscape$median_land_scale
homa_bay_eff      <- landscape$homa_bay_eff

kenya_counties_sf <- tryCatch(
  st_read("data/gadm41_KEN_shp/gadm41_KEN_1.shp", quiet = TRUE) |> st_transform(4326),
  error = function(e) NULL
)


# ============================================================
# 6. UI
# ============================================================

plot_frame <- function(output_ui, label = "Expand plot") {
  div(
    class = "plot-frame",
    output_ui,
    tags$button(
      type = "button",
      class = "plot-expand-btn",
      title = label,
      `aria-label` = label,
      "⛶"
    )
  )
}

kenya_theme <- bs_theme(
  version = 5,
  bg = PALETTE$surface_bg,
  fg = PALETTE$obsidian,
  primary = PALETTE$forest_green,
  secondary = PALETTE$crimson_red,
  success = PALETTE$maize_leaf,
  info = PALETTE$forest_dark,
  warning = PALETTE$ochre_gold,
  danger = PALETTE$crimson_red,
  base_font = font_google("Inter"),
  heading_font = font_google("Plus Jakarta Sans")
)

ui <- page_fillable(
  theme = kenya_theme,

  tags$head(
    tags$style(HTML(paste0("
      html, body {
        height: 100%;
        margin: 0;
        background-color: ", PALETTE$surface_bg, ";
        color: ", PALETTE$obsidian, ";
        overflow: visible;
      }

      .bslib-page-fill {
        height: 100vh !important;
        min-height: 100vh !important;
        overflow: visible !important;
      }

      /* Kenyan flag accent strip across top of dashboard */
      .kenya-flag-bar {
        height: 5px;
        width: 100%;
        background: linear-gradient(
          90deg,
          #141816 0%, #141816 30%,
          #FFFFFF 30%, #FFFFFF 33%,
          #BB0000 33%, #BB0000 65%,
          #FFFFFF 65%, #FFFFFF 68%,
          #1B5E20 68%, #1B5E20 100%
        );
        border-radius: 999px;
        margin-bottom: 0.45rem;
      }

      .dashboard-header {
        display: flex;
        align-items: baseline;
        justify-content: space-between;
        gap: 1rem;
        margin-bottom: 0.35rem;
        padding: 0.25rem 0.1rem;
      }

      .dashboard-title h1,
      .dashboard-title .h2,
      .dashboard-title {
        margin-bottom: 0.15rem;
        color: ", PALETTE$forest_dark, ";
        font-weight: 700;
        letter-spacing: -0.02em;
      }

      .dashboard-subtitle {
        font-size: 0.85rem;
        color: ", PALETTE$slate_ink, ";
        margin-bottom: 0.3rem;
      }

      /* Navigation styling */
      .nav-tabs .nav-link {
        color: ", PALETTE$slate_ink, ";
        font-weight: 500;
        border: none;
        border-bottom: 2.5px solid transparent;
        border-radius: 0;
        padding: 0.55rem 0.95rem;
      }

      .nav-tabs .nav-link:hover {
        color: ", PALETTE$forest_green, ";
        border-bottom-color: rgba(27, 94, 32, 0.35);
      }

      .nav-tabs .nav-link.active {
        color: ", PALETTE$forest_dark, " !important;
        background-color: transparent !important;
        border-bottom: 3px solid ", PALETTE$crimson_red, " !important;
        font-weight: 700;
      }

      .card {
        background-color: ", PALETTE$card_bg, ";
        border: 1px solid ", PALETTE$border_subtle, ";
        border-radius: 12px;
        box-shadow: 0 2px 10px rgba(20, 61, 27, 0.05);
      }

      .card-header {
        background-color: rgba(27, 94, 32, 0.04) !important;
        border-bottom: 1px solid ", PALETTE$border_subtle, " !important;
        color: ", PALETTE$forest_dark, ";
        font-weight: 600;
      }

      .bslib-value-box {
        border-radius: 12px !important;
        border: 1px solid ", PALETTE$border_subtle, " !important;
        box-shadow: 0 2px 10px rgba(20, 61, 27, 0.05) !important;
      }

      /* Fixed dashboard shell with ONE controlled scroll area */
      .dashboard-nav {
        height: calc(100vh - 118px);
        min-height: auto;
        overflow: visible;
      }

      .dashboard-nav .tab-content,
      .dashboard-nav .navset-tab-content {
        min-height: 0;
      }

      .dashboard-nav > div > .tab-content,
      .dashboard-nav > .tab-content {
        height: calc(100% - 48px);
        overflow: visible;
      }

      .dashboard-nav .tab-pane.active,
      .dashboard-nav .tab-pane.show.active {
        height: 100%;
        min-height: 0;
        overflow-y: auto;
        overflow-x: visible;
        padding: 0.25rem 0.45rem 1rem 0.15rem;
        scrollbar-width: thin;
        scrollbar-color: rgba(27, 94, 32, 0.45) transparent;
      }

      .dashboard-nav .tab-pane::-webkit-scrollbar {
        width: 8px;
      }

      .dashboard-nav .tab-pane::-webkit-scrollbar-thumb {
        background: rgba(27, 94, 32, 0.4);
        border-radius: 10px;
      }

      .dashboard-nav .tab-pane::-webkit-scrollbar-track {
        background: transparent;
      }

      .analytics-grid {
        align-items: stretch;
        margin-bottom: 0.75rem;
      }

      .analytics-grid > .card,
      .analytics-grid > div > .card {
        height: 100%;
        margin-bottom: 0;
      }

      .plot-card,
      .plot-card .card-body {
        min-height: 0;
      }

      .dashboard-nav .bslib-navset-card-tab,
      .dashboard-nav .bslib-navset-card-tab > .tab-content,
      .dashboard-nav .bslib-navset-card-tab .tab-pane {
        min-height: 0;
        height: auto !important;
        overflow: visible !important;
      }

      @media (max-width: 900px) {
        html, body, .bslib-page-fill {
          height: auto !important;
          overflow: auto !important;
        }

        .dashboard-nav,
        .dashboard-nav > div > .tab-content,
        .dashboard-nav > .tab-content,
        .dashboard-nav .tab-pane.active,
        .dashboard-nav .tab-pane.show.active {
          height: auto !important;
          overflow: visible !important;
        }
      }

      .plot-frame {
        position: relative;
        width: 100%;
        min-height: 0;
      }

      .plot-expand-btn {
        position: absolute;
        right: 12px;
        bottom: 12px;
        z-index: 1005;
        width: 34px;
        height: 34px;
        padding: 0;
        display: flex;
        align-items: center;
        justify-content: center;
        border: 1px solid rgba(20, 61, 27, 0.2);
        border-radius: 8px;
        background: rgba(255, 255, 255, 0.95);
        color: ", PALETTE$forest_dark, ";
        box-shadow: 0 2px 8px rgba(20, 61, 27, 0.14);
        cursor: pointer;
        font-size: 1.05rem;
        line-height: 1;
      }

      .plot-expand-btn:hover {
        background: ", PALETTE$forest_green, ";
        color: #ffffff;
        transform: translateY(-1px);
      }

      .plot-frame:fullscreen {
        width: 100vw !important;
        height: 100vh !important;
        padding: 1rem;
        box-sizing: border-box;
        background: #ffffff;
        overflow: hidden;
      }

      .plot-frame:fullscreen .html-widget,
      .plot-frame:fullscreen .js-plotly-plot,
      .plot-frame:fullscreen .leaflet-container {
        width: 100% !important;
        height: calc(100vh - 2rem) !important;
      }

      .plot-frame:fullscreen .plot-expand-btn {
        right: 22px;
        bottom: 22px;
      }

      .segment-definition {
        margin-top: 0.25rem;
        font-size: 0.74rem;
        line-height: 1.22;
        font-weight: 400;
        opacity: 0.9;
      }
    "))),

    tags$script(HTML("
      document.addEventListener('click', function(event) {
        const button = event.target.closest('.plot-expand-btn');
        if (!button) return;

        const frame = button.closest('.plot-frame');
        if (!frame) return;

        if (!document.fullscreenElement) {
          if (frame.requestFullscreen) frame.requestFullscreen();
        } else if (document.exitFullscreen) {
          document.exitFullscreen();
        }
      });

      document.addEventListener('fullscreenchange', function() {
        window.dispatchEvent(new Event('resize'));

        setTimeout(function() {
          document.querySelectorAll('.plot-frame .js-plotly-plot').forEach(function(el) {
            if (window.Plotly && Plotly.Plots && Plotly.Plots.resize) {
              Plotly.Plots.resize(el);
            }
          });
        }, 150);
      });
    "))
  ),

  div(class = "kenya-flag-bar"),

  div(
    class = "dashboard-title",
    titlePanel("Kenya Maize Production Intelligence"),
    div(
      class = "dashboard-subtitle",
      "Agricultural Productivity, Spatial Segments & Actuarial Yield Risk (2012–2024)"
    )
  ),

  div(
    class = "dashboard-nav",

    navset_tab(
      id = "main_dashboard_nav",

      # ========================================================
      # 1. NATIONAL PRODUCTION INTELLIGENCE
      # ========================================================

      nav_panel(
        "National Production",

        layout_columns(
          col_widths = c(3, 3, 3, 3),

          value_box(
            "Top Producing County",
            textOutput("topCounty"),
            showcase = bs_icon("award"),
            theme = "success"
          ),

          value_box(
            "Lowest Producing County",
            textOutput("lowCounty"),
            showcase = bs_icon("arrow-down-circle"),
            theme = "danger"
          ),

          value_box(
            "National Production",
            textOutput("totalProd"),
            showcase = bs_icon("database"),
            theme = "primary"
          ),

          value_box(
            "National Yield",
            textOutput("avgYield"),
            showcase = bs_icon("bar-chart"),
            theme = "warning"
          )
        ),

        layout_columns(
          col_widths = c(4, 4, 4),

          selectInput(
            "varInput",
            "National Indicator",
            choices = c(
              "Production" = "production_mt",
              "Yield" = "yield_mt_ha",
              "Cultivated Area" = "area_ha"
            ),
            selected = "production_mt"
          ),

          selectInput(
            "yearAvg",
            "Analysis Year",
            choices = sort(unique(production$year)),
            selected = max(production$year)
          ),

          selectInput(
            "producerView",
            "Producer Ranking",
            choices = c(
              "Top 5 Producers" = "top",
              "Bottom 5 Producers" = "bottom"
            ),
            selected = "top"
          )
        ),

        navset_card_tab(
          id = "national_analysis_tabs",

          nav_panel(
            "National Performance",
            layout_columns(
              col_widths = c(6, 6),

              card(
                card_header("National Performance Trend"),
                plot_frame(plotlyOutput("trendPlot", height = "480px", width = "100%"))
              ),

              card(
                card_header("Top and Bottom County Producers"),
                plot_frame(plotlyOutput("producerRankingPlot", height = "480px", width = "100%"))
              )
            )
          ),

          nav_panel(
            "Production Structure",
            layout_columns(
              col_widths = c(6, 6),

              card(
                card_header("Production vs Cultivated Area"),
                plot_frame(plotlyOutput("scatterProdArea", height = "500px", width = "100%"))
              ),

              card(
                card_header("Year-on-Year Change in Selected Metric"),
                plot_frame(plotlyOutput("pctChange", height = "500px", width = "100%"))
              )
            )
          )
        )
      ),

      # ========================================================
      # 2. COUNTY PERFORMANCE ANALYTICS
      # ========================================================

      nav_panel(
        "County Performance",

        layout_columns(
          col_widths = c(4, 4, 4),

          selectInput(
            "varInputCounty",
            "County Metric",
            choices = c(
              "Production" = "production_mt",
              "Yield" = "yield_mt_ha",
              "Cultivated Area" = "area_ha"
            ),
            selected = "production_mt"
          ),

          selectInput(
            "countyYear",
            "County Ranking Year",
            choices = sort(unique(production$year)),
            selected = max(production$year)
          ),

          selectInput(
            "countySelect",
            "Counties for Trend Comparison",
            choices = sort(unique(production$county)),
            selected = head(sort(unique(production$county)), 4),
            multiple = TRUE
          )
        ),

        navset_card_tab(
          id = "county_analysis_tabs",

          nav_panel(
            "County Performance",
            layout_columns(
              col_widths = c(6, 6),

              card(
                card_header("County Performance Ranking"),
                plot_frame(plotlyOutput("avgCountyBar", height = "500px", width = "100%"))
              ),

              card(
                card_header("Multi-County Trend Comparison"),
                plot_frame(plotlyOutput("multiCountyCompare", height = "500px", width = "100%"))
              )
            )
          ),

          nav_panel(
            "Yield Landscape",
            layout_columns(
              col_widths = c(12),

              card(
                card_header("County Yield Heatmap"),
                plot_frame(plotlyOutput("yieldHeatmap", height = "650px", width = "100%"))
              )
            )
          )
        )
      ),

      # ========================================================
      # 3. STRATEGIC LANDSCAPE
      # ========================================================

      nav_panel(
        "Strategic Landscape",

        layout_columns(
          col_widths = c(3, 3, 3, 3),

          value_box(
            "Structural Anchors",
            div(
              textOutput("nAnchors"),
              div(class = "segment-definition", "Large cultivated land scale + high technical efficiency")
            ),
            theme = "success"
          ),

          value_box(
            "Hidden Gems",
            div(
              textOutput("nGems"),
              div(class = "segment-definition", "Smaller cultivated land scale + high technical efficiency")
            ),
            theme = "warning"
          ),

          value_box(
            "Emerging Opportunities",
            div(
              textOutput("nOpportunities"),
              div(class = "segment-definition", "Smaller cultivated land scale + lower technical efficiency")
            ),
            theme = "primary"
          ),

          value_box(
            "Structural Deficit",
            div(
              textOutput("nDeficit"),
              div(class = "segment-definition", "Large cultivated land scale + lower technical efficiency")
            ),
            theme = "danger"
          )
        ),

        layout_columns(
          col_widths = c(12),

          card(
            card_header("Kenya's Maize Production Landscape"),
            plot_frame(plotlyOutput("strategicLandscape", height = "650px", width = "101%"))
          )
        )
      ),

      # ========================================================
      # 4. NORMALISED YIELD
      # ========================================================

      nav_panel(
        "Normalised Yield",

        layout_columns(
          col_widths = c(6, 6),
          class = "analytics-grid",

          card(
            class = "plot-card",
            card_header("Observed vs Smoothed National Yield"),
            plot_frame(plotlyOutput("normalisationPlot", height = "620px", width = "100%"))
          ),

          card(
            class = "plot-card",
            card_header("Annual Yield Normalisation Factor"),
            plot_frame(plotlyOutput("normalisationFactorPlot", height = "620px", width = "100%"))
          )
        )
      ),

      # ========================================================
      # 5. STOCHASTIC YIELD (ACTUARIAL RISK VIEW)
      # ========================================================

      nav_panel(
        "Stochastic Yield",

        layout_columns(
          col_widths = c(4, 4, 4),

          selectInput(
            "betaCounty",
            "Select County",
            choices = sort(unique(production$county))
          ),

          numericInput(
            "betaCeiling",
            "Biological Ceiling Multiplier",
            value = 1.15,
            min = 1,
            max = 3,
            step = 0.05
          ),

          sliderInput(
            "probYield",
            "Yield Threshold (Mt/Ha)",
            min = 0,
            max = 5,
            value = 2,
            step = 0.1
          )
        ),

        layout_columns(
          col_widths = c(8, 4),
          class = "analytics-grid",

          card(
            class = "plot-card",
            card_header("Probabilistic Yield Distribution"),
            plot_frame(plotlyOutput("betaDensity", height = "620px", width = "100%"))
          ),

          card(
            class = "plot-card",
            card_header("Probability of Exceeding Yield Threshold"),
            plot_frame(plotlyOutput("yieldProbability", height = "620px", width = "100%"))
          )
        )
      ),

      # ========================================================
      # 6. SPATIAL ANALYSIS
      # ========================================================



      # ========================================================
      # 7. DYNAMIC TRENDS
      # ========================================================

      nav_panel(
        "Dynamic Trends",

        layout_columns(
          col_widths = c(4, 4, 4),

          selectInput(
            "trendQuadrant",
            "Strategic Segment",
            choices = names(PALETTE$quadrants),
            selected = "Structural Anchors"
          ),

          selectInput(
            "trendVariable",
            "Variable",
            choices = c(
              "Production" = "production_mt",
              "Normalised Yield" = "norm_yield",
              "Cultivated Area" = "area_ha"
            ),
            selected = "production_mt"
          ),

          checkboxInput(
            "showTrendLabels",
            "Show County Labels",
            TRUE
          )
        ),

        layout_columns(
          col_widths = c(12),

          card(
            card_header("Dynamic County Trends"),
            plot_frame(plotlyOutput("dynamicTrend", height = "620px", width = "100%"))
          )
        )
      )
    )
  )
)


# ============================================================
# 7. SERVER
# ============================================================

server <- function(input, output, session) {

  year_slice <- reactive({
    req(input$yearAvg)
    production |> filter(year == as.integer(input$yearAvg))
  })

  output$topCounty <- renderText({
    year_slice() |>
      group_by(county) |>
      summarise(prod = sum(production_mt, na.rm = TRUE), .groups = "drop") |>
      slice_max(prod, n = 1, with_ties = FALSE) |>
      pull(county)
  })

  output$lowCounty <- renderText({
    year_slice() |>
      group_by(county) |>
      summarise(prod = sum(production_mt, na.rm = TRUE), .groups = "drop") |>
      slice_min(prod, n = 1, with_ties = FALSE) |>
      pull(county)
  })

  output$totalProd <- renderText({
    tot <- sum(year_slice()$production_mt, na.rm = TRUE)
    paste0(comma(round(tot)), " Mt")
  })

  output$avgYield <- renderText({
    df <- year_slice()
    yld <- sum(df$production_mt, na.rm = TRUE) / sum(df$area_ha, na.rm = TRUE)
    paste0(round(yld, 2), " Mt/Ha")
  })

  # ----------------------------------------------------------
  # NATIONAL TREND & % CHANGE
  # ----------------------------------------------------------

  output$trendPlot <- renderPlotly({
    req(input$varInput)
    trend <- compute_metric_series(production, input$varInput, "year")
    lbl <- metric_label_text(input$varInput)

    plot_ly(
      trend,
      x = ~year,
      y = ~value,
      type = "scatter",
      mode = "lines+markers",
      line = list(width = 3, color = PALETTE$forest_green),
      marker = list(size = 8, color = PALETTE$ochre_gold, line = list(color = PALETTE$forest_dark, width = 1)),
      hovertemplate = paste0("<b>%{x}</b><br>", lbl, ": %{y:,.2f}<extra></extra>")
    ) |>
      apply_agri_plotly_theme(
        title = paste("National", lbl, "Trend"),
        x_title = "Year",
        y_title = metric_axis_label(input$varInput)
      )
  })

  output$pctChange <- renderPlotly({
    req(input$varInput)
    lbl <- metric_label_text(input$varInput)

    trend <- compute_metric_series(production, input$varInput, "year") |>
      arrange(year) |>
      mutate(
        pct_change = (value / lag(value) - 1) * 100,
        bar_color = ifelse(pct_change >= 0, PALETTE$maize_leaf, PALETTE$crimson_red)
      ) |>
      filter(!is.na(pct_change))

    plot_ly(
      trend,
      x = ~year,
      y = ~pct_change,
      type = "bar",
      marker = list(color = ~bar_color),
      hovertemplate = paste0("<b>%{x}</b><br>", lbl, " YoY: %{y:+.2f}%<extra></extra>")
    ) |>
      apply_agri_plotly_theme(
        title = paste("Year-on-Year", lbl, "Change"),
        x_title = "Year",
        y_title = "Percentage Change (%)"
      )
  })

  # ----------------------------------------------------------
  # PRODUCTION VS AREA & PRODUCER RANKING
  # ----------------------------------------------------------

  output$scatterProdArea <- renderPlotly({
    req(input$yearAvg)

    dat <- year_slice() |>
      group_by(county) |>
      summarise(
        area_ha = sum(area_ha, na.rm = TRUE),
        production_mt = sum(production_mt, na.rm = TRUE),
        yield_mt_ha = production_mt / area_ha,
        .groups = "drop"
      ) |>
      filter(area_ha > 0, production_mt >= 0, is.finite(yield_mt_ha))

    plot_ly(
      dat,
      x = ~area_ha,
      y = ~production_mt,
      text = ~county,
      type = "scatter",
      mode = "markers",
      size = ~yield_mt_ha,
      sizes = c(8, 28),
      marker = list(
        color = PALETTE$forest_green,
        opacity = 0.82,
        line = list(color = PALETTE$forest_dark, width = 1.2)
      ),
      hovertemplate = paste0(
        "<b>%{text}</b><br>",
        "Area: %{x:,.0f} ha<br>",
        "Production: %{y:,.0f} Mt<extra></extra>"
      )
    ) |>
      apply_agri_plotly_theme(
        title = paste("Production vs Cultivated Area —", input$yearAvg),
        x_title = "Cultivated Area (Ha)",
        y_title = "Production (Metric Tonnes)"
      )
  })

  output$producerRankingPlot <- renderPlotly({
    req(input$yearAvg, input$producerView)

    dat <- year_slice() |>
      group_by(county) |>
      summarise(production = sum(production_mt, na.rm = TRUE), .groups = "drop") |>
      filter(is.finite(production))

    if (input$producerView == "top") {
      dat <- dat |> slice_max(production, n = 5, with_ties = FALSE) |> arrange(production)
      plot_title <- paste("Top 5 Maize Producers —", input$yearAvg)
      bar_col <- PALETTE$forest_green
      line_col <- PALETTE$forest_dark
    } else {
      dat <- dat |> slice_min(production, n = 5, with_ties = FALSE) |> arrange(desc(production))
      plot_title <- paste("Bottom 5 Maize Producers —", input$yearAvg)
      bar_col <- PALETTE$crimson_red
      line_col <- PALETTE$obsidian
    }

    plot_ly(
      dat,
      x = ~production,
      y = ~reorder(county, production),
      type = "bar",
      orientation = "h",
      marker = list(color = bar_col, line = list(color = line_col, width = 0.8)),
      hovertemplate = "<b>%{y}</b><br>Production: %{x:,.0f} Mt<extra></extra>"
    ) |>
      apply_agri_plotly_theme(
        title = plot_title,
        x_title = "Production (Metric Tonnes)",
        y_title = ""
      )
  })

  # ----------------------------------------------------------
  # COUNTY PERFORMANCE, MULTI-COUNTY & HEATMAP
  # ----------------------------------------------------------

  output$avgCountyBar <- renderPlotly({
    req(input$countyYear, input$varInputCounty)
    axis_lbl <- metric_axis_label(input$varInputCounty)

    dat <- production |>
      filter(year == as.integer(input$countyYear)) |>
      compute_metric_series(input$varInputCounty, "county") |>
      filter(is.finite(value)) |>
      arrange(value)

    plot_ly(
      dat,
      x = ~value,
      y = ~reorder(county, value),
      type = "bar",
      orientation = "h",
      marker = list(
        color = PALETTE$maize_leaf,
        line = list(color = PALETTE$forest_dark, width = 0.6)
      ),
      hovertemplate = paste0("<b>%{y}</b><br>", axis_lbl, ": %{x:,.2f}<extra></extra>")
    ) |>
      apply_agri_plotly_theme(
        title = paste("County Ranking —", input$countyYear),
        x_title = axis_lbl,
        y_title = ""
      )
  })

  output$multiCountyCompare <- renderPlotly({
    req(input$countySelect, input$varInputCounty)

    dat <- production |>
      filter(county %in% input$countySelect) |>
      compute_metric_series(input$varInputCounty, c("county", "year"))

    plot_ly(
      dat,
      x = ~year,
      y = ~value,
      color = ~county,
      colors = PALETTE$multi_county,
      type = "scatter",
      mode = "lines+markers",
      line = list(width = 2.4),
      marker = list(size = 6)
    ) |>
      apply_agri_plotly_theme(
        title = paste("Multi-County", metric_label_text(input$varInputCounty), "Trend Comparison"),
        x_title = "Year",
        y_title = metric_axis_label(input$varInputCounty)
      )
  })

  output$yieldHeatmap <- renderPlotly({
    dat <- production |>
      group_by(county, year) |>
      summarise(
        yield = sum(production_mt, na.rm = TRUE) / sum(area_ha, na.rm = TRUE),
        .groups = "drop"
      )

    heat_scale <- list(
      c(0.0, "#F7F4EA"),
      c(0.35, "#E0A82E"),
      c(0.7, "#2E7D32"),
      c(1.0, "#143D1B")
    )

    plot_ly(
      dat,
      x = ~year,
      y = ~county,
      z = ~yield,
      type = "heatmap",
      colorscale = heat_scale,
      colorbar = list(title = "Mt/Ha"),
      hovertemplate = "<b>%{y}</b> (%{x})<br>Yield: %{z:.2f} Mt/Ha<extra></extra>"
    ) |>
      apply_agri_plotly_theme(
        title = "County Yield Heatmap",
        x_title = "Year",
        y_title = "County"
      )
  })

  # ----------------------------------------------------------
  # STRATEGIC LANDSCAPE
  # ----------------------------------------------------------

  output$nAnchors       <- renderText(sum(anchor$quadrant == "Structural Anchors", na.rm = TRUE))
  output$nGems          <- renderText(sum(anchor$quadrant == "Hidden Gems", na.rm = TRUE))
  output$nOpportunities <- renderText(sum(anchor$quadrant == "Emerging Opportunities", na.rm = TRUE))
  output$nDeficit       <- renderText(sum(anchor$quadrant == "Structural Deficit", na.rm = TRUE))

  output$strategicLandscape <- renderPlotly({
    p <- ggplot(
      anchor,
      aes(
        x = land_scale,
        y = tech_efficiency,
        text = paste0(
          "<b>", county, "</b><br>",
          "Strategic Segment: ", quadrant, "<br>",
          "Cultivated Land: ", comma(round(land_scale)), " ha<br>",
          "Technical Efficiency: ", round(tech_efficiency, 2), " Mt/ha"
        )
      )
    ) +
      geom_vline(xintercept = median_land_scale, linetype = "dashed", colour = PALETTE$obsidian, alpha = 0.5) +
      geom_hline(yintercept = homa_bay_eff, linetype = "dashed", colour = PALETTE$crimson_red, alpha = 0.65) +
      annotate(
        "text",
        x = median_land_scale,
        y = max(anchor$tech_efficiency, na.rm = TRUE) * 0.96,
        label = "Median land scale",
        angle = 90,
        vjust = -0.5,
        hjust = 1,
        size = 3.6,
        colour = PALETTE$obsidian,
        fontface = "bold"
      ) +
      annotate(
        "text",
        x = max(anchor$land_scale, na.rm = TRUE) * 0.96,
        y = homa_bay_eff,
        label = "Technical efficiency benchmark",
        hjust = 1,
        vjust = -0.6,
        size = 3.5,
        colour = PALETTE$crimson_red,
        fontface = "bold"
      ) +
      geom_point(
        aes(size = land_scale, fill = quadrant),
        shape = 21,
        colour = "#FFFFFF",
        stroke = 0.85
      ) +
      geom_label_repel(
        aes(label = county),
        size = 3.3,
        colour = PALETTE$obsidian,
        fill = "rgba(255,255,255,0.88)",
        show.legend = FALSE
      ) +
      scale_fill_manual(name = "Strategic Segment", values = PALETTE$quadrants) +
      scale_size_continuous(name = "Cultivated Land Scale (ha)", labels = scales::comma) +
      scale_x_continuous(labels = comma) +
      scale_y_continuous(labels = number_format(accuracy = 0.1)) +
      labs(
        title = "Kenya's Maize Production Landscape",
        subtitle = "Counties classified according to cultivated land scale and technical efficiency",
        x = "Cultivated Land (Ha)",
        y = "Technical Efficiency (Mt/Ha)"
      ) +
      theme_minimal(base_size = 14)

    ggplotly(p, tooltip = "text") |>
      layout(
        paper_bgcolor = PALETTE$card_bg,
        plot_bgcolor  = PALETTE$card_bg,
        legend = list(
          orientation = "v",
          x = 0.99,
          xanchor = "right",
          y = 0.99,
          yanchor = "top",
          bgcolor = "rgba(255,255,255,0.9)",
          bordercolor = PALETTE$border_subtle,
          borderwidth = 1
        ),
        margin = list(r = 25, t = 75, b = 55, l = 70)
      )
  })

  # ----------------------------------------------------------
  # NORMALISED YIELD
  # ----------------------------------------------------------

  output$normalisationPlot <- renderPlotly({
    dat <- normalised$annual |>
      dplyr::select(year, yield, predicted_yield) |>
      pivot_longer(cols = c(yield, predicted_yield), names_to = "series", values_to = "value") |>
      mutate(
        series = recode(
          series,
          yield = "Observed Yield",
          predicted_yield = "Smoothed Yield (LOESS)"
        )
      )

    plot_ly(
      dat,
      x = ~year,
      y = ~value,
      color = ~series,
      colors = c("Observed Yield" = PALETTE$ochre_gold, "Smoothed Yield (LOESS)" = PALETTE$forest_green),
      type = "scatter",
      mode = "lines+markers",
      line = list(width = 2.6)
    ) |>
      apply_agri_plotly_theme(
        title = "Observed vs Smoothed National Yield",
        x_title = "Year",
        y_title = "Yield (Mt/Ha)"
      )
  })

  output$normalisationFactorPlot <- renderPlotly({
    plot_ly(
      normalised$annual,
      x = ~year,
      y = ~norm_factor,
      type = "scatter",
      mode = "lines+markers",
      line = list(width = 2.6, color = PALETTE$crimson_red),
      marker = list(size = 7, color = PALETTE$obsidian)
    ) |>
      apply_agri_plotly_theme(
        title = "Annual Yield Normalisation Factor",
        x_title = "Year",
        y_title = "Normalisation Factor"
      )
  })

  # ----------------------------------------------------------
  # STOCHASTIC YIELD (BETA DISTRIBUTION)
  # ----------------------------------------------------------

  beta_model <- reactive({
    req(input$betaCounty, input$betaCeiling)

    dat <- production |>
      filter(county == input$betaCounty, !is.na(norm_yield))

    req(nrow(dat) >= 3)

    pmin <- 0
    pmax <- max(dat$norm_yield, na.rm = TRUE) * input$betaCeiling

    scaled <- (dat$norm_yield - pmin) / (pmax - pmin)
    scaled <- pmin(pmax(scaled, 0.001), 0.999)

    fit <- fitdist(scaled, "beta", method = "mle")
    list(fit = fit, pmin = pmin, pmax = pmax)
  })

  output$betaDensity <- renderPlotly({
    model <- beta_model()
    grid  <- seq(0.001, 0.999, length.out = 300)

    density <- dbeta(
      grid,
      shape1 = model$fit$estimate[["shape1"]],
      shape2 = model$fit$estimate[["shape2"]]
    )
    actual_yield <- model$pmin + grid * (model$pmax - model$pmin)

    dat <- data.frame(yield = actual_yield, density = density)

    plot_ly(
      dat,
      x = ~yield,
      y = ~density,
      type = "scatter",
      mode = "lines",
      fill = "tozeroy",
      fillcolor = "rgba(27, 94, 32, 0.18)",
      line = list(color = PALETTE$forest_green, width = 2.6),
      hovertemplate = "Normalised Yield: %{x:.2f} Mt/Ha<br>Density: %{y:.3f}<extra></extra>"
    ) |>
      apply_agri_plotly_theme(
        title = paste("Probabilistic Yield Distribution —", input$betaCounty),
        x_title = "Normalised Yield (Mt/Ha)",
        y_title = "Probability Density"
      )
  })

  output$yieldProbability <- renderPlotly({
    model <- beta_model()

    threshold_scaled <- (input$probYield - model$pmin) / (model$pmax - model$pmin)
    threshold_scaled <- max(0, min(1, threshold_scaled))

    probability <- 1 - pbeta(
      threshold_scaled,
      shape1 = model$fit$estimate[["shape1"]],
      shape2 = model$fit$estimate[["shape2"]]
    )

    bar_col <- if (probability >= 0.5) PALETTE$forest_green else PALETTE$crimson_red

    plot_ly(
      x = probability,
      y = "Exceedance",
      type = "bar",
      orientation = "h",
      width = 0.35,
      marker = list(color = bar_col, line = list(color = PALETTE$obsidian, width = 1)),
      hovertemplate = "P(Yield ≥ threshold): %{x:.1%}<extra></extra>"
    ) |>
      apply_agri_plotly_theme(
        title = paste0("P(Yield ≥ ", input$probYield, ") = ", round(probability * 100, 1), "%"),
        x_title = "Probability",
        y_title = ""
      ) |>
      layout(
        xaxis = list(range = c(0, 1), tickformat = ".0%"),
        yaxis = list(showticklabels = FALSE)
      )
  })

  # ----------------------------------------------------------
  # SPATIAL ANALYSIS
  # ----------------------------------------------------------

  output$maizeMap <- renderLeaflet({
    req(!is.null(kenya_counties_sf))

    map_data <- kenya_counties_sf |>
      left_join(anchor, by = c("NAME_1" = "county"))

    bbox <- st_bbox(kenya_counties_sf)

    pal <- colorFactor(
      palette = unname(PALETTE$quadrants),
      domain = names(PALETTE$quadrants)
    )

    leaflet(
      map_data,
      options = leafletOptions(
        minZoom = 5,
        maxZoom = 10,
        worldCopyJump = FALSE,
        maxBoundsViscosity = 1
      )
    ) |>
      fitBounds(
        lng1 = bbox[["xmin"]], lat1 = bbox[["ymin"]],
        lng2 = bbox[["xmax"]], lat2 = bbox[["ymax"]]
      ) |>
      setMaxBounds(
        lng1 = bbox[["xmin"]], lat1 = bbox[["ymin"]],
        lng2 = bbox[["xmax"]], lat2 = bbox[["ymax"]]
      ) |>
      addProviderTiles(providers$CartoDB.Positron) |>
      addPolygons(
        fillColor = ~pal(quadrant),
        weight = 1.1,
        color = "#FFFFFF",
        fillOpacity = 0.82,
        highlightOptions = highlightOptions(
          weight = 2.2,
          color = PALETTE$obsidian,
          bringToFront = TRUE
        ),
        popup = ~paste0(
          "<strong>", NAME_1, "</strong><br>",
          "Segment: ", ifelse(is.na(quadrant), "Unclassified", quadrant), "<br>",
          "Land scale: ", ifelse(is.na(land_scale), "N/A", paste0(comma(round(land_scale)), " ha")), "<br>",
          "Technical efficiency: ", ifelse(is.na(tech_efficiency), "N/A", paste0(round(tech_efficiency, 2), " Mt/ha"))
        )
      ) |>
      addLegend(
        position = "topright",
        pal = pal,
        values = names(PALETTE$quadrants),
        title = "Strategic Segment"
      )
  })

  # ----------------------------------------------------------
  # DYNAMIC TRENDS
  # ----------------------------------------------------------

  trend_data <- reactive({
    req(input$trendQuadrant, input$trendVariable)

    production |>
      left_join(anchor |> dplyr::select(county, quadrant), by = "county") |>
      filter(quadrant == input$trendQuadrant) |>
      compute_metric_series(input$trendVariable, c("county", "year"))
  })

  output$dynamicTrend <- renderPlotly({
    dat <- trend_data()
    y_lbl <- metric_axis_label(input$trendVariable)

    p <- ggplot(
      dat,
      aes(x = year, y = value, group = county, colour = county)
    ) +
      geom_line(linewidth = 1.2) +
      geom_point(size = 2.2) +
      scale_colour_manual(values = rep(PALETTE$multi_county, length.out = max(1, n_distinct(dat$county)))) +
      scale_x_continuous(breaks = sort(unique(dat$year))) +
      labs(
        title = paste(input$trendQuadrant, "— Dynamic Trend"),
        x = "Year",
        y = y_lbl,
        colour = "County"
      ) +
      theme_minimal(base_size = 14)

    if (isTRUE(input$showTrendLabels)) {
      last_pts <- dat |>
        group_by(county) |>
        slice_max(year, n = 1, with_ties = FALSE) |>
        ungroup()

      p <- p + geom_text_repel(
        data = last_pts,
        aes(label = county),
        size = 3.2,
        nudge_x = 0.25,
        direction = "y",
        hjust = 0,
        show.legend = FALSE
      )
    }

    ggplotly(p, tooltip = c("county", "year", "value")) |>
      layout(
        paper_bgcolor = PALETTE$card_bg,
        plot_bgcolor  = PALETTE$card_bg
      )
  })
}


# ============================================================
# 8. RUN APPLICATION
# ============================================================

shinyApp(ui = ui, server = server)

