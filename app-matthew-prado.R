# ============================================================
#  Global Ad Performance Dashboard — Shiny App
#  Story: "Where does your ad dollar work hardest?"
#  Dataset: global_ads_performance_dataset.csv (1,800 rows)
#  Covers: 3 platforms × 4 campaign types × 5 industries × 7 countries
#          Jan 2024 – Dec 2024
# ============================================================

# ── 0. Packages ──────────────────────────────────────────────
library(shiny)
library(shinydashboard)
library(dplyr)
library(ggplot2)
library(scales)
library(DT)
library(lubridate)
library(plotly)

# ── 1. Load & prep data ──────────────────────────────────────
df_raw <- read.csv("global_ads_performance_dataset.csv",
                   stringsAsFactors = FALSE)
df_raw$date <- as.Date(df_raw$date)

# ── 2. Helper constants ───────────────────────────────────────
PLATFORMS   <- sort(unique(df_raw$platform))
CAMPAIGNS   <- sort(unique(df_raw$campaign_type))
INDUSTRIES  <- sort(unique(df_raw$industry))
COUNTRIES   <- sort(unique(df_raw$country))

METRICS <- c(
  "Return on Ad Spend (ROAS)"    = "ROAS",
  "Click-Through Rate (CTR %)"   = "CTR",
  "Cost Per Acquisition ($)"     = "CPA",
  "Cost Per Click ($)"           = "CPC",
  "Total Revenue ($)"            = "revenue",
  "Total Ad Spend ($)"           = "ad_spend",
  "Total Conversions"            = "conversions",
  "Total Impressions"            = "impressions"
)

PLATFORM_COLORS <- c(
  "Google Ads" = "#4285F4",
  "Meta Ads"   = "#1877F2",
  "TikTok Ads" = "#010101"
)

# ── 3. UI ─────────────────────────────────────────────────────
ui <- dashboardPage(
  skin = "blue",

  dashboardHeader(
    title = tags$span(
      tags$img(src = "https://cdn-icons-png.flaticon.com/512/3135/3135706.png",
               height = "28px", style = "margin-right:8px;"),
      "Global Ad Performance"
    ),
    titleWidth = 300
  ),

  dashboardSidebar(
    width = 270,

    tags$div(
      style = "padding: 12px 15px 4px; color: #ccc; font-size: 12px; font-weight: 600; text-transform: uppercase;",
      "Filters"
    ),

    # ── Date range
    dateRangeInput("date_range", "Date Range",
                   start = min(df_raw$date), end = max(df_raw$date),
                   min   = min(df_raw$date), max = max(df_raw$date),
                   format = "M d, yyyy"),

    # ── Platform
    checkboxGroupInput("platforms", "Platform",
                       choices  = PLATFORMS,
                       selected = PLATFORMS),

    # ── Campaign type
    checkboxGroupInput("campaigns", "Campaign Type",
                       choices  = CAMPAIGNS,
                       selected = CAMPAIGNS),

    # ── Industry
    checkboxGroupInput("industries", "Industry",
                       choices  = INDUSTRIES,
                       selected = INDUSTRIES),

    # ── Country
    checkboxGroupInput("countries", "Country",
                       choices  = COUNTRIES,
                       selected = COUNTRIES),

    tags$hr(style = "border-color:#3c4b64; margin: 8px 0;"),

    # ── Primary metric selector
    selectInput("primary_metric", "Primary Metric",
                choices  = METRICS,
                selected = "ROAS"),

    # ── Group-by selector
    selectInput("group_by", "Compare By",
                choices = c("Platform"       = "platform",
                            "Campaign Type"  = "campaign_type",
                            "Industry"       = "industry",
                            "Country"        = "country"),
                selected = "platform"),

    tags$div(
      style = "padding: 8px 15px; color:#aaa; font-size: 11px;",
      "Data: 1,800 daily records across 3 platforms, 4 campaign types,
       5 industries, and 7 countries — Jan–Dec 2024."
    )
  ),

  dashboardBody(
    tags$head(
      tags$style(HTML("
        .content-wrapper { background: #f4f6f9; }
        .value-box .inner h3 { font-size: 22px; }
        .box-title { font-weight: 700; }
        .info-panel {
          background: #fff;
          border-left: 4px solid #3c8dbc;
          padding: 10px 14px;
          border-radius: 4px;
          margin-bottom: 16px;
          font-size: 13px;
          color: #555;
          line-height: 1.6;
        }
      "))
    ),

    # ── Story intro banner ──────────────────────────────────────
    fluidRow(
      column(12,
        div(class = "info-panel",
          tags$b("📖 Story: Where does your ad dollar work hardest?"),
          tags$br(),
          "This dashboard explores 1,800 daily advertising records from ",
          tags$b("Google Ads, Meta Ads, and TikTok Ads"), " across ",
          tags$b("7 countries"), " and ", tags$b("5 industries"), " throughout 2024. ",
          "Use the filters on the left to drill into any slice of the data. ",
          "Key metrics — ROAS, CTR, CPA, and CPC — reveal which platform, ",
          "campaign type, or market delivers the best return on investment."
        )
      )
    ),

    # ── KPI boxes ─────────────────────────────────────────────
    fluidRow(
      valueBoxOutput("kpi_roas",    width = 3),
      valueBoxOutput("kpi_ctr",     width = 3),
      valueBoxOutput("kpi_cpa",     width = 3),
      valueBoxOutput("kpi_revenue", width = 3)
    ),

    # ── Row 1: Trend + Bar ─────────────────────────────────────
    fluidRow(
      box(
        title = uiOutput("trend_title"), status = "primary", solidHeader = TRUE,
        width = 7, height = 420,
        plotlyOutput("trend_plot", height = "340px")
      ),
      box(
        title = uiOutput("bar_title"), status = "info", solidHeader = TRUE,
        width = 5, height = 420,
        plotlyOutput("bar_plot", height = "340px")
      )
    ),

    # ── Row 2: Scatter + Heatmap ───────────────────────────────
    fluidRow(
      box(
        title = "💡 Spend vs Revenue — Efficiency Bubble Chart",
        status = "success", solidHeader = TRUE,
        width = 6, height = 440,
        tags$p(style = "font-size:12px; color:#777; margin-bottom:6px;",
               "Bubble size = conversions. Dashed line = break-even (ROAS = 1).
               Points above the line are profitable."),
        plotlyOutput("scatter_plot", height = "350px")
      ),
      box(
        title = "🌍 Average ROAS by Country & Platform",
        status = "warning", solidHeader = TRUE,
        width = 6, height = 440,
        tags$p(style = "font-size:12px; color:#777; margin-bottom:6px;",
               "Darker = higher ROAS. Identify the best market–platform combinations."),
        plotlyOutput("heatmap_plot", height = "350px")
      )
    ),

    # ── Row 3: Data Table ──────────────────────────────────────
    fluidRow(
      box(
        title = "📋 Filtered Data (Aggregated by Selected 'Compare By' dimension)",
        status = "primary", solidHeader = TRUE, collapsible = TRUE, collapsed = FALSE,
        width = 12,
        DTOutput("data_table")
      )
    )
  )
)

# ── 4. Server ─────────────────────────────────────────────────
server <- function(input, output, session) {

  # ── Reactive filtered dataset
  df_filtered <- reactive({
    req(input$date_range, input$platforms, input$campaigns,
        input$industries, input$countries)
    df_raw %>%
      filter(
        date >= input$date_range[1],
        date <= input$date_range[2],
        platform      %in% input$platforms,
        campaign_type %in% input$campaigns,
        industry      %in% input$industries,
        country       %in% input$countries
      )
  })

  # ── KPI helpers
  wt_mean <- function(df, metric) {
    if (nrow(df) == 0) return(NA)
    m <- df[[metric]]
    mean(m, na.rm = TRUE)
  }

  # ── KPI Boxes ─────────────────────────────────────────────
  output$kpi_roas <- renderValueBox({
    v <- round(wt_mean(df_filtered(), "ROAS"), 2)
    valueBox(ifelse(is.na(v), "—", v), "Avg ROAS",
             icon = icon("chart-line"), color = "blue")
  })

  output$kpi_ctr <- renderValueBox({
    v <- round(wt_mean(df_filtered(), "CTR") * 100, 2)
    valueBox(ifelse(is.na(v), "—", paste0(v, "%")), "Avg CTR",
             icon = icon("mouse-pointer"), color = "aqua")
  })

  output$kpi_cpa <- renderValueBox({
    v <- round(wt_mean(df_filtered(), "CPA"), 2)
    valueBox(ifelse(is.na(v), "—", paste0("$", v)), "Avg CPA",
             icon = icon("dollar-sign"), color = "orange")
  })

  output$kpi_revenue <- renderValueBox({
    v <- sum(df_filtered()$revenue, na.rm = TRUE)
    valueBox(dollar(v, scale = 1e-6, suffix = "M"), "Total Revenue",
             icon = icon("coins"), color = "green")
  })

  # ── Trend plot ────────────────────────────────────────────
  output$trend_title <- renderUI({
    lbl <- names(METRICS)[METRICS == input$primary_metric]
    paste0("📈 Monthly Trend — ", lbl, " by ", tools::toTitleCase(gsub("_", " ", input$group_by)))
  })

  output$trend_plot <- renderPlotly({
    df <- df_filtered()
    req(nrow(df) > 0)
    metric <- input$primary_metric
    grp    <- input$group_by

    df_trend <- df %>%
      mutate(month = floor_date(date, "month")) %>%
      group_by(month, !!sym(grp)) %>%
      summarise(value = mean(.data[[metric]], na.rm = TRUE), .groups = "drop")

    p <- ggplot(df_trend, aes(x = month, y = value,
                               color = !!sym(grp), group = !!sym(grp))) +
      geom_line(linewidth = 1.1) +
      geom_point(size = 2.5) +
      scale_x_date(date_labels = "%b %Y", date_breaks = "2 months") +
      scale_y_continuous(labels = if (metric %in% c("revenue", "ad_spend", "CPA", "CPC"))
                                      dollar_format() else comma) +
      labs(x = NULL, y = names(METRICS)[METRICS == metric],
           color = tools::toTitleCase(gsub("_", " ", grp))) +
      theme_minimal(base_size = 12) +
      theme(legend.position = "bottom",
            axis.text.x = element_text(angle = 30, hjust = 1))

    if (grp == "platform") p <- p + scale_color_manual(values = PLATFORM_COLORS)
    ggplotly(p, tooltip = c("x", "y", "colour")) %>%
      layout(legend = list(orientation = "h", y = -0.3))
  })

  # ── Bar plot ──────────────────────────────────────────────
  output$bar_title <- renderUI({
    lbl <- names(METRICS)[METRICS == input$primary_metric]
    paste0("📊 Avg ", lbl, " by ", tools::toTitleCase(gsub("_", " ", input$group_by)))
  })

  output$bar_plot <- renderPlotly({
    df  <- df_filtered()
    req(nrow(df) > 0)
    metric <- input$primary_metric
    grp    <- input$group_by

    df_bar <- df %>%
      group_by(!!sym(grp)) %>%
      summarise(value = mean(.data[[metric]], na.rm = TRUE), .groups = "drop") %>%
      arrange(desc(value))

    p <- ggplot(df_bar, aes(x = reorder(!!sym(grp), value), y = value,
                             fill = !!sym(grp),
                             text = paste0(!!sym(grp), ": ", round(value, 2)))) +
      geom_col(width = 0.65, show.legend = FALSE) +
      coord_flip() +
      scale_y_continuous(labels = if (metric %in% c("revenue", "ad_spend", "CPA", "CPC"))
                                      dollar_format() else comma) +
      labs(x = NULL, y = names(METRICS)[METRICS == metric]) +
      theme_minimal(base_size = 12)

    if (grp == "platform") p <- p + scale_fill_manual(values = PLATFORM_COLORS)
    ggplotly(p, tooltip = "text")
  })

  # ── Scatter / bubble plot ─────────────────────────────────
  output$scatter_plot <- renderPlotly({
    df  <- df_filtered()
    req(nrow(df) > 0)
    grp <- input$group_by

    df_sc <- df %>%
      group_by(!!sym(grp)) %>%
      summarise(
        ad_spend    = sum(ad_spend,    na.rm = TRUE),
        revenue     = sum(revenue,     na.rm = TRUE),
        conversions = sum(conversions, na.rm = TRUE),
        .groups     = "drop"
      )

    max_spend <- max(df_sc$ad_spend)

    p <- ggplot(df_sc,
                aes(x = ad_spend, y = revenue,
                    size  = conversions,
                    color = !!sym(grp),
                    text  = paste0(!!sym(grp),
                                   "<br>Spend: $", scales::comma(round(ad_spend)),
                                   "<br>Revenue: $", scales::comma(round(revenue)),
                                   "<br>Conversions: ", scales::comma(conversions)))) +
      geom_abline(slope = 1, intercept = 0, linetype = "dashed",
                  color = "red", linewidth = 0.8, alpha = 0.7) +
      geom_point(alpha = 0.8) +
      scale_size_continuous(range = c(6, 22), guide = "none") +
      scale_x_continuous(labels = dollar_format(scale = 1e-3, suffix = "K")) +
      scale_y_continuous(labels = dollar_format(scale = 1e-3, suffix = "K")) +
      labs(x = "Total Ad Spend", y = "Total Revenue",
           color = tools::toTitleCase(gsub("_", " ", grp))) +
      theme_minimal(base_size = 12) +
      theme(legend.position = "bottom")

    if (grp == "platform") p <- p + scale_color_manual(values = PLATFORM_COLORS)
    ggplotly(p, tooltip = "text") %>%
      layout(legend = list(orientation = "h", y = -0.25))
  })

  # ── Heatmap ───────────────────────────────────────────────
  output$heatmap_plot <- renderPlotly({
    df  <- df_filtered()
    req(nrow(df) > 0)

    df_heat <- df %>%
      group_by(country, platform) %>%
      summarise(ROAS = mean(ROAS, na.rm = TRUE), .groups = "drop")

    p <- ggplot(df_heat,
                aes(x = platform, y = country, fill = ROAS,
                    text = paste0(country, " / ", platform,
                                  "<br>Avg ROAS: ", round(ROAS, 2)))) +
      geom_tile(color = "white", linewidth = 0.6) +
      geom_text(aes(label = round(ROAS, 1)), size = 3.5, color = "white",
                fontface = "bold") +
      scale_fill_gradient(low = "#cfe2f3", high = "#1a5276",
                          name = "Avg ROAS") +
      labs(x = NULL, y = NULL) +
      theme_minimal(base_size = 12) +
      theme(axis.text.x = element_text(angle = 20, hjust = 1),
            panel.grid  = element_blank())

    ggplotly(p, tooltip = "text")
  })

  # ── Data Table ────────────────────────────────────────────
  output$data_table <- renderDT({
    df  <- df_filtered()
    req(nrow(df) > 0)
    grp <- input$group_by

    df_tbl <- df %>%
      group_by(!!sym(grp)) %>%
      summarise(
        Records     = n(),
        `Avg ROAS`  = round(mean(ROAS,    na.rm = TRUE), 2),
        `Avg CTR %` = round(mean(CTR,     na.rm = TRUE) * 100, 3),
        `Avg CPC $` = round(mean(CPC,     na.rm = TRUE), 2),
        `Avg CPA $` = round(mean(CPA,     na.rm = TRUE), 2),
        `Total Spend $`       = round(sum(ad_spend,    na.rm = TRUE)),
        `Total Revenue $`     = round(sum(revenue,     na.rm = TRUE)),
        `Total Conversions`   = sum(conversions, na.rm = TRUE),
        `Total Impressions`   = sum(impressions, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      arrange(desc(`Avg ROAS`))

    datatable(df_tbl,
              options  = list(pageLength = 10, scrollX = TRUE,
                              dom = "Bfrtip"),
              rownames = FALSE,
              class    = "stripe hover compact") %>%
      formatCurrency(c("Total Spend $", "Total Revenue $"),
                     digits = 0) %>%
      formatCurrency(c("Avg CPC $", "Avg CPA $"), digits = 2) %>%
      formatStyle("Avg ROAS",
                  background = styleColorBar(c(0, 12), "#3c8dbc"),
                  color = "black") %>%
      formatStyle("Total Revenue $",
                  color = styleInterval(c(0), c("red", "green")))
  })
}

# ── 5. Launch ─────────────────────────────────────────────────
shinyApp(ui = ui, server = server)
