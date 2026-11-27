library(shiny)
library(bslib)
library(ggplot2)
library(dplyr)
library(DT)
library(scales)

# Deterministic synthetic SaaS / e-commerce dataset (~3,600 rows)
generate_dataset <- function() {
  set.seed(42)
  dates <- seq.Date(Sys.Date() - 179, Sys.Date(), by = "day")
  regions <- c("North America", "Europe", "Asia Pacific", "Latin America")
  categories <- c("Compute", "Databases", "Networking", "Observability")
  tiers <- c("Starter", "Growth", "Enterprise")

  n <- 3600
  df <- data.frame(
    order_id = sprintf("ORD-%05d", seq_len(n)),
    date = sample(dates, n, replace = TRUE),
    region = sample(regions, n, replace = TRUE, prob = c(0.38, 0.28, 0.24, 0.10)),
    category = sample(categories, n, replace = TRUE, prob = c(0.35, 0.30, 0.20, 0.15)),
    tier = sample(tiers, n, replace = TRUE, prob = c(0.50, 0.35, 0.15)),
    units = sample(1:12, n, replace = TRUE),
    stringsAsFactors = FALSE
  )

  base_price <- ifelse(df$category == "Compute", 120,
                ifelse(df$category == "Databases", 180,
                ifelse(df$category == "Networking", 75, 95)))
  tier_mult <- ifelse(df$tier == "Enterprise", 3.2,
               ifelse(df$tier == "Growth", 1.6, 1.0))

  df$revenue <- round(df$units * base_price * tier_mult * runif(n, 0.85, 1.15), 2)
  df$latency_ms <- round(rnorm(n, mean = 42, sd = 12) + ifelse(df$region == "Asia Pacific", 8, 0), 1)
  df$latency_ms <- pmax(df$latency_ms, 8)
  df
}

SALES_DATA <- generate_dataset()
APP_STARTED_AT <- Sys.time()

theme_sa <- bs_theme(
  version = 5,
  bootswatch = "flatly",
  primary = "#3340FE",
  bg = "#F8FAFC",
  fg = "#0F172A"
)

ui <- page_navbar(
  title = "Slicearrow Revenue & Telemetry Analytics",
  theme = theme_sa,
  sidebar = sidebar(
    title = "Filters",
    dateRangeInput(
      "date_range",
      "Date Range",
      start = min(SALES_DATA$date),
      end = max(SALES_DATA$date),
      min = min(SALES_DATA$date),
      max = max(SALES_DATA$date)
    ),
    checkboxGroupInput(
      "regions",
      "Regions",
      choices = sort(unique(SALES_DATA$region)),
      selected = sort(unique(SALES_DATA$region))
    ),
    checkboxGroupInput(
      "categories",
      "Product Lines",
      choices = sort(unique(SALES_DATA$category)),
      selected = sort(unique(SALES_DATA$category))
    ),
    selectInput(
      "tier",
      "Plan Tier",
      choices = c("All", sort(unique(SALES_DATA$tier))),
      selected = "All"
    ),
    hr(),
    downloadButton("download_csv", "Export Filtered CSV", class = "btn-primary w-100")
  ),

  nav_panel(
    "Overview",
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      value_box(
        title = "Total Revenue",
        value = textOutput("kpi_revenue"),
        theme = "primary"
      ),
      value_box(
        title = "Orders",
        value = textOutput("kpi_orders"),
        theme = "info"
      ),
      value_box(
        title = "Avg Order Value",
        value = textOutput("kpi_aov"),
        theme = "success"
      ),
      value_box(
        title = "Avg Latency",
        value = textOutput("kpi_latency"),
        theme = "warning"
      )
    ),
    layout_columns(
      col_widths = c(7, 5),
      card(
        card_header("Daily Revenue Trend"),
        plotOutput("trend_plot", height = "340px")
      ),
      card(
        card_header("Revenue by Product Line"),
        plotOutput("category_plot", height = "340px")
      )
    )
  ),

  nav_panel(
    "Regional & Tier Matrix",
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header("Revenue by Region & Plan Tier"),
        plotOutput("region_tier_plot", height = "360px")
      ),
      card(
        card_header("Regional Summary"),
        tableOutput("region_summary")
      )
    )
  ),

  nav_panel(
    "Data Explorer",
    card(
      card_header("Filtered Orders"),
      DTOutput("orders_table")
    )
  ),

  nav_panel(
    "Runtime Info",
    card(
      card_header("Container & R Environment"),
      verbatimTextOutput("runtime_info")
    )
  )
)

server <- function(input, output, session) {
  filtered <- reactive({
    req(input$date_range, input$regions, input$categories)
    df <- SALES_DATA %>%
      filter(
        date >= input$date_range[1],
        date <= input$date_range[2],
        region %in% input$regions,
        category %in% input$categories
      )
    if (!is.null(input$tier) && input$tier != "All") {
      df <- df %>% filter(tier == input$tier)
    }
    df
  })

  output$kpi_revenue <- renderText({
    dollar(sum(filtered()$revenue))
  })

  output$kpi_orders <- renderText({
    comma(nrow(filtered()))
  })

  output$kpi_aov <- renderText({
    df <- filtered()
    if (nrow(df) == 0) return("$0.00")
    dollar(mean(df$revenue))
  })

  output$kpi_latency <- renderText({
    df <- filtered()
    if (nrow(df) == 0) return("0 ms")
    paste0(round(mean(df$latency_ms), 1), " ms")
  })

  output$trend_plot <- renderPlot({
    df <- filtered() %>%
      group_by(date) %>%
      summarise(daily_rev = sum(revenue), .groups = "drop")

    validate(need(nrow(df) > 0, "No rows match the selected filters."))

    ggplot(df, aes(x = date, y = daily_rev)) +
      geom_area(fill = "#3340FE", alpha = 0.15) +
      geom_line(color = "#3340FE", linewidth = 0.9) +
      scale_y_continuous(labels = label_dollar(scale_cut = cut_short_scale())) +
      labs(x = NULL, y = "Revenue") +
      theme_minimal(base_size = 13)
  })

  output$category_plot <- renderPlot({
    df <- filtered() %>%
      group_by(category) %>%
      summarise(total_rev = sum(revenue), .groups = "drop")

    validate(need(nrow(df) > 0, "No rows match the selected filters."))

    ggplot(df, aes(x = reorder(category, total_rev), y = total_rev, fill = category)) +
      geom_col(show.legend = FALSE) +
      coord_flip() +
      scale_y_continuous(labels = label_dollar(scale_cut = cut_short_scale())) +
      scale_fill_brewer(palette = "Blues", direction = -1) +
      labs(x = NULL, y = "Revenue") +
      theme_minimal(base_size = 13)
  })

  output$region_tier_plot <- renderPlot({
    df <- filtered() %>%
      group_by(region, tier) %>%
      summarise(total_rev = sum(revenue), .groups = "drop")

    validate(need(nrow(df) > 0, "No rows match the selected filters."))

    ggplot(df, aes(x = region, y = total_rev, fill = tier)) +
      geom_col(position = "dodge") +
      scale_y_continuous(labels = label_dollar(scale_cut = cut_short_scale())) +
      labs(x = NULL, y = "Revenue", fill = "Tier") +
      theme_minimal(base_size = 13) +
      theme(axis.text.x = element_text(angle = 15, hjust = 1))
  })

  output$region_summary <- renderTable({
    filtered() %>%
      group_by(Region = region) %>%
      summarise(
        Orders = n(),
        Units = sum(units),
        Revenue = dollar(sum(revenue)),
        `Avg Latency (ms)` = round(mean(latency_ms), 1),
        .groups = "drop"
      )
  })

  output$orders_table <- renderDT({
    filtered() %>%
      arrange(desc(date)) %>%
      head(500) %>%
      datatable(
        options = list(pageLength = 12, scrollX = TRUE),
        rownames = FALSE
      )
  })

  output$runtime_info <- renderText({
    paste(
      sprintf("R Version    : %s", R.version.string),
      sprintf("Shiny Version: %s", as.character(packageVersion("shiny"))),
      sprintf("User / Host  : %s @ %s", Sys.info()[["user"]], Sys.info()[["nodename"]]),
      sprintf("Port         : %s", Sys.getenv("PORT", "3838")),
      sprintf("Uptime (sec) : %s", round(as.numeric(difftime(Sys.time(), APP_STARTED_AT, units = "secs")), 1)),
      sep = "\n"
    )
  })

  output$download_csv <- downloadHandler(
    filename = function() sprintf("slicearrow-analytics-%s.csv", Sys.Date()),
    content = function(file) write.csv(filtered(), file, row.names = FALSE)
  )
}

shinyApp(ui, server)
