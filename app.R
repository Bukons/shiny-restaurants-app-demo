suppressPackageStartupMessages({
  library(shiny)
  library(dplyr)
  library(tidyr)
  library(DT)
  library(lubridate)
  library(readr)
  library(stringr)
  library(purrr)
  library(highcharter)
  library(htmltools)
})

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || all(is.na(a))) b else a

demo_today <- as.Date("2026-03-06")
segment_order <- c("COZINHA", "BAR", "GERENTE", "COMPARTILHADO", "OUTRO", "EXCLUIDOS")
segment_labels <- c(
  "COZINHA" = "Kitchen",
  "BAR" = "Bar",
  "GERENTE" = "Management",
  "COMPARTILHADO" = "Shared",
  "OUTRO" = "Other",
  "EXCLUIDOS" = "Excluded"
)

segment_label <- function(x) dplyr::recode(x, !!!as.list(segment_labels), .default = x)

read_demo_data <- function() {
  list(
    restaurants = readr::read_csv("data/restaurants.csv", show_col_types = FALSE),
    purchases   = readr::read_csv("data/purchases.csv", show_col_types = FALSE) %>% mutate(date = as.Date(date)),
    sales       = readr::read_csv("data/sales.csv", show_col_types = FALSE) %>% mutate(date = as.Date(date), datetime = ymd_hms(datetime)),
    consumption = readr::read_csv("data/consumption_daily.csv", show_col_types = FALSE) %>% mutate(date = as.Date(date)),
    inventory   = readr::read_csv("data/inventory_snapshot.csv", show_col_types = FALSE),
    access_log  = readr::read_csv("data/access_log.csv", show_col_types = FALSE) %>% mutate(access_time = ymd_hms(access_time)),
    seg_purchase = readr::read_csv("data/segment_map_purchases.csv", show_col_types = FALSE),
    seg_sales    = readr::read_csv("data/segment_map_sales.csv", show_col_types = FALSE)
  )
}

theme_color <- function(rest) {
  cols <- c(
    "Aurora Bistro" = "#2563eb",
    "Laguna Grill" = "#0f766e",
    "Brasa & Co." = "#b45309",
    "Jardim Taproom" = "#7c3aed",
    "__ALL__" = "#334155"
  )
  cols[[rest]] %||% "#334155"
}

month_label <- function(x) format(as.Date(paste0(x, "-01")), "%b %Y")
week_in_month <- function(day) pmin(((as.integer(day) - 1L) %/% 7L) + 1L, 4L)
fmt_money <- function(x) paste0("R$ ", formatC(x, digits = 2, format = "f", big.mark = ".", decimal.mark = ","))
fmt_qty <- function(x, unit = "") {
  ifelse(is.na(x), "-", paste0(formatC(x, digits = ifelse(abs(x) >= 10, 0, 2), format = "f", decimal.mark = ","), ifelse(nzchar(unit), paste0(" ", unit), "")))
}

sum_weekly_segment <- function(df, value_col = "total_value") {
  df %>%
    mutate(week = week_in_month(day)) %>%
    group_by(segment, week) %>%
    summarise(value = sum(.data[[value_col]], na.rm = TRUE), .groups = "drop") %>%
    mutate(week = paste("WEEK", week)) %>%
    pivot_wider(names_from = week, values_from = value, values_fill = 0) %>%
    {
      week_cols <- paste("WEEK", 1:4)
      for (w in week_cols) if (!w %in% names(.)) .[[w]] <- 0
      .
    } %>%
    select(segment, all_of(paste("WEEK", 1:4))) %>%
    arrange(match(segment, segment_order)) %>%
    mutate(TOTAL = rowSums(across(starts_with("WEEK")), na.rm = TRUE))
}

add_total_row <- function(df, key = "segment") {
  total <- df %>% summarise(across(-all_of(key), ~sum(.x, na.rm = TRUE))) %>% mutate(!!key := "TOTAL") %>% select(all_of(names(df)))
  bind_rows(df, total)
}

compute_cmv_table <- function(purchases_wide, sales_wide) {
  p <- purchases_wide
  s <- sales_wide
  common <- union(p$segment, s$segment)
  p <- full_join(tibble(segment = common), p, by = "segment")
  s <- full_join(tibble(segment = common), s, by = "segment")
  week_cols <- paste("WEEK", 1:4)
  for (w in week_cols) {
    p[[w]] <- p[[w]] %||% 0
    s[[w]] <- s[[w]] %||% 0
  }
  out <- tibble(segment = common)
  for (w in week_cols) out[[w]] <- ifelse(s[[w]] > 0, p[[w]] / s[[w]], NA_real_)
  out$TOTAL <- ifelse(rowSums(s[week_cols], na.rm = TRUE) > 0, rowSums(p[week_cols], na.rm = TRUE) / rowSums(s[week_cols], na.rm = TRUE), NA_real_)
  out <- arrange(out, match(segment, segment_order))
  total_p <- colSums(p[week_cols], na.rm = TRUE)
  total_s <- colSums(s[week_cols], na.rm = TRUE)
  total_row <- tibble(segment = "TOTAL")
  for (w in week_cols) total_row[[w]] <- ifelse(total_s[[w]] > 0, total_p[[w]] / total_s[[w]], NA_real_)
  total_row$TOTAL <- ifelse(sum(total_s, na.rm = TRUE) > 0, sum(total_p, na.rm = TRUE) / sum(total_s, na.rm = TRUE), NA_real_)
  bind_rows(out, total_row)
}

estimate_future <- function(consumption_df, stock_df, restaurant_name, item_code_value, n_days = 4, window_days = 90, margin = 0.30) {
  last_date <- max(consumption_df$date, na.rm = TRUE)
  hist <- consumption_df %>%
    filter(restaurant == restaurant_name, item_code == item_code_value, date > last_date - days(window_days))
  if (!nrow(hist)) return(NULL)
  start_dow <- wday(demo_today, week_start = 1)
  seq_dow <- ((start_dow - 1) + 0:(n_days - 1)) %% 7 + 1
  avg_by_dow <- hist %>% group_by(dow, item_desc, unit) %>% summarise(avg_qty = mean(qty, na.rm = TRUE), .groups = "drop")
  vals <- avg_by_dow$avg_qty[match(seq_dow, avg_by_dow$dow)]
  vals[is.na(vals)] <- 0
  total_need <- sum(vals)
  st <- stock_df %>% filter(restaurant == restaurant_name, item_code == item_code_value) %>% slice(1)
  stock <- st$stock_qty[1] %||% NA_real_
  need_to_buy <- ifelse(is.na(stock), total_need, pmax(total_need - pmax(stock, 0), 0))
  need_safe <- need_to_buy * (1 + margin)
  tibble(
    Item = paste0(unique(hist$item_desc)[1], " (", item_code_value, ")"),
    `Average consumption` = fmt_qty(total_need, unique(hist$unit)[1]),
    `Current stock` = fmt_qty(stock, unique(hist$unit)[1]),
    `Purchase estimate` = fmt_qty(need_to_buy, unique(hist$unit)[1]),
    `Estimate with safety margin` = fmt_qty(need_safe, unique(hist$unit)[1])
  )
}

calc_projection_tables <- function(sel_month_df, cmp_month_df, current_month = FALSE, target_cmv = 0.30) {
  p_cur <- sum_weekly_segment(sel_month_df$purchases)
  s_cur <- sum_weekly_segment(sel_month_df$sales)
  p_cmp <- sum_weekly_segment(cmp_month_df$purchases)
  s_cmp <- sum_weekly_segment(cmp_month_df$sales)

  p_cur <- add_total_row(p_cur)
  s_cur <- add_total_row(s_cur)
  p_cmp <- add_total_row(p_cmp)
  s_cmp <- add_total_row(s_cmp)

  cmv_cur <- compute_cmv_table(sum_weekly_segment(sel_month_df$purchases), sum_weekly_segment(sel_month_df$sales))
  cmv_cmp <- compute_cmv_table(sum_weekly_segment(cmp_month_df$purchases), sum_weekly_segment(cmp_month_df$sales))

  align_diff <- function(a, b) {
    all_seg <- union(a$segment, b$segment)
    aa <- full_join(tibble(segment = all_seg), a, by = "segment")
    bb <- full_join(tibble(segment = all_seg), b, by = "segment")
    week_cols <- setdiff(names(aa), "segment")
    out <- tibble(segment = all_seg)
    for (w in week_cols) out[[w]] <- replace_na(aa[[w]], 0) - replace_na(bb[[w]], 0)
    out
  }

  p_diff <- align_diff(p_cur, p_cmp)
  s_diff <- align_diff(s_cur, s_cmp)
  cmv_diff <- align_diff(cmv_cur, cmv_cmp)

  if (current_month) {
    observed_days <- day(demo_today)
    days_month <- days_in_month(demo_today)
    proj_sales <- s_cur %>% transmute(segment, `Projected sales` = TOTAL * days_month / observed_days)
    p_now <- p_cur %>% transmute(segment, spent_now = TOTAL)
    p_limit <- left_join(proj_sales, p_now, by = "segment") %>%
      mutate(`Purchase ceiling` = pmax((`Projected sales` * target_cmv) - spent_now, 0)) %>%
      select(segment, `Projected sales`, `Purchase ceiling`)
    list(purchases = p_diff, sales = left_join(s_diff, p_limit, by = "segment"), cmv = left_join(cmv_diff, p_limit, by = "segment"))
  } else {
    list(purchases = p_diff, sales = s_diff, cmv = cmv_diff)
  }
}

make_logo_box <- function(restaurant) {
  color <- theme_color(restaurant)
  label <- if (identical(restaurant, "__ALL__")) "All demo restaurants" else restaurant
  div(style = paste0("background:", color, ";color:white;padding:14px 18px;border-radius:14px;display:inline-block;font-weight:700;min-width:260px;"), label)
}

sanitize_id <- function(x) gsub("[^A-Za-z0-9_]", "_", x)

make_purchase_hc <- function(df_raw, segment_value, restaurant_name, month_value) {
  df_seg <- df_raw %>% filter(segment == segment_value)
  if (!nrow(df_seg)) return(highchart() %>% hc_title(text = "No data"))

  df_sub <- df_seg %>%
    filter(segment != "EXCLUIDOS") %>%
    group_by(subgroup) %>%
    summarise(value = sum(total_value, na.rm = TRUE), .groups = "drop") %>%
    arrange(desc(value))

  df_items <- df_seg %>%
    filter(segment != "EXCLUIDOS") %>%
    group_by(subgroup, item_code, item_desc) %>%
    summarise(value = sum(total_value, na.rm = TRUE), .groups = "drop")

  main_series <- df_sub %>%
    mutate(drilldown = paste0("PUR_", sanitize_id(subgroup))) %>%
    transmute(name = subgroup, y = value, drilldown = drilldown) %>%
    list_parse()

  item_series <- lapply(unique(df_sub$subgroup), function(sg) {
    sg_data <- df_items %>% filter(subgroup == sg) %>% arrange(desc(value))
    list(
      id = paste0("PUR_", sanitize_id(sg)),
      name = paste("Items in", sg),
      data = lapply(seq_len(nrow(sg_data)), function(i) {
        list(
          name = paste0(sg_data$item_desc[i], " (", sg_data$item_code[i], ")"),
          y = as.numeric(sg_data$value[i]),
          custom = list(isRealItem = TRUE, code = as.character(sg_data$item_code[i]), item_desc = as.character(sg_data$item_desc[i]))
        )
      })
    )
  })

  title_rest <- if (identical(restaurant_name, "__ALL__")) "All demo restaurants" else restaurant_name

  highchart() %>%
    hc_chart(type = "bar") %>%
    hc_title(text = paste0("Purchases — ", segment_label(segment_value), " — ", title_rest, " — ", month_value)) %>%
    hc_subtitle(text = "Click a subgroup to drill down. Click an item bar to open quotation and purchase estimate.") %>%
    hc_xAxis(type = "category") %>%
    hc_add_series(name = "Subgroups", colorByPoint = TRUE, data = main_series) %>%
    hc_drilldown(allowPointDrilldown = TRUE, series = item_series,
                 drillUpButton = list(position = list(align = "right", verticalAlign = "bottom", y = -10))) %>%
    hc_tooltip(pointFormat = "Value: <b>R$ {point.y:,.2f}</b>") %>%
    hc_plotOptions(series = list(
      animation = FALSE,
      dataLabels = list(enabled = TRUE, format = "R$ {point.y:,.2f}", style = list(fontSize = "11px"), align = "left", inside = FALSE, x = 5),
      point = list(events = list(click = JS(
        "function () {
           var c = this.series.chart;
           if (this.custom && this.custom.isRealItem && window.Shiny && Shiny.setInputValue) {
             Shiny.setInputValue('clicked_purchase_item', {
               code: this.custom.code || null,
               label: this.name || null,
               item_desc: this.custom.item_desc || null,
               chartTitle: (c.title && c.title.textStr) || null,
               nonce: Date.now()
             }, {priority: 'event'});
           }
         }"
      )))
    )) %>%
    hc_colors(c("#2563eb", "#0ea5e9", "#14b8a6", "#22c55e", "#84cc16", "#eab308", "#f97316", "#ef4444", "#8b5cf6", "#ec4899")) %>%
    hc_exporting(enabled = TRUE)
}

make_sales_hc <- function(df_raw, segment_value, restaurant_name, month_value) {
  df_seg <- df_raw %>% filter(segment == segment_value)
  if (!nrow(df_seg)) return(highchart() %>% hc_title(text = "No data"))

  df_grp <- df_seg %>%
    group_by(group) %>%
    summarise(value = sum(total_value, na.rm = TRUE), .groups = "drop") %>%
    arrange(desc(value))

  df_items <- df_seg %>%
    group_by(group, item_code, item_desc) %>%
    summarise(value = sum(total_value, na.rm = TRUE), .groups = "drop")

  main_series <- df_grp %>%
    mutate(drilldown = paste0("SAL_", sanitize_id(group))) %>%
    transmute(name = group, y = value, drilldown = drilldown) %>%
    list_parse()

  item_series <- lapply(unique(df_grp$group), function(gr) {
    gr_data <- df_items %>% filter(group == gr) %>% arrange(desc(value))
    list(
      id = paste0("SAL_", sanitize_id(gr)),
      name = paste("Items in", gr),
      data = lapply(seq_len(nrow(gr_data)), function(i) {
        list(
          name = paste0(gr_data$item_desc[i], " (", gr_data$item_code[i], ")"),
          y = as.numeric(gr_data$value[i]),
          custom = list(isRealItem = TRUE, code = as.character(gr_data$item_code[i]), item_desc = as.character(gr_data$item_desc[i]))
        )
      })
    )
  })

  title_rest <- if (identical(restaurant_name, "__ALL__")) "All demo restaurants" else restaurant_name

  highchart() %>%
    hc_chart(type = "bar") %>%
    hc_title(text = paste0("Sales — ", segment_label(segment_value), " — ", title_rest, " — ", month_value)) %>%
    hc_subtitle(text = "Click a group to drill down. Click an item bar to compare selling price across restaurants.") %>%
    hc_xAxis(type = "category") %>%
    hc_add_series(name = "Groups", colorByPoint = TRUE, data = main_series) %>%
    hc_drilldown(allowPointDrilldown = TRUE, series = item_series,
                 drillUpButton = list(position = list(align = "right", verticalAlign = "bottom", y = -10))) %>%
    hc_tooltip(pointFormat = "Value: <b>R$ {point.y:,.2f}</b>") %>%
    hc_plotOptions(series = list(
      animation = FALSE,
      dataLabels = list(enabled = TRUE, format = "R$ {point.y:,.2f}", style = list(fontSize = "11px"), align = "left", inside = FALSE, x = 5),
      point = list(events = list(click = JS(
        "function () {
           var c = this.series.chart;
           if (this.custom && this.custom.isRealItem && window.Shiny && Shiny.setInputValue) {
             Shiny.setInputValue('clicked_sales_item', {
               code: this.custom.code || null,
               label: this.name || null,
               item_desc: this.custom.item_desc || null,
               chartTitle: (c.title && c.title.textStr) || null,
               nonce: Date.now()
             }, {priority: 'event'});
           }
         }"
      )))
    )) %>%
    hc_colors(c("#7c3aed", "#8b5cf6", "#a855f7", "#d946ef", "#ec4899", "#f43f5e", "#ef4444", "#f97316", "#eab308", "#22c55e")) %>%
    hc_exporting(enabled = TRUE)
}

make_detail_hc <- function(df, time_level, view_mode, series_col) {
  validate(need(nrow(df) > 0, "No data for this selection"))

  if (view_mode == "Year-over-year" && time_level != "Year") {
    if (time_level == "Month") {
      plot_df <- df %>%
        mutate(Year = factor(year(date)), X = month(date), Label = month.abb[X]) %>%
        group_by(Year, X, Label, .data[[series_col]]) %>%
        summarise(value = sum(total_value, na.rm = TRUE), .groups = "drop")
      hc <- highchart() %>% hc_chart(type = "line")
      for (yy in unique(plot_df$Year)) {
        dyy <- plot_df %>% filter(Year == yy)
        if (length(unique(plot_df[[series_col]])) > 1) {
          for (ss in unique(dyy[[series_col]])) {
            ds <- dyy %>% filter(.data[[series_col]] == ss) %>% arrange(X)
            hc <- hc %>% hc_add_series(name = paste(yy, ss, sep = " — "), data = purrr::transpose(list(x = ds$X, y = ds$value)))
          }
        } else {
          ds <- dyy %>% arrange(X)
          hc <- hc %>% hc_add_series(name = as.character(yy), data = purrr::transpose(list(x = ds$X, y = ds$value)))
        }
      }
      hc %>% hc_xAxis(title = list(text = "Month"), categories = month.abb) %>% hc_yAxis(title = list(text = "Value"))
    } else {
      plot_df <- df %>%
        mutate(Year = factor(year(date)), slot = (month(date) - 1) * 4 + week_in_month(day), slot_label = paste0(month.abb[month(date)], "-W", week_in_month(day))) %>%
        group_by(Year, slot, slot_label, .data[[series_col]]) %>%
        summarise(value = sum(total_value, na.rm = TRUE), .groups = "drop")
      labels <- plot_df %>% distinct(slot, slot_label) %>% arrange(slot)
      hc <- highchart() %>% hc_chart(type = "line")
      for (yy in unique(plot_df$Year)) {
        dyy <- plot_df %>% filter(Year == yy)
        if (length(unique(plot_df[[series_col]])) > 1) {
          for (ss in unique(dyy[[series_col]])) {
            ds <- dyy %>% filter(.data[[series_col]] == ss) %>% arrange(slot)
            hc <- hc %>% hc_add_series(name = paste(yy, ss, sep = " — "), data = purrr::transpose(list(x = ds$slot, y = ds$value)))
          }
        } else {
          ds <- dyy %>% arrange(slot)
          hc <- hc %>% hc_add_series(name = as.character(yy), data = purrr::transpose(list(x = ds$slot, y = ds$value)))
        }
      }
      hc %>% hc_xAxis(categories = labels$slot_label, title = list(text = "Month-week slot")) %>% hc_yAxis(title = list(text = "Value"))
    }
  } else {
    if (time_level == "Year") {
      plot_df <- df %>% mutate(period = as.character(year(date))) %>% group_by(period, .data[[series_col]]) %>% summarise(value = sum(total_value, na.rm = TRUE), .groups = "drop")
    } else if (time_level == "Month") {
      plot_df <- df %>% mutate(period = format(date, "%Y-%m")) %>% group_by(period, .data[[series_col]]) %>% summarise(value = sum(total_value, na.rm = TRUE), .groups = "drop")
    } else {
      plot_df <- df %>% mutate(period = paste0(format(date, "%Y-%m"), "-W", week_in_month(day))) %>% group_by(period, .data[[series_col]]) %>% summarise(value = sum(total_value, na.rm = TRUE), .groups = "drop")
    }
    hc <- highchart() %>% hc_chart(type = "line")
    for (ss in unique(plot_df[[series_col]])) {
      ds <- plot_df %>% filter(.data[[series_col]] == ss)
      hc <- hc %>% hc_add_series(name = ss, data = ds$value)
    }
    hc %>% hc_xAxis(categories = unique(plot_df$period), title = list(text = time_level)) %>% hc_yAxis(title = list(text = "Value"))
  }
}

ui <- fluidPage(
  tags$head(
    tags$style(HTML(" 
      body { background:#f8fafc; }
      .panel-card { background:white; border-radius:16px; padding:16px; box-shadow:0 1px 6px rgba(15,23,42,.08); margin-bottom:16px; }
      .small-note { color:#475569; font-size:12px; }
      .click-note { background:#eff6ff; border:1px dashed #60a5fa; color:#1d4ed8; border-radius:12px; padding:10px 12px; margin-bottom:10px; font-size:13px; font-weight:600; }
      .topbar { text-align:center; margin:16px 0 8px 0; }
      .filter-row { background:white; border-radius:16px; padding:14px 16px; box-shadow:0 1px 6px rgba(15,23,42,.08); margin-bottom:16px; }
      .nav-tabs > li > a { font-weight:600; }
    "))
  ),
  titlePanel("restaurant-cmv-ops-demo"),
  div(class = "topbar", uiOutput("logo_ui")),
  fluidRow(
    column(12,
           div(class = "filter-row",
               fluidRow(
                 column(3, selectInput("profile", "Simulated viewer profile", choices = c("Admin Office", "Aurora Manager", "Laguna Manager", "Brasa Manager", "Jardim Manager"))),
                 column(3, uiOutput("restaurant_ui")),
                 column(3, selectInput("selected_month", "Analysis month", choices = NULL)),
                 column(3, div(style = "padding-top:25px;", htmlOutput("context_note")))
               )
           )
    )
  ),
  tabsetPanel(
    id = "main_tabs",
    tabPanel("CMV",
             div(class = "panel-card", h4("CMV by segment"), DTOutput("tbl_cmv")),
             div(class = "panel-card", div(class = "click-note", "Click any row below to open the interactive purchase drilldown chart."), h4("Purchases by segment"), DTOutput("tbl_purchases")),
             div(class = "panel-card", div(class = "click-note", "Click any row below to open the interactive sales drilldown chart."), h4("Sales by segment"), DTOutput("tbl_sales")),
             div(class = "panel-card", h4("Excluded items"), DTOutput("tbl_excluded"))
    ),
    tabPanel("CMV projections",
             div(class = "panel-card",
                 fluidRow(
                   column(4, radioButtons("cmp_mode", "Compare against", choices = c("Previous month", "Same month last year"), inline = TRUE)),
                   column(8, div(style = "padding-top:24px;", textOutput("cmp_text")))
                 ),
                 h4("Δ CMV"), DTOutput("tbl_cmv_diff"),
                 h4("Δ Purchases"), DTOutput("tbl_purchases_diff"),
                 h4("Δ Sales"), DTOutput("tbl_sales_diff")
             )
    ),
    tabPanel("Quotation",
             div(class = "panel-card",
                 fluidRow(
                   column(4, selectInput("quote_subgroup", "Purchase subgroup", choices = NULL)),
                   column(4, div(style = "padding-top:26px;", span(class = "small-note", "Subgroup-wide supplier price comparison across all demo restaurants.")))
                 ),
                 DTOutput("tbl_quote")
             )
    ),
    tabPanel("Purchase estimate",
             div(class = "panel-card",
                 fluidRow(
                   column(4, selectInput("est_subgroup", "Purchase subgroup", choices = NULL)),
                   column(4, radioButtons("est_window", "Historical window", choices = c("30 days" = 30, "60 days" = 60, "90 days" = 90), inline = TRUE)),
                   column(4, radioButtons("est_margin", "Safety margin", choices = c("10%" = 0.10, "20%" = 0.20, "30%" = 0.30), inline = TRUE))
                 ),
                 sliderInput("est_days", "Estimate required inventory coverage (days ahead)", min = 2, max = 7, value = 4, step = 1),
                 DTOutput("tbl_estimate_subgroup")
             )
    ),
    tabPanel("Segmentation",
             div(class = "panel-card",
                 fluidRow(
                   column(4, radioButtons("seg_kind", "Mapping", choices = c("Purchases", "Sales"), inline = TRUE)),
                   column(8, div(style = "padding-top:24px;", actionButton("seg_add", "Add row"), actionButton("seg_del", "Delete selected row"), actionButton("seg_reset", "Reset demo mapping")))
                 ),
                 DTOutput("tbl_segmentation")
             )
    ),
    tabPanel("Access log", div(class = "panel-card", DTOutput("tbl_access"))),
    tabPanel("Purchases & sales",
             div(class = "panel-card",
                 fluidRow(
                   column(3, radioButtons("detail_kind", "Analyze", choices = c("Purchases", "Sales"), inline = TRUE)),
                   column(5, uiOutput("detail_series_ui")),
                   column(4, uiOutput("detail_item_ui"))
                 ),
                 fluidRow(
                   column(4, radioButtons("time_level", "Time grain", choices = c("Year", "Month", "Week"), inline = TRUE)),
                   column(4, radioButtons("view_mode", "View mode", choices = c("Continuous", "Year-over-year"), inline = TRUE)),
                   column(4, uiOutput("year_filter_ui"))
                 ),
                 div(class = "click-note", "The chart starts with all available groups or subgroups. Use the selectors to isolate one or several series, or keep all of them together for a richer operational view."),
                 highchartOutput("detail_plot", height = 520)
             )
    ),
    tabPanel("Inventory study",
             div(class = "panel-card",
                 fluidRow(
                   column(4, selectInput("inv_metric", "Metric", choices = c("Negative adjustments", "Positive adjustments", "Losses", "Negative stock"))),
                   column(4, selectInput("inv_subgroup", "Subgroup", choices = c("All"))),
                   column(4, span(class = "small-note", style = "display:block;padding-top:28px;", "Built from a fictional inventory event snapshot."))
                 ),
                 highchartOutput("inv_plot", height = 420),
                 DTOutput("tbl_inventory")
             )
    )
  )
)

server <- function(input, output, session) {
  data <- read_demo_data()

  observe({
    months <- sort(unique(data$sales$month), decreasing = TRUE)
    updateSelectInput(session, "selected_month", choices = months, selected = max(months))
  })

  profile_restaurant <- reactive({
    switch(input$profile,
           "Aurora Manager" = "Aurora Bistro",
           "Laguna Manager" = "Laguna Grill",
           "Brasa Manager" = "Brasa & Co.",
           "Jardim Manager" = "Jardim Taproom",
           "__ALL__")
  })

  observe({
    choices <- c("All demo restaurants" = "__ALL__", data$restaurants$restaurant)
    updateSelectInput(session, "restaurant", choices = choices, selected = profile_restaurant())
  })

  output$restaurant_ui <- renderUI({
    selectInput("restaurant", "Restaurant", choices = c("All demo restaurants" = "__ALL__", data$restaurants$restaurant), selected = profile_restaurant())
  })

  output$context_note <- renderText({
    rest <- input$restaurant %||% "__ALL__"
    month <- input$selected_month %||% ""
    paste0("Demo scope: ", ifelse(rest == "__ALL__", "all restaurants", rest), " | ", month_label(month))
  })

  output$logo_ui <- renderUI({ make_logo_box(input$restaurant %||% "__ALL__") })

  active_seg_purchase <- reactiveVal(data$seg_purchase)
  active_seg_sales <- reactiveVal(data$seg_sales)

  seg_purchase_applied <- reactive({
    base <- data$purchases
    seg_all <- active_seg_purchase()
    spec <- seg_all %>% filter(restaurant_scope != "ALL")
    glob <- seg_all %>% filter(restaurant_scope == "ALL")
    base %>%
      left_join(glob %>% select(subgroup, item_code, segment_global = segment, special_global = special_segment), by = c("subgroup", "item_code")) %>%
      left_join(spec %>% rename(restaurant = restaurant_scope) %>% select(restaurant, subgroup, item_code, segment_spec = segment, special_spec = special_segment), by = c("restaurant", "subgroup", "item_code")) %>%
      mutate(segment = coalesce(segment_spec, segment_global, segment), special_segment = coalesce(special_spec, special_global, ""))
  })

  seg_sales_applied <- reactive({
    base <- data$sales
    seg_all <- active_seg_sales()
    glob <- seg_all %>% filter(restaurant_scope == "ALL")
    base %>%
      left_join(glob %>% select(group, item_code, segment_map = segment, special_segment), by = c("group", "item_code")) %>%
      mutate(segment = coalesce(segment_map, segment))
  })

  selected_rest <- reactive(input$restaurant %||% "__ALL__")
  selected_month <- reactive(input$selected_month %||% max(data$sales$month))

  purchases_month <- reactive({
    df <- seg_purchase_applied() %>% filter(month == selected_month())
    if (!identical(selected_rest(), "__ALL__")) df <- df %>% filter(restaurant == selected_rest())
    if (identical(selected_month(), format(demo_today, "%Y-%m"))) df <- df %>% filter(date <= demo_today)
    df
  })

  sales_month <- reactive({
    df <- seg_sales_applied() %>% filter(month == selected_month())
    if (!identical(selected_rest(), "__ALL__")) df <- df %>% filter(restaurant == selected_rest())
    if (identical(selected_month(), format(demo_today, "%Y-%m"))) df <- df %>% filter(date <= demo_today)
    df
  })

  current_tables <- reactive({
    p <- add_total_row(sum_weekly_segment(purchases_month()))
    s <- add_total_row(sum_weekly_segment(sales_month()))
    cmv <- compute_cmv_table(sum_weekly_segment(purchases_month()), sum_weekly_segment(sales_month()))
    list(purchases = p, sales = s, cmv = cmv)
  })

  present_segment_table <- function(df) {
    df %>% mutate(segment = ifelse(segment == "TOTAL", "TOTAL", segment_label(segment)))
  }

  output$tbl_purchases <- renderDT({
    df <- present_segment_table(current_tables()$purchases)
    datatable(df, rownames = FALSE, selection = "single", options = list(dom = "t", pageLength = 10, scrollX = TRUE)) %>%
      formatCurrency(columns = grep("WEEK|TOTAL", names(df), value = TRUE), currency = "R$ ", digits = 2, mark = ".", dec.mark = ",")
  })

  output$tbl_sales <- renderDT({
    df <- present_segment_table(current_tables()$sales)
    datatable(df, rownames = FALSE, selection = "single", options = list(dom = "t", pageLength = 10, scrollX = TRUE)) %>%
      formatCurrency(columns = grep("WEEK|TOTAL", names(df), value = TRUE), currency = "R$ ", digits = 2, mark = ".", dec.mark = ",")
  })

  output$tbl_cmv <- renderDT({
    df <- present_segment_table(current_tables()$cmv)
    datatable(df, rownames = FALSE, options = list(dom = "t", pageLength = 10, scrollX = TRUE)) %>%
      formatPercentage(columns = grep("WEEK|TOTAL", names(df), value = TRUE), digits = 1)
  })

  output$tbl_excluded <- renderDT({
    df <- purchases_month() %>%
      filter(segment == "EXCLUIDOS") %>%
      group_by(subgroup, item_desc) %>%
      summarise(total_value = sum(total_value), .groups = "drop") %>%
      arrange(desc(total_value))
    datatable(df, rownames = FALSE, options = list(dom = "t", pageLength = 8)) %>%
      formatCurrency("total_value", currency = "R$ ", digits = 2, mark = ".", dec.mark = ",")
  })

  purchase_modal_state <- reactiveValues(segment = NULL)
  sales_modal_state <- reactiveValues(segment = NULL)

  observeEvent(input$tbl_purchases_rows_selected, {
    idx <- input$tbl_purchases_rows_selected
    req(length(idx) == 1)
    seg <- current_tables()$purchases$segment[idx]
    if (seg == "TOTAL") return()
    purchase_modal_state$segment <- seg
    showModal(modalDialog(
      title = paste("Purchases drilldown —", segment_label(seg)),
      size = "l",
      div(class = "click-note", "Click a subgroup to open its item-level drilldown. Then click an item bar to open quotation and purchase estimate."),
      highchartOutput("hc_purchase_modal", height = "600px"),
      footer = modalButton("Close"),
      easyClose = TRUE
    ))
  })

  output$hc_purchase_modal <- renderHighchart({
    req(purchase_modal_state$segment)
    make_purchase_hc(purchases_month(), purchase_modal_state$segment, selected_rest(), selected_month())
  })

  observeEvent(input$clicked_purchase_item, {
    code <- input$clicked_purchase_item$code
    req(code)
    item_name <- input$clicked_purchase_item$item_desc %||% input$clicked_purchase_item$label %||% code
    quote_df <- seg_purchase_applied() %>%
      filter(item_code == code, month == selected_month()) %>%
      group_by(restaurant, supplier) %>%
      summarise(unit_price = dplyr::last(unit_price[order(date)]), qty = sum(qty, na.rm = TRUE), .groups = "drop") %>%
      mutate(is_min = unit_price == min(unit_price, na.rm = TRUE), is_max = unit_price == max(unit_price, na.rm = TRUE))

    est <- if (identical(selected_rest(), "__ALL__")) {
      bind_rows(lapply(unique(data$restaurants$restaurant), function(r) {
        out <- estimate_future(data$consumption, data$inventory, r, code, as.integer(input$est_days %||% 4), 90, 0.30)
        if (!is.null(out)) mutate(out, Restaurant = r, .before = 1)
      }))
    } else {
      estimate_future(data$consumption, data$inventory, selected_rest(), code, 4, 90, 0.30)
    }

    showModal(modalDialog(
      title = paste0("Item detail — ", item_name, " (", code, ")"),
      size = "l",
      tabsetPanel(
        tabPanel("Quotation", DTOutput("purchase_quote_detail")),
        tabPanel("Estimate", DTOutput("purchase_est_detail"))
      ),
      footer = modalButton("Close"),
      easyClose = TRUE
    ))

    output$purchase_quote_detail <- renderDT({
      datatable(quote_df, rownames = FALSE, options = list(dom = "t", pageLength = 10)) %>%
        formatCurrency("unit_price", currency = "R$ ", digits = 2, mark = ".", dec.mark = ",") %>%
        formatStyle("unit_price", valueColumns = "is_min", backgroundColor = styleEqual(c(TRUE, FALSE), c("#dcfce7", NA))) %>%
        formatStyle("unit_price", valueColumns = "is_max", backgroundColor = styleEqual(c(TRUE, FALSE), c("#fee2e2", NA)))
    })

    output$purchase_est_detail <- renderDT({
      validate(need(!is.null(est) && nrow(est) > 0, "No estimate available"))
      datatable(est, rownames = FALSE, options = list(dom = "t", pageLength = 10))
    })
  })

  observeEvent(input$tbl_sales_rows_selected, {
    idx <- input$tbl_sales_rows_selected
    req(length(idx) == 1)
    seg <- current_tables()$sales$segment[idx]
    if (seg == "TOTAL") return()
    sales_modal_state$segment <- seg
    showModal(modalDialog(
      title = paste("Sales drilldown —", segment_label(seg)),
      size = "l",
      div(class = "click-note", "Click a group to open its item-level drilldown. Then click an item bar to compare its selling price across restaurants."),
      highchartOutput("hc_sales_modal", height = "600px"),
      footer = modalButton("Close"),
      easyClose = TRUE
    ))
  })

  output$hc_sales_modal <- renderHighchart({
    req(sales_modal_state$segment)
    make_sales_hc(sales_month(), sales_modal_state$segment, selected_rest(), selected_month())
  })

  observeEvent(input$clicked_sales_item, {
    code <- input$clicked_sales_item$code
    req(code)
    item_name <- input$clicked_sales_item$item_desc %||% input$clicked_sales_item$label %||% code
    cmp <- seg_sales_applied() %>%
      filter(item_code == code, month == selected_month()) %>%
      group_by(restaurant) %>%
      summarise(unit_price = median(unit_price, na.rm = TRUE), qty = sum(qty, na.rm = TRUE), .groups = "drop") %>%
      mutate(is_min = unit_price == min(unit_price, na.rm = TRUE), is_max = unit_price == max(unit_price, na.rm = TRUE))

    showModal(modalDialog(
      title = paste0("Selling price comparison — ", item_name, " (", code, ")"),
      size = "m",
      DTOutput("sales_price_detail"),
      footer = modalButton("Close"),
      easyClose = TRUE
    ))

    output$sales_price_detail <- renderDT({
      datatable(cmp, rownames = FALSE, options = list(dom = "t")) %>%
        formatCurrency("unit_price", currency = "R$ ", digits = 2, mark = ".", dec.mark = ",") %>%
        formatStyle("unit_price", valueColumns = "is_min", backgroundColor = styleEqual(c(TRUE, FALSE), c("#fee2e2", NA))) %>%
        formatStyle("unit_price", valueColumns = "is_max", backgroundColor = styleEqual(c(TRUE, FALSE), c("#dcfce7", NA)))
    })
  })

  comparator_month <- reactive({
    req(selected_month())
    if (input$cmp_mode == "Previous month") format(ymd(paste0(selected_month(), "-01")) %m-% months(1), "%Y-%m") else format(ymd(paste0(selected_month(), "-01")) %m-% years(1), "%Y-%m")
  })

  comparison_data <- reactive({
    sel_p <- seg_purchase_applied() %>% filter(month == selected_month())
    sel_s <- seg_sales_applied() %>% filter(month == selected_month())
    cmp_p <- seg_purchase_applied() %>% filter(month == comparator_month())
    cmp_s <- seg_sales_applied() %>% filter(month == comparator_month())
    if (!identical(selected_rest(), "__ALL__")) {
      sel_p <- sel_p %>% filter(restaurant == selected_rest())
      sel_s <- sel_s %>% filter(restaurant == selected_rest())
      cmp_p <- cmp_p %>% filter(restaurant == selected_rest())
      cmp_s <- cmp_s %>% filter(restaurant == selected_rest())
    }
    if (identical(selected_month(), format(demo_today, "%Y-%m"))) {
      sel_p <- sel_p %>% filter(date <= demo_today)
      sel_s <- sel_s %>% filter(date <= demo_today)
    }
    calc_projection_tables(list(purchases = sel_p, sales = sel_s), list(purchases = cmp_p, sales = cmp_s), current_month = identical(selected_month(), format(demo_today, "%Y-%m")))
  })

  output$cmp_text <- renderText({
    paste("Selected:", month_label(selected_month()), "| Comparator:", month_label(comparator_month()))
  })

  output$tbl_purchases_diff <- renderDT({
    df <- present_segment_table(comparison_data()$purchases)
    datatable(df, rownames = FALSE, options = list(dom = "t", scrollX = TRUE)) %>%
      formatCurrency(columns = grep("WEEK|TOTAL|ceiling|Projected", names(df), value = TRUE, ignore.case = TRUE), currency = "R$ ", digits = 2, mark = ".", dec.mark = ",")
  })

  output$tbl_sales_diff <- renderDT({
    df <- present_segment_table(comparison_data()$sales)
    datatable(df, rownames = FALSE, options = list(dom = "t", scrollX = TRUE)) %>%
      formatCurrency(columns = grep("WEEK|TOTAL|ceiling|Projected", names(df), value = TRUE, ignore.case = TRUE), currency = "R$ ", digits = 2, mark = ".", dec.mark = ",")
  })

  output$tbl_cmv_diff <- renderDT({
    df <- present_segment_table(comparison_data()$cmv)
    numeric_cols <- names(df)[names(df) != "segment" & !str_detect(names(df), "Projected|ceiling")]
    dt <- datatable(df, rownames = FALSE, options = list(dom = "t", scrollX = TRUE))
    if (length(numeric_cols)) dt <- dt %>% formatPercentage(columns = numeric_cols, digits = 1)
    money_cols <- grep("Projected|ceiling", names(df), value = TRUE)
    if (length(money_cols)) dt <- dt %>% formatCurrency(columns = money_cols, currency = "R$ ", digits = 2, mark = ".", dec.mark = ",")
    dt
  })

  observe({
    subs <- sort(unique(seg_purchase_applied()$subgroup))
    if (length(subs)) {
      updateSelectInput(session, "quote_subgroup", choices = subs, selected = subs[1])
      updateSelectInput(session, "est_subgroup", choices = subs, selected = subs[1])
    }
  })

  output$tbl_quote <- renderDT({
    req(input$quote_subgroup)
    df <- seg_purchase_applied() %>%
      filter(subgroup == input$quote_subgroup, month == selected_month()) %>%
      group_by(item_desc, supplier, restaurant) %>%
      summarise(unit_price = dplyr::last(unit_price[order(date)]), qty = sum(qty, na.rm = TRUE), .groups = "drop") %>%
      mutate(is_min = unit_price == min(unit_price, na.rm = TRUE), is_max = unit_price == max(unit_price, na.rm = TRUE))
    datatable(df, rownames = FALSE, options = list(pageLength = 20, scrollX = TRUE)) %>%
      formatCurrency("unit_price", currency = "R$ ", digits = 2, mark = ".", dec.mark = ",") %>%
      formatStyle("unit_price", valueColumns = "is_min", backgroundColor = styleEqual(c(TRUE, FALSE), c("#dcfce7", NA))) %>%
      formatStyle("unit_price", valueColumns = "is_max", backgroundColor = styleEqual(c(TRUE, FALSE), c("#fee2e2", NA)))
  })

  output$tbl_estimate_subgroup <- renderDT({
    req(input$est_subgroup)
    rests <- if (identical(selected_rest(), "__ALL__")) unique(data$restaurants$restaurant) else selected_rest()
    items <- data$consumption %>% filter(subgroup == input$est_subgroup) %>% distinct(item_code, item_desc)
    out <- bind_rows(lapply(rests, function(r) {
      bind_rows(lapply(items$item_code, function(code) {
        est <- estimate_future(data$consumption, data$inventory, r, code, n_days = input$est_days, window_days = as.integer(input$est_window), margin = as.numeric(input$est_margin))
        if (is.null(est)) return(NULL)
        mutate(est, Restaurant = r, .before = 1)
      }))
    }))
    datatable(out, rownames = FALSE, options = list(pageLength = 25, scrollX = TRUE))
  })

  output$tbl_segmentation <- renderDT({
    df <- if (input$seg_kind == "Purchases") active_seg_purchase() else active_seg_sales()
    df <- df %>% mutate(segment = segment_label(segment))
    datatable(df, editable = TRUE, selection = "single", rownames = FALSE, options = list(pageLength = 12, scrollX = TRUE))
  })

  observeEvent(input$tbl_segmentation_cell_edit, {
    info <- input$tbl_segmentation_cell_edit
    df <- if (input$seg_kind == "Purchases") active_seg_purchase() else active_seg_sales()
    df[info$row, info$col] <- DT::coerceValue(info$value, df[info$row, info$col])
    if (input$seg_kind == "Purchases") active_seg_purchase(df) else active_seg_sales(df)
  })

  observeEvent(input$seg_add, {
    if (input$seg_kind == "Purchases") {
      df <- active_seg_purchase()
      active_seg_purchase(bind_rows(df, tibble(restaurant_scope = "ALL", subgroup = "New subgroup", item_code = "PX00", item_desc = "New item", segment = "OUTRO", special_segment = "", group = "Other", unit = "unit")))
    } else {
      df <- active_seg_sales()
      active_seg_sales(bind_rows(df, tibble(group = "New group", subgroup = "New subgroup", item_code = "SX00", item_desc = "New item", segment = "OUTRO", unit = "unit", restaurant_scope = "ALL", special_segment = "")))
    }
  })

  observeEvent(input$seg_del, {
    idx <- input$tbl_segmentation_rows_selected
    req(length(idx) == 1)
    if (input$seg_kind == "Purchases") {
      df <- active_seg_purchase(); active_seg_purchase(df[-idx, , drop = FALSE])
    } else {
      df <- active_seg_sales(); active_seg_sales(df[-idx, , drop = FALSE])
    }
  })

  observeEvent(input$seg_reset, {
    active_seg_purchase(data$seg_purchase)
    active_seg_sales(data$seg_sales)
  })

  output$tbl_access <- renderDT({
    df <- data$access_log %>%
      group_by(user, role, restaurant) %>%
      summarise(last_access = max(access_time), access_count = n(), .groups = "drop") %>%
      arrange(desc(last_access))
    datatable(df, rownames = FALSE, options = list(pageLength = 12, scrollX = TRUE))
  })

  detail_source <- reactive({ if (input$detail_kind == "Purchases") seg_purchase_applied() else seg_sales_applied() })
  detail_dim_col <- reactive({ if (input$detail_kind == "Purchases") "subgroup" else "group" })
  detail_dim_label <- reactive({ if (input$detail_kind == "Purchases") "Subgroups" else "Groups" })

  output$detail_series_ui <- renderUI({
    df <- detail_source()
    nm <- sort(unique(df[[detail_dim_col()]]))
    selectizeInput("detail_series", detail_dim_label(), choices = nm, selected = nm, multiple = TRUE, options = list(plugins = list('remove_button')))
  })

  output$detail_item_ui <- renderUI({
    df <- detail_source()
    if (!is.null(input$detail_series) && length(input$detail_series)) df <- df %>% filter(.data[[detail_dim_col()]] %in% input$detail_series)
    nm <- sort(unique(df$item_desc))
    selectizeInput("detail_item", "Items", choices = c("All", nm), selected = "All", multiple = TRUE, options = list(plugins = list('remove_button')))
  })

  output$year_filter_ui <- renderUI({
    yrs <- sort(unique(year(detail_source()$date)))
    checkboxGroupInput("detail_years", "Years", choices = yrs, selected = yrs, inline = TRUE)
  })

  output$detail_plot <- renderHighchart({
    df <- detail_source()
    if (!identical(selected_rest(), "__ALL__")) df <- df %>% filter(restaurant == selected_rest())
    if (!is.null(input$detail_series) && length(input$detail_series)) df <- df %>% filter(.data[[detail_dim_col()]] %in% input$detail_series)
    if (!is.null(input$detail_item) && !identical(input$detail_item, "All") && !all(input$detail_item == "All")) df <- df %>% filter(item_desc %in% input$detail_item)
    if (!is.null(input$detail_years) && length(input$detail_years)) df <- df %>% filter(year(date) %in% as.integer(input$detail_years))

    series_col <- if (!is.null(input$detail_item) && !identical(input$detail_item, "All") && !all(input$detail_item == "All")) "item_desc" else detail_dim_col()
    make_detail_hc(df, input$time_level, input$view_mode, series_col) %>%
      hc_title(text = paste(input$detail_kind, "time series")) %>%
      hc_subtitle(text = paste("Showing", if (series_col == "item_desc") "selected items" else tolower(detail_dim_label()), "for", if (identical(selected_rest(), "__ALL__")) "all demo restaurants" else selected_rest())) %>%
      hc_tooltip(shared = TRUE, valueDecimals = 2, valuePrefix = "R$ ") %>%
      hc_plotOptions(series = list(marker = list(enabled = TRUE), lineWidth = 2))
  })

  observe({
    subs <- sort(unique(data$inventory$subgroup))
    updateSelectInput(session, "inv_subgroup", choices = c("All", subs), selected = "All")
  })

  inventory_filtered <- reactive({
    df <- data$inventory
    if (!identical(selected_rest(), "__ALL__")) df <- df %>% filter(restaurant == selected_rest())
    if (input$inv_subgroup != "All") df <- df %>% filter(subgroup == input$inv_subgroup)
    df
  })

  output$inv_plot <- renderHighchart({
    df <- inventory_filtered()
    metric_col <- switch(input$inv_metric, "Negative adjustments" = "adjust_neg_qty", "Positive adjustments" = "adjust_pos_qty", "Losses" = "loss_qty", "Negative stock" = "stock_qty")
    df <- df %>% mutate(metric = .data[[metric_col]])
    if (input$inv_metric == "Negative stock") df <- df %>% filter(metric < 0) %>% arrange(metric) else if (input$inv_metric == "Positive adjustments") df <- df %>% arrange(desc(metric)) else df <- df %>% arrange(metric)
    df <- head(df, 25)
    validate(need(nrow(df) > 0, "No inventory signals for this selection"))
    highchart() %>%
      hc_chart(type = "bar") %>%
      hc_xAxis(categories = df$item_desc, title = list(text = NULL)) %>%
      hc_add_series(name = input$inv_metric, data = df$metric) %>%
      hc_title(text = paste("Inventory study —", input$inv_metric)) %>%
      hc_tooltip(pointFormat = "Quantity: <b>{point.y}</b>")
  })

  output$tbl_inventory <- renderDT({
    df <- inventory_filtered() %>% mutate(Item = paste0(item_desc, " (", item_code, ")")) %>% select(restaurant, subgroup, Item, unit, adjust_neg_qty, adjust_pos_qty, loss_qty, stock_qty)
    datatable(df, rownames = FALSE, options = list(pageLength = 20, scrollX = TRUE))
  })
}

shinyApp(ui, server)
