library(shiny)
library(readxl)
library(httr)
library(jsonlite)
library(dplyr)
library(ggplot2)
library(plotly)
library(lubridate)

# Meeting dates and dissents
fomc <- read_xlsx("FOMC_Dissents_Data.xlsx", sheet = "Data", skip = 3) %>%
  filter(!is.na(Year), !is.na(`FOMC Meeting`)) %>%
  mutate(
    meeting_date = as.Date(`FOMC Meeting`),
    dissents     = suppressWarnings(as.integer(`Votes Against Action`))
  ) %>%
  filter(!is.na(meeting_date)) %>%
  arrange(desc(meeting_date)) %>%
  select(meeting_date, Chair, dissents)

meeting_choices <- setNames(
  as.character(fomc$meeting_date),
  paste0(format(fomc$meeting_date, "%Y-%m-%d"), "  -  ", fomc$Chair)
)

# Series definitions
treasury_series <- c(
  "3-Month" = "DGS3MO",
  "6-Month" = "DGS6MO",
  "1-Year"  = "DGS1",
  "2-Year"  = "DGS2",
  "5-Year"  = "DGS5",
  "10-Year" = "DGS10",
  "30-Year" = "DGS30"
)

series_colors <- c(
  "3-Month" = "#1b9e77", "6-Month" = "#d95f02", "1-Year" = "#7570b3",
  "2-Year"  = "#e7298a", "5-Year"  = "#66a61e", "10-Year" = "#e6ab02",
  "30-Year" = "#a6761d",
  "10Y-2Y spread"          = "#1f78b4",
  "Policy rate (midpoint)" = "#d62728"
)

fred_key    <- Sys.getenv("FRED_API_KEY")
.fred_cache <- new.env(parent = emptyenv())

fetch_fred <- function(series_id, start, end) {
  if (!nzchar(fred_key)) stop("FRED_API_KEY not set in .Renviron")

  key <- paste(series_id, start, end)
  if (exists(key, envir = .fred_cache, inherits = FALSE)) {
    return(get(key, envir = .fred_cache))
  }

  res <- NULL
  for (attempt in 1:3) {
    resp <- tryCatch(
      GET(
        "https://api.stlouisfed.org/fred/series/observations",
        query = list(
          series_id         = series_id,
          api_key           = fred_key,
          file_type         = "json",
          observation_start = format(start, "%Y-%m-%d"),
          observation_end   = format(end,   "%Y-%m-%d")
        ),
        timeout(20)
      ),
      error = function(e) NULL
    )

    if (!is.null(resp) && !http_error(resp)) {
      obs <- tryCatch(
        content(resp, as = "parsed", simplifyVector = TRUE)$observations,
        error = function(e) NULL
      )
      if (!is.null(obs) && length(obs) > 0) {
        res <- tibble(
          date   = as.Date(obs$date),
          value  = suppressWarnings(as.numeric(obs$value)),
          series = series_id
        ) %>% filter(!is.na(value))
        break
      }
    }
    Sys.sleep(0.4 * attempt)  # back off, then retry
  }

  if (!is.null(res)) assign(key, res, envir = .fred_cache)
  res
}

# fed funds target converted to one line
fetch_policy_rate <- function(start, end) {
  single <- fetch_fred("DFEDTAR",  start, end)
  upper  <- fetch_fred("DFEDTARU", start, end)
  lower  <- fetch_fred("DFEDTARL", start, end)

  mid <- NULL
  if (!is.null(upper) && !is.null(lower) && nrow(upper) > 0 && nrow(lower) > 0) {
    mid <- inner_join(
      upper %>% select(date, u = value),
      lower %>% select(date, l = value),
      by = "date"
    ) %>% transmute(date, value = (u + l) / 2, series = "DFEDTARMID")
  }

  pr <- bind_rows(single, mid)
  if (is.null(pr) || nrow(pr) == 0) return(NULL)
  pr %>% arrange(date) %>% distinct(date, .keep_all = TRUE)
}

# recessions
recession_bands <- function(start, end) {
  rec <- fetch_fred("USREC", start, end)
  if (is.null(rec) || nrow(rec) == 0) return(NULL)
  rec <- rec %>% arrange(date) %>% mutate(inrec = value == 1)
  if (!any(rec$inrec)) return(NULL)

  r      <- rle(rec$inrec)
  ends   <- cumsum(r$lengths)
  starts <- ends - r$lengths + 1
  bands  <- lapply(seq_along(r$values), function(i) {
    if (!r$values[i]) return(NULL)
    tibble(start = rec$date[starts[i]], end = rec$date[ends[i]])
  })
  bind_rows(bands)
}

reaction_bps <- function(date, value, meeting, days_n) {
  at   <- value[which.min(abs(as.numeric(date - meeting)))]
  cand <- which(date >= meeting)
  if (length(cand) == 0) return(NA_real_)
  target <- meeting + days_n
  k <- cand[which.min(abs(as.numeric(date[cand] - target)))]
  round((value[k] - at) * 100, 1)
}

# ui
ui <- fluidPage(
  titlePanel("FOMC Meeting Impact"),

  sidebarLayout(
    sidebarPanel(
      width = 3,

      selectInput(
        "meeting", "FOMC meeting:",
        choices  = meeting_choices,
        selected = meeting_choices[1]
      ),

      selectInput(
        "category", "Data category:",
        choices = c(
          "Treasury yields",
          "Policy rate",
          "Yield curve spread (10Y-2Y)"
        )
      ),

      conditionalPanel(
        "input.category == 'Treasury yields'",
        checkboxGroupInput(
          "series", "Treasury yields:",
          choices  = treasury_series,
          selected = c("DGS2", "DGS10")
        )
      ),

      tags$hr(),
      numericInput("months_before", "Months before meeting:",
                   value = 1, min = 0, max = 24, step = 1),
      numericInput("months_after", "Months after meeting:",
                   value = 6, min = 1, max = 36, step = 1),
      numericInput("reaction_days", "Reaction window (days after meeting):",
                   value = 2, min = 1, max = 90, step = 1),

      tags$hr(),
      checkboxInput("rebase",          "Show change since meeting", FALSE),
      checkboxInput("show_recessions", "Show recessions",                 FALSE),
      checkboxInput("show_meetings",   "Mark other meetings",                FALSE),

      tags$hr(),
      tags$small(
        style = "color: #666;",
        "Sources via FRED: U.S. Treasury constant-maturity rates, fed funds ",
        "target (range midpoint), and the NBER recession indicator."
      )
    ),

    mainPanel(
      width = 9,
      htmlOutput("headline"),
      tags$br(),
      plotlyOutput("yieldPlot", height = "560px"),
      tags$br(),
      tableOutput("summary")
    )
  )
)

# server
server <- function(input, output, session) {

  window_dates <- reactive({
    meeting <- as.Date(input$meeting)
    list(
      meeting = meeting,
      start   = meeting %m-% months(input$months_before),
      end     = meeting %m+% months(input$months_after)
    )
  })

  display_data <- reactive({
    req(input$meeting, input$category)
    w  <- window_dates()
    df <- NULL

    if (input$category == "Treasury yields") {
      req(input$series)
      df <- bind_rows(lapply(input$series, function(s) fetch_fred(s, w$start, w$end)))
      if (!is.null(df) && nrow(df) > 0) {
        label_map <- setNames(names(treasury_series), treasury_series)
        df$label  <- factor(label_map[df$series], levels = names(treasury_series))
      }

    } else if (input$category == "Policy rate") {
      df <- fetch_policy_rate(w$start, w$end)
      if (!is.null(df) && nrow(df) > 0) df$label <- factor("Policy rate (midpoint)")

    } else if (input$category == "Yield curve spread (10Y-2Y)") {
      s10 <- fetch_fred("DGS10", w$start, w$end)
      s2  <- fetch_fred("DGS2",  w$start, w$end)
      if (!is.null(s10) && !is.null(s2) && nrow(s10) > 0 && nrow(s2) > 0) {
        df <- inner_join(
          s10 %>% select(date, v10 = value),
          s2  %>% select(date, v2  = value),
          by = "date"
        ) %>%
          transmute(date, value = v10 - v2, series = "SPREAD",
                    label = factor("10Y-2Y spread"))
      }
    }

    if (is.null(df) || nrow(df) == 0) return(NULL)

    if (isTRUE(input$rebase)) {
      df <- df %>%
        group_by(label) %>%
        arrange(date) %>%
        mutate(value = value - value[which.min(abs(as.numeric(date - w$meeting)))]) %>%
        ungroup()
    }
    df
  })
  
# policy decision
  rate_decision <- reactive({
    w <- window_dates()
    s <- w$meeting %m-% months(2)
    e <- w$meeting %m+% months(1)

    pr <- fetch_policy_rate(s, e)
    if (is.null(pr) || nrow(pr) == 0) return(NULL)

    before <- pr %>% filter(date <  w$meeting) %>% arrange(desc(date)) %>% slice(1)
    after  <- pr %>% filter(date >= w$meeting) %>% arrange(date)       %>% slice(1)
    if (nrow(before) == 0 || nrow(after) == 0) return(NULL)

    level <- paste0(format(after$value, nsmall = 2), "%")
    upper <- fetch_fred("DFEDTARU", s, e)
    lower <- fetch_fred("DFEDTARL", s, e)
    if (!is.null(upper) && !is.null(lower)) {
      ua <- upper %>% filter(date >= w$meeting) %>% arrange(date) %>% slice(1)
      la <- lower %>% filter(date >= w$meeting) %>% arrange(date) %>% slice(1)
      if (nrow(ua) > 0 && nrow(la) > 0) {
        level <- paste0(la$value, "-", ua$value, "%")
      }
    }

    list(change = after$value - before$value, level = level)
  })

  output$headline <- renderUI({
    rd <- rate_decision()
    parts <- character(0)

    # Dissent count
    meeting <- as.Date(input$meeting)
    nd <- fomc$dissents[fomc$meeting_date == meeting]
    nd <- if (length(nd) > 0 && !is.na(nd[1])) nd[1] else NA_integer_
    if (!is.na(nd)) {
      parts <- c(parts, paste0(
        "<b></b> ", nd, " member", if (nd == 1) "" else "s",
        " voted against"
      ))
    }

    if (!is.null(rd)) {
      parts <- c(parts, paste0(
        "<b></b> ",
        sprintf("%+.0f bps", rd$change * 100),
        " (to ", rd$level, ")"
      ))
    }
    if (length(parts) == 0) return(NULL)
    HTML(paste(parts, collapse = "<br>"))
  })

  output$yieldPlot <- renderPlotly({
    df <- display_data()
    req(!is.null(df), nrow(df) > 0)
    w     <- window_dates()
    start <- min(df$date)
    end   <- max(df$date)

    ylab <- if (isTRUE(input$rebase)) {
      "Change since meeting (pp)"
    } else if (input$category == "Yield curve spread (10Y-2Y)") {
      "Spread (pp)"
    } else {
      "Rate (%)"
    }

    p <- ggplot(df, aes(x = date, y = value, color = label, group = label))

    if (isTRUE(input$show_recessions)) {
      rec <- recession_bands(start, end)
      if (!is.null(rec) && nrow(rec) > 0) {
        yr   <- range(df$value, na.rm = TRUE)
        pad  <- diff(yr) * 0.05
        rec  <- rec %>% mutate(ymin = yr[1] - pad, ymax = yr[2] + pad)
        p <- p + geom_rect(
          data = rec,
          aes(xmin = start, xmax = end, ymin = ymin, ymax = ymax),
          inherit.aes = FALSE, fill = "grey70", alpha = 0.25
        )
      }
    }

    # I adjusted the color as suggested by you
    if (isTRUE(input$show_meetings)) {
      others <- fomc$meeting_date[
        fomc$meeting_date >= start &
        fomc$meeting_date <= end &
        fomc$meeting_date != w$meeting
      ]
      if (length(others) > 0) {
        p <- p + geom_vline(xintercept = as.numeric(others),
                            color = "grey50", linewidth = 0.3)
      }
    }

    p <- p + geom_vline(xintercept = as.numeric(w$meeting),
                        linetype = "dashed", color = "grey40")

    p <- if (input$category == "Policy rate") {
      p + geom_step(linewidth = 0.8)
    } else {
      p + geom_line(linewidth = 0.8)
    }

    p <- p +
      scale_color_manual(values = series_colors, drop = TRUE) +
      labs(
        title = paste0(input$category, " - ",
                       format(w$meeting, "%B %d, %Y"), " FOMC meeting"),
        x = NULL, y = ylab, color = NULL
      ) +
      theme_minimal(base_size = 15) +
      theme(legend.position = "bottom")

    ggplotly(p) %>%
      layout(
        legend = list(orientation = "h"),
        xaxis  = list(rangeslider = list(visible = TRUE))
      )
  })

  output$summary <- renderTable({
    df <- display_data()
    req(!is.null(df), nrow(df) > 0)
    w  <- window_dates()
    rd <- input$reaction_days

    out <- df %>%
      arrange(date) %>%
      group_by(Series = as.character(label)) %>%
      summarise(
        `At meeting`   = value[which.min(abs(as.numeric(date - w$meeting)))],
        `End`          = last(value),
        `Min`          = min(value),
        `Max`          = max(value),
        `Change (bps)` = round(
          (last(value) - value[which.min(abs(as.numeric(date - w$meeting)))]) * 100, 1
        ),
        `Reaction (bps)` = reaction_bps(date, value, w$meeting, rd),
        .groups = "drop"
      )

    rname <- paste0("Reaction +", rd, "d (bps)")
    names(out)[names(out) == "Reaction (bps)"] <- rname

    # key
    out$Key <- vapply(out$Series, function(s) {
      col <- unname(series_colors[s])
      if (is.na(col)) col <- "#999999"
      sprintf(
        '<span style="display:inline-block;width:28px;height:12px;background:%s;border-radius:2px;"></span>',
        col
      )
    }, character(1))

    out[, c("Key", "Series", "At meeting", "End", "Min", "Max",
            "Change (bps)", rname)]
  },
  striped = TRUE, digits = 2,
  sanitize.text.function = function(x) x  # allow the HTML colour swatch
  )
}

shinyApp(ui, server)
