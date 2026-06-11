# ============================================================
# ai_jobs_module.R
# AI exposure and labor-market context module
#
# This Shiny module presents BLS Employment Projections data for
# occupations discussed in the Monthly Labor Review article
# "Incorporating AI impacts in BLS employment projections". It
# compares projected 2023-2033 occupational employment changes by
# the dominant AI mechanism described in the article and shows the
# aggregate U.S. unemployment rate as a macroeconomic baseline
# since the 2023 projection base year.
#
# The occupational projection view is separate from unemployment:
# BLS does not publish an AI-specific unemployment-rate forecast by
# occupation. The unemployment series is included as aggregate
# context for interpreting projection-period labor-market
# conditions.
# ============================================================

# ---- Shared color palette ----
AIJOBS_PAL <- c(
  "Substitution-leaning" = "#C0392B",  # AI tends to replace tasks -> downward pressure
  "Mixed"                = "#95A5A6",  # offsetting forces
  "Augmentation-leaning" = "#15808D"   # AI tends to complement -> demand often grows
)

# ------------------------------------------------------------
# BLS 2023-2033 employment projections for occupations discussed
# in the MLR AI article. emp_2023 and emp_2033 are measured in
# thousands; pct is the 2023-2033 percent change. The effect field
# records the article-derived dominant AI mechanism.
# ------------------------------------------------------------
ai_jobs_occupations <- function() {
  tibble::tribble(
    ~group,                       ~soc,      ~occupation,                                              ~emp_2023, ~emp_2033, ~pct,  ~effect,                 ~note,
    "Computer",                   "15-1242", "Database administrators",                                 80.5,     87.1,      8.2,  "Augmentation-leaning",  "AI can automate some tasks, but demand for data infrastructure is expected to dominate.",
    "Computer",                   "15-1243", "Database architects",                                     61.4,     68.0,     10.8,  "Augmentation-leaning",  "Greater AI adoption raises database complexity, supporting demand.",
    "Computer",                   "15-1252", "Software developers",                                   1692.1,   1995.7,     17.9,  "Augmentation-leaning",  "Highly exposed to GenAI, but AI also raises product demand and the need to build/maintain AI systems.",
    "Legal",                      "23-1011", "Lawyers",                                                859.0,    903.3,      5.2,  "Mixed",                 "Productivity gains, but human review, judgment and client-facing work remain necessary.",
    "Legal",                      "23-2011", "Paralegals and legal assistants",                        366.2,    370.5,      1.2,  "Substitution-leaning",  "Among legal jobs, expected to feel the strongest substitution from LLM document tools.",
    "Business & financial",       "13-1031", "Claims adjusters, examiners, and investigators",         345.2,    330.0,     -4.4,  "Substitution-leaning",  "AI + drones can auto-generate damage estimates, reducing headcount needs.",
    "Business & financial",       "13-1032", "Insurance appraisers, auto damage",                       10.5,      9.5,     -9.2,  "Substitution-leaning",  "Same damage-assessment software applies; small occupation, sharper projected decline.",
    "Business & financial",       "13-2031", "Budget analysts",                                         50.8,     52.7,      3.9,  "Mixed",                 "AI speeds review, but stakeholder communication tasks resist automation.",
    "Business & financial",       "13-2041", "Credit analysts",                                         73.7,     70.8,     -3.9,  "Substitution-leaning",  "Credit scoring is exactly the kind of data synthesis AI accelerates.",
    "Business & financial",       "13-2051", "Financial and investment analysts",                      347.4,    380.5,      9.5,  "Augmentation-leaning",  "Final investment decisions stay human; software mainly augments.",
    "Business & financial",       "13-2052", "Personal financial advisors",                            321.0,    375.9,     17.1,  "Augmentation-leaning",  "Robo-advisors compete, but an aging population keeps demand for human advice strong.",
    "Architecture & engineering", "17-2011", "Aerospace engineers",                                     68.9,     73.0,      6.0,  "Augmentation-leaning",  "GenAI aids design/maintenance; regulation and demand keep employment growing.",
    "Architecture & engineering", "17-2051", "Civil engineers",                                        341.8,    363.9,      6.5,  "Augmentation-leaning",  "AI assists design, but engineers must still review/approve under code requirements.",
    "Architecture & engineering", "17-2071", "Electrical engineers",                                   189.1,    206.3,      9.1,  "Augmentation-leaning",  "Grid modernization and EV demand outweigh efficiency gains.",
    "Architecture & engineering", "17-2072", "Electronics engineers, except computer",                  98.7,    107.6,      9.1,  "Augmentation-leaning",  "Strong demand for electronic systems offsets AI productivity effects.",
    "Architecture & engineering", "17-3021", "Aerospace eng. & operations technologists/technicians",   11.0,     11.9,      7.9,  "Augmentation-leaning",  "AI aids maintenance tasks; regulation sustains demand.",
    "Architecture & engineering", "17-3023", "Electrical/electronic eng. technologists/technicians",    99.6,    102.6,      3.0,  "Augmentation-leaning",  "Modest growth; demand-driven rather than AI-displaced.",
    "Most AI-affected (declines)","31-9094", "Medical transcriptionists",                              NA_real_, NA_real_, -4.7,  "Substitution-leaning",  "Cited in the conclusion as one of the occupations most directly replaceable by current GenAI.",
    "Most AI-affected (declines)","43-4051", "Customer service representatives",                        NA_real_, NA_real_, -5.0,  "Substitution-leaning",  "Cited in the conclusion as a core occupation whose tasks GenAI can most readily perform."
  ) %>%
    dplyr::mutate(effect = factor(effect, levels = names(AIJOBS_PAL)))
}

# All-occupation benchmark from the article (2023-33 total = +4.0%)
AIJOBS_ALL_OCC_PCT <- 4.0

# ------------------------------------------------------------
# Optional quantitative exposure input.
# If data/ai_exposure_index.csv contains columns soc and exposure,
# the module adds an exposure-by-projected-change scatter plot.
# ------------------------------------------------------------
ai_jobs_exposure_index <- function(path = file.path("data", "ai_exposure_index.csv")) {
  tryCatch({
    if (!file.exists(path)) return(NULL)
    idx <- utils::read.csv(path, stringsAsFactors = FALSE)
    if (!all(c("soc", "exposure") %in% names(idx))) return(NULL)
    tibble::as_tibble(idx)
  }, error = function(e) NULL)
}

# ------------------------------------------------------------
# Actual unemployment rate from the BLS Public Data API.
# If BLS_API_KEY is configured and httr is available, the function
# uses the v2 API request. Otherwise it uses the keyless v1 request.
# Returns tibble(date, value) or NULL.
# ------------------------------------------------------------
ai_jobs_fetch_unrate <- function(series_id = "LNS14000000") {
  parse_bls <- function(parsed) {
    if (is.null(parsed$Results)) return(NULL)
    series_list <- parsed$Results$series
    if (length(series_list) == 0) return(NULL)
    dat <- series_list[[1]]$data
    if (length(dat) == 0) return(NULL)
    rows <- lapply(dat, function(d) {
      per <- d$period
      if (is.null(per) || !grepl("^M(0[1-9]|1[0-2])$", per)) return(NULL)  # skip M13 annual avg
      mo <- as.integer(sub("M", "", per))
      data.frame(
        date  = as.Date(sprintf("%s-%02d-01", d$year, mo)),
        value = suppressWarnings(as.numeric(d$value)),
        stringsAsFactors = FALSE
      )
    })
    rows <- rows[!vapply(rows, is.null, logical(1))]
    if (length(rows) == 0) return(NULL)
    out <- do.call(rbind, rows)
    out <- out[!is.na(out$value), , drop = FALSE]
    if (nrow(out) == 0) return(NULL)
    out <- out[order(out$date), , drop = FALSE]
    tibble::as_tibble(out)
  }
  
  tryCatch({
    key       <- Sys.getenv("BLS_API_KEY", unset = "")
    have_httr <- requireNamespace("httr", quietly = TRUE)
    this_year <- as.integer(format(Sys.Date(), "%Y"))
    
    if (nzchar(key) && have_httr) {
      body <- list(
        seriesid        = list(series_id),
        startyear       = as.character(this_year - 5),
        endyear         = as.character(this_year),
        registrationkey = key
      )
      resp <- httr::POST(
        "https://api.bls.gov/publicAPI/v2/timeseries/data/",
        body = body, encode = "json", httr::timeout(20)
      )
      txt <- httr::content(resp, as = "text", encoding = "UTF-8")
    } else {
      url_v1 <- paste0("https://api.bls.gov/publicAPI/v1/timeseries/data/", series_id)
      con <- url(url_v1)
      on.exit(try(close(con), silent = TRUE), add = TRUE)
      txt <- paste(readLines(con, warn = FALSE), collapse = "")
    }
    
    parsed <- jsonlite::fromJSON(txt, simplifyVector = FALSE)
    parse_bls(parsed)
  }, error = function(e) NULL)
}

# ------------------------------------------------------------
# UI
# ------------------------------------------------------------
ai_jobs_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::div(
      class = "tab-header-box",
      shiny::h4("AI exposure vs. labor-market reality")
    ),
    shiny::div(
      class = "info-box",
      shiny::HTML(paste0(
        "<strong>What this tab shows (and what it does not).</strong> ",
        "BLS does <em>not</em> forecast an unemployment rate per job, and its 10-year ",
        "projections assume the economy is at <strong>full employment</strong> ",
        "(unemployment equal to its non-inflationary 'natural' rate) by 2033. ",
        "So this tab does not invent an 'AI unemployment rate.' Instead it shows ",
        "<strong>where BLS expects AI/automation to reduce vs. support occupational employment</strong>, ",
        "and the <strong>actual</strong> unemployment rate over time."
      ))
    ),
    shiny::div(
      class = "help-box",
      shiny::HTML(paste0(
        "<strong>The key idea: 'AI exposure' is not the same as 'job loss.'</strong> ",
        "A job can be highly exposed to AI and still grow, if AI mostly <em>augments</em> ",
        "workers (raising productivity and demand) rather than <em>substituting</em> for them. ",
        "Colors below show the dominant mechanism BLS describes for each occupation."
      ))
    ),
    
    shiny::fluidRow(
      shiny::column(
        width = 5,
        shiny::selectInput(
          ns("group_filter"), "Occupational group:",
          choices = c("All groups" = "all"), selected = "all"
        )
      ),
      shiny::column(
        width = 7,
        shiny::div(
          style = "margin-top: 26px; font-size: 13px; color: #555;",
          shiny::textOutput(ns("exposure_status"))
        )
      )
    ),
    
    shiny::h4("Projected 2023-33 employment change, by occupation"),
    shiny::plotOutput(ns("effect_plot"), height = "440px"),
    shiny::br(),
    
    # Quantitative scatter appears only if an exposure index is supplied
    shiny::uiOutput(ns("scatter_block")),
    
    shiny::h4("Occupation detail"),
    DT::DTOutput(ns("occ_table")),
    shiny::br(),
    
    shiny::h4("Macro baseline: actual U.S. unemployment since the 2023 projection base year"),
    shiny::div(
      class = "help-box",
      shiny::HTML(paste0(
        "The occupation bars use <strong>2023</strong> as the employment-projection base year. ",
        "This line chart does <strong>not</strong> estimate AI-driven unemployment. It shows whether the ",
        "aggregate labor market has tightened or weakened since that base period, so the occupation-level ",
        "projection can be read against the realized macro backdrop."
      ))
    ),
    shiny::uiOutput(ns("unrate_source_note")),
    plotly::plotlyOutput(ns("unrate_plot"), height = "280px"),
    shiny::br(),
    shiny::div(
      class = "help-box",
      shiny::HTML(paste0(
        "<strong>How to read the two pieces together.</strong> The bar chart is about ",
        "<em>which jobs</em> AI is expected to push down or support from the 2023 base year to 2033 ",
        "(a micro, occupation-level projection). The unemployment line is the <em>economy-wide</em> ",
        "macro baseline since that base year. The connection is interpretive, not causal: BLS projections ",
        "assume a full-employment economy over the projection horizon, while this line shows the actual ",
        "aggregate labor-market path observed after the projection base period."
      ))
    )
  )
}

# ------------------------------------------------------------
# Server
#   unrate_fallback: optional tibble(date, value) from the app's
#   cached UNRATE series.
# ------------------------------------------------------------
ai_jobs_server <- function(id, unrate_fallback = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    
    occ <- tryCatch(ai_jobs_occupations(), error = function(e) NULL)
    idx <- tryCatch(ai_jobs_exposure_index(), error = function(e) NULL)
    
    # Populate the group filter from the data, once.
    shiny::observe({
      if (is.null(occ)) return(NULL)
      groups <- unique(occ$group)
      shiny::updateSelectInput(
        session, "group_filter",
        choices = c("All groups" = "all", stats::setNames(groups, groups))
      )
    })
    
    filtered <- shiny::reactive({
      if (is.null(occ)) return(NULL)
      g <- input$group_filter %||% "all"
      if (is.null(g) || g == "all") return(occ)
      dplyr::filter(occ, group == g)
    })
    
    output$exposure_status <- shiny::renderText({
      if (is.null(idx)) {
        "Exposure view: qualitative (article-derived). Add data/ai_exposure_index.csv to enable the quantitative scatter."
      } else {
        "Exposure view: quantitative index loaded (scatter enabled below)."
      }
    })
    
    # ---- Main chart: ranked projected % change, colored by AI effect ----
    output$effect_plot <- shiny::renderPlot({
      df <- filtered()
      if (is.null(df) || nrow(df) == 0) {
        graphics::plot.new(); graphics::text(0.5, 0.5, "Occupation data unavailable.")
        return(invisible(NULL))
      }
      tryCatch({
        df <- dplyr::mutate(df, occupation = stats::reorder(occupation, pct))
        print(
          ggplot2::ggplot(df, ggplot2::aes(x = occupation, y = pct, fill = effect)) +
            ggplot2::geom_col(width = 0.72) +
            ggplot2::geom_hline(
              yintercept = AIJOBS_ALL_OCC_PCT, linetype = "dashed", color = "#444444"
            ) +
            ggplot2::annotate(
              "text", x = 1, y = AIJOBS_ALL_OCC_PCT,
              label = "  all-occupation avg +4.0%", hjust = 0, vjust = -0.4,
              size = 3.4, color = "#444444"
            ) +
            ggplot2::coord_flip() +
            ggplot2::scale_fill_manual(values = AIJOBS_PAL, drop = FALSE, name = "Dominant AI mechanism") +
            ggplot2::labs(
              title = "Where BLS projects AI/automation to push employment down vs. up",
              subtitle = "Bars below the dashed line grow slower than the economy; bars left of zero are projected to shrink.",
              x = NULL, y = "Projected employment change, 2023-33 (%)"
            ) +
            ggplot2::theme_minimal(base_size = 13) +
            ggplot2::theme(legend.position = "top")
        )
      }, error = function(e) {
        graphics::plot.new(); graphics::text(0.5, 0.5, "Could not render the chart.")
      })
    })
    
    # ---- Optional quantitative scatter (exposure vs. projected change) ----
    output$scatter_block <- shiny::renderUI({
      if (is.null(idx)) return(NULL)
      ns <- session$ns
      shiny::tagList(
        shiny::h4("Exposure vs. projected change (quantitative)"),
        shiny::div(
          class = "help-box",
          shiny::HTML(paste0(
            "This places each occupation by how <strong>exposed</strong> it is to AI (horizontal axis) ",
            "against its <strong>projected employment change</strong> (vertical axis) &mdash; the two are ",
            "deliberately separated, because exposure alone does not tell you the direction. ",
            "<strong>Top-right</strong> = exposed <em>and</em> growing (augmentation dominates); ",
            "<strong>bottom-right</strong> = exposed <em>and</em> shrinking (substitution dominates). ",
            "Exposure scores come from the index file you supply (e.g., AIOE); see the project documentation."
          ))
        ),
        shiny::plotOutput(ns("scatter_plot"), height = "420px"),
        shiny::br()
      )
    })
    
    output$scatter_plot <- shiny::renderPlot({
      df <- filtered()
      if (is.null(df) || is.null(idx)) return(invisible(NULL))
      tryCatch({
        d <- dplyr::inner_join(df, idx, by = "soc")
        d <- d[!is.na(d$exposure) & !is.na(d$pct), , drop = FALSE]
        if (nrow(d) == 0) {
          graphics::plot.new()
          graphics::text(0.5, 0.5, "No SOC matches between the article data and your exposure file.")
          return(invisible(NULL))
        }
        # Reference lines split the plane into the four interpretive quadrants.
        x_split <- stats::median(d$exposure, na.rm = TRUE)   # relative: more- vs less-exposed
        x_hi <- max(d$exposure, na.rm = TRUE)
        y_hi <- max(d$pct, na.rm = TRUE)
        y_lo <- min(d$pct, na.rm = TRUE)
        print(
          ggplot2::ggplot(d, ggplot2::aes(x = exposure, y = pct, color = effect)) +
            # faint shading: exposed-and-growing (teal) vs exposed-and-shrinking (red)
            ggplot2::annotate("rect", xmin = x_split, xmax = Inf,
                              ymin = AIJOBS_ALL_OCC_PCT, ymax = Inf,
                              fill = "#15808D", alpha = 0.05) +
            ggplot2::annotate("rect", xmin = x_split, xmax = Inf,
                              ymin = -Inf, ymax = AIJOBS_ALL_OCC_PCT,
                              fill = "#C0392B", alpha = 0.05) +
            ggplot2::geom_vline(xintercept = x_split, linetype = "dotted", color = "#777777") +
            ggplot2::geom_hline(yintercept = 0, color = "#BBBBBB") +
            ggplot2::geom_hline(yintercept = AIJOBS_ALL_OCC_PCT,
                                linetype = "dashed", color = "#444444") +
            ggplot2::geom_point(size = 3.2) +
            ggplot2::geom_text(
              ggplot2::aes(label = occupation), size = 3, vjust = -0.9, show.legend = FALSE
            ) +
            ggplot2::annotate("text", x = x_hi, y = y_hi, hjust = 1, vjust = 1,
                              label = "exposed & growing\n(augmentation-dominant)",
                              size = 3.2, color = "#15808D", fontface = "italic") +
            ggplot2::annotate("text", x = x_hi, y = y_lo, hjust = 1, vjust = 0,
                              label = "exposed & shrinking\n(substitution-dominant)",
                              size = 3.2, color = "#C0392B", fontface = "italic") +
            ggplot2::scale_color_manual(values = AIJOBS_PAL, drop = FALSE,
                                        name = "Dominant AI mechanism") +
            ggplot2::labs(
              title = "AI exposure vs. projected employment change",
              subtitle = paste0(
                "Right of the dotted line = more exposed than the median job shown. ",
                "Above the dashed line = grows faster than the economy (+4.0%)."
              ),
              x = "AI exposure score (higher = more of the job's tasks are AI-exposed)",
              y = "Projected employment change, 2023-33 (%)"
            ) +
            ggplot2::theme_minimal(base_size = 13) +
            ggplot2::theme(legend.position = "top")
        )
      }, error = function(e) {
        graphics::plot.new(); graphics::text(0.5, 0.5, "Could not render the scatter.")
      })
    })
    
    # ---- Occupation detail table ----
    output$occ_table <- DT::renderDT({
      df <- filtered()
      if (is.null(df) || nrow(df) == 0) {
        return(DT::datatable(
          tibble::tibble(Message = "Occupation data unavailable."),
          options = list(dom = "t"), rownames = FALSE
        ))
      }
      out <- df %>%
        dplyr::transmute(
          Group = group,
          SOC = soc,
          Occupation = occupation,
          `Emp 2023 (000s)` = emp_2023,
          `Emp 2033 (000s)` = emp_2033,
          `Change 2023-33 (%)` = round(pct, 1),
          `Dominant AI mechanism` = as.character(effect),
          `Why (per BLS article)` = note
        )
      DT::datatable(out, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE))
    })
    
    # ---- Actual unemployment rate ----
    unrate_data <- shiny::reactive({
      live <- ai_jobs_fetch_unrate()
      if (!is.null(live) && nrow(live) > 0) {
        return(list(df = live, src = "Live BLS Public Data API (series LNS14000000)."))
      }
      if (!is.null(unrate_fallback) && nrow(unrate_fallback) > 0) {
        return(list(
          df = dplyr::arrange(unrate_fallback, date),
          src = "Live BLS API unavailable - showing this app's cached UNRATE series instead."
        ))
      }
      list(df = NULL, src = "Unemployment data are currently unavailable (live API and local fallback both failed).")
    })
    
    output$unrate_source_note <- shiny::renderUI({
      info <- unrate_data()
      shiny::div(class = "help-box", shiny::HTML(paste0("<em>Source: ", info$src, "</em>")))
    })
    
    output$unrate_plot <- plotly::renderPlotly({
      info <- unrate_data()
      df <- info$df
      if (is.null(df) || nrow(df) == 0) {
        return(plotly::plot_ly() %>%
                 plotly::layout(
                   title = "Unemployment data unavailable right now.",
                   xaxis = list(visible = FALSE),
                   yaxis = list(visible = FALSE),
                   hoverlabel = list(bgcolor = "white", font = list(color = "#1f2933"), align = "left")
                 ))
      }
      
      tryCatch({
        df <- dplyr::arrange(df, date) %>%
          dplyr::mutate(
            hover_text = paste0(
              "Date: ", format(date, "%Y-%m-%d"),
              "<br>Unemployment rate: ", formatC(value, format = "f", digits = 1), "%"
            )
          )
        
        latest_row <- df[nrow(df), , drop = FALSE]
        base_date <- as.Date("2023-01-01")
        base_note <- df %>%
          dplyr::filter(date >= base_date) %>%
          dplyr::slice_head(n = 1)
        
        # Build this chart directly with plotly rather than relying on ggplotly.
        # This keeps both requirements at the same time:
        #   1) every point has a hover tooltip;
        #   2) the unemployment observations remain connected by a visible line.
        y_range <- range(df$value, na.rm = TRUE)
        y_pad <- max(0.25, diff(y_range) * 0.08)
        y_min <- y_range[1] - y_pad
        y_max <- y_range[2] + y_pad
        
        latest_label <- paste0(formatC(latest_row$value[1], format = "f", digits = 1), "%")
        
        plt <- plotly::plot_ly(
          data = df,
          x = ~date,
          y = ~value,
          type = "scatter",
          mode = "lines+markers",
          line = list(color = "#0F6E78", width = 2),
          marker = list(color = "#0F6E78", size = 6),
          text = ~hover_text,
          hoverinfo = "text",
          name = "Actual unemployment rate"
        ) %>%
          plotly::add_segments(
            x = base_date, xend = base_date,
            y = y_min, yend = y_max,
            line = list(color = "#777777", width = 1, dash = "dash"),
            hoverinfo = "skip",
            showlegend = FALSE
          ) %>%
          plotly::add_markers(
            data = latest_row,
            x = ~date, y = ~value,
            marker = list(color = "#0F6E78", size = 9),
            text = ~hover_text,
            hoverinfo = "text",
            name = "Latest value",
            showlegend = FALSE
          )
        
        if (nrow(base_note) > 0) {
          plt <- plt %>%
            plotly::add_markers(
              data = base_note,
              x = ~date, y = ~value,
              marker = list(color = "#444444", size = 8),
              text = ~hover_text,
              hoverinfo = "text",
              name = "2023 projection base",
              showlegend = FALSE
            )
        }
        
        plt %>%
          plotly::layout(
            title = list(
              text = paste0(
                "Actual unemployment since the 2023 projection base year",
                "<br><sup>The occupation projections start from 2023; this connected line shows the realized aggregate labor-market backdrop since then.</sup>"
              ),
              x = 0
            ),
            xaxis = list(title = "", showgrid = TRUE, zeroline = FALSE),
            yaxis = list(title = "Unemployment rate (%)", range = c(y_min, y_max), showgrid = TRUE, zeroline = FALSE),
            shapes = list(
              list(
                type = "line", x0 = base_date, x1 = base_date,
                y0 = y_min, y1 = y_max,
                line = list(color = "#777777", width = 1, dash = "dash")
              )
            ),
            annotations = list(
              list(
                x = base_date, y = y_max,
                text = "2023 projection base",
                textangle = -90,
                showarrow = FALSE,
                xanchor = "left",
                yanchor = "top",
                font = list(size = 10, color = "#555555")
              ),
              list(
                x = latest_row$date[1], y = latest_row$value[1],
                text = latest_label,
                showarrow = FALSE,
                xanchor = "left",
                yanchor = "bottom",
                font = list(size = 11, color = "#0F6E78")
              )
            ),
            margin = list(r = 55, t = 65),
            showlegend = FALSE,
            hovermode = "closest",
            hoverlabel = list(bgcolor = "white", font = list(color = "#1f2933"), align = "left")
          )
      }, error = function(e) {
        plotly::plot_ly() %>%
          plotly::layout(
            title = "Could not render the unemployment chart.",
            xaxis = list(visible = FALSE),
            yaxis = list(visible = FALSE),
            hoverlabel = list(bgcolor = "white", font = list(color = "#1f2933"), align = "left")
          )
      })
    })
  })
}