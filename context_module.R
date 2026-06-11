# ============================================================
# context_module.R
# Revisions in Context module
#
# This Shiny module links episode-level revision summaries,
# cross-indicator revision patterns, and an illustrative Taylor-rule
# comparison. It uses context_*.rds caches and the observation-level
# revision cache supplied by app.R. A shared episode selector drives
# the Overview, Across Indicators, and Policy Lens views.
# ============================================================

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x

# ---- Color palette ----
CTX_FIRST     <- "#C77400"   # first release (real-time)
CTX_REVISED   <- "#0F6E78"   # latest revised
CTX_ACTUAL    <- "#444444"   # actual policy rate
CTX_BAND      <- "#E8C9A0"   # revision band
CTX_RECESSION <- "#9aa0a6"   # NBER recession shading

# Diverging scale for episode revision summaries
CTX_BRKS <- c(-3, -1.5, -0.5, 0.5, 1.5, 3)
CTX_CLRS <- c("#C0392B", "#E08E83", "#F2C9C2", "#FFFFFF",
              "#C9DCE0", "#7FB0B8", "#0F6E78")

# Episode definitions
CTX_EPISODES <- list(
  great_recession = list(label = "Great Recession (2008-2010)",
                         start = as.Date("2008-01-01"), end = as.Date("2010-12-31")),
  pandemic        = list(label = "Pandemic Shock (2020-2021)",
                         start = as.Date("2020-01-01"), end = as.Date("2021-12-31")),
  inflation_surge = list(label = "Inflation Surge (2021-2023)",
                         start = as.Date("2021-01-01"), end = as.Date("2023-12-31"))
)
CTX_EPISODE_CHOICES <- setNames(names(CTX_EPISODES),
                                vapply(CTX_EPISODES, function(e) e$label, character(1)))

# ---- Helpers ----
ctx_msg_plot <- function(msg) {
  ggplot2::ggplot() +
    ggplot2::annotate("text", x = 0, y = 0, label = msg, size = 4.4, color = "#666666") +
    ggplot2::theme_void()
}

# Recession intervals overlapping a date window
ctx_recession_rects <- function(recessions, a, b) {
  if (is.null(recessions) || nrow(recessions) == 0) return(NULL)
  out <- recessions[recessions$end >= a & recessions$start <= b, , drop = FALSE]
  if (nrow(out) == 0) return(NULL)
  out$start <- pmax(out$start, a)
  out$end   <- pmin(out$end,   b)
  out
}

ctx_add_recessions <- function(p, recessions, a, b) {
  rr <- ctx_recession_rects(recessions, a, b)
  if (is.null(rr)) return(p)
  p + ggplot2::geom_rect(
    data = rr, inherit.aes = FALSE,
    ggplot2::aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf),
    fill = CTX_RECESSION, alpha = 0.18
  )
}

# ============================================================
# UI
# ============================================================
context_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    div(class = "tab-header-box",
        h4("Revisions in Context: from data revision to macro and policy interpretation")),
    div(class = "info-box",
        HTML(paste0(
          "This tab addresses the dashboard's main policy question: <strong>do revised data change the macroeconomic story enough to matter for interpretation or policy?</strong> ",
          "<strong>Overview</strong> shows which indicators moved most within a crisis episode. ",
          "<strong>Across indicators</strong> shows whether those revisions point in the same macro direction. ",
          "<strong>Policy lens</strong> compares a simple Taylor-rule prescription on first-release data with the same rule on revised data, ",
          "so the user can distinguish between <em>what was known at the time</em> and <em>what was learned later</em>."
        ))),
    div(class = "help-box",
        HTML(paste0(
          "<strong>How to read this tab:</strong> start with one crisis episode, identify which indicators were revised most, ",
          "then ask whether those revisions collectively make inflation, slack, or output look stronger or weaker than they first appeared. ",
          "The final panel turns that information problem into a stylized policy comparison."
        ))),
    shiny::selectInput(
      ns("episode"), "Crisis episode (drives all three views):",
      choices = CTX_EPISODE_CHOICES, selected = "inflation_surge", width = "420px"
    ),
    shiny::tabsetPanel(
      id = ns("ctx_tabs"),

      # ---------------- D ----------------
      shiny::tabPanel(
        "Overview \u2014 which indicators moved",
        shiny::uiOutput(ns("d_bans")),
        div(class = "help-box",
            HTML(paste0(
              "Each cell is the <em>average revision</em> for that indicator during the episode, in ",
              "comparable <strong>percentage points</strong> (revision to year-over-year growth for GDP / PCE / ",
              "industrial production; revision to the rate itself for unemployment and the funds rate). ",
              "<span style='color:#0F6E78'>Teal = revised up</span>, ",
              "<span style='color:#C0392B'>red = revised down</span>. Click a row to highlight that indicator in the next tab."))),
        DT::DTOutput(ns("d_table")),
        shiny::uiOutput(ns("d_takeaway"))
      ),

      # ---------------- C ----------------
      shiny::tabPanel(
        "Across indicators \u2014 did they move together",
        shiny::plotOutput(ns("c_smallmult"), height = "430px"),
        br(),
        h4("Revision direction and size, by indicator (comparable units)"),
        shiny::plotOutput(ns("c_arrows"), height = "300px"),
        shiny::uiOutput(ns("c_takeaway"))
      ),

      # ---------------- A ----------------
      shiny::tabPanel(
        "Policy lens \u2014 Taylor rule",
        shiny::uiOutput(ns("a_kpis")),
        div(class = "help-box",
            HTML(paste0(
              "A simple unemployment-gap Taylor rule, computed on <strong>first-release</strong> data ",
              "(<span style='color:#C77400'>orange</span>) and on <strong>latest revised</strong> data ",
              "(<span style='color:#0F6E78'>teal</span>). The shaded band shows how much the rule's prescribed ",
              "rate changes <em>purely because the data were revised</em>; the dashed line is the actual federal funds rate. ",
              "The policy point is not that this rule is definitive, but that retrospective policy evaluation should distinguish ",
              "between revised history and the real-time information set available when decisions were made."))),
        shiny::plotOutput(ns("a_band"), height = "420px"),
        br(),
        shiny::uiOutput(ns("a_assumptions"))
      )
    )
  )
}

# ============================================================
# Server
# ============================================================
context_server <- function(id,
                           episode_summary = NULL,
                           taylor          = NULL,
                           recessions      = NULL,
                           ctx_meta        = NULL,
                           revision_obs    = NULL) {
  shiny::moduleServer(id, function(input, output, session) {

    has_es     <- !is.null(episode_summary) && nrow(episode_summary) > 0
    has_taylor <- !is.null(taylor) && nrow(taylor) > 0
    has_obs    <- !is.null(revision_obs) && nrow(revision_obs) > 0

    sel <- shiny::reactive({
      eid <- input$episode %||% "inflation_surge"
      e <- CTX_EPISODES[[eid]] %||% CTX_EPISODES[["inflation_surge"]]
      list(id = eid, label = e$label, start = e$start, end = e$end)
    })

    # focused indicator from clicking a row in the D table (for C highlight)
    focus_series <- shiny::reactiveVal(NULL)

    # ---------- D: wide highlight matrix ----------
    d_wide <- shiny::reactive({
      if (!has_es) return(NULL)
      es <- episode_summary %>% dplyr::filter(!is.na(series))
      if (nrow(es) == 0) return(NULL)
      inds <- es %>% dplyr::distinct(series, label, metric_type)
      eps <- c("great_recession", "pandemic", "inflation_surge")
      ep_short <- c(great_recession = "Great Recession",
                    pandemic = "Pandemic", inflation_surge = "Inflation Surge")
      out <- inds
      for (e in eps) {
        sub <- es %>% dplyr::filter(episode_id == e) %>% dplyr::select(series, val = mean_signed_rev)
        out[[ep_short[[e]]]] <- round(sub$val[match(out$series, sub$series)], 2)
      }
      out
    })

    output$d_table <- DT::renderDT({
      tryCatch({
        w <- d_wide()
        shiny::validate(shiny::need(!is.null(w), "Episode summary cache not available."))
        ep_cols <- c("Great Recession", "Pandemic", "Inflation Surge")
        disp <- w %>% dplyr::select(Indicator = label,
                                    `Revision measure` = metric_type,
                                    dplyr::all_of(ep_cols))
        dt <- DT::datatable(
          disp, rownames = FALSE, selection = "single",
          options = list(dom = "t", ordering = FALSE, pageLength = 25)
        )
        DT::formatStyle(dt, columns = ep_cols,
                        backgroundColor = DT::styleInterval(CTX_BRKS, CTX_CLRS),
                        textAlign = "center")
      }, error = function(e) DT::datatable(data.frame(Note = paste("Overview unavailable:", conditionMessage(e)))))
    })

    shiny::observeEvent(input$d_table_rows_selected, {
      tryCatch({
        w <- d_wide(); i <- input$d_table_rows_selected
        if (!is.null(w) && length(i) == 1) focus_series(w$series[i])
      }, error = function(e) NULL)
    })

    output$d_bans <- shiny::renderUI({
      tryCatch({
        if (!has_es) return(div(class = "info-box", "Episode summary cache not available."))
        s <- sel()
        es <- episode_summary %>%
          dplyr::filter(episode_id == s$id, !is.na(series), n_obs > 0)
        if (nrow(es) == 0) return(div(class = "info-box", "No revision data for this episode."))
        biggest <- es %>% dplyr::arrange(dplyr::desc(mean_abs_rev)) %>% dplyr::slice(1)
        n_down <- sum(es$mean_signed_rev < 0, na.rm = TRUE)
        card <- function(big, small) {
          div(style = paste0("display:inline-block;min-width:210px;margin:6px 10px 6px 0;padding:12px 16px;",
                             "border:1px solid #e2e2e2;border-radius:10px;vertical-align:top;"),
              div(style = "font-size:22px;font-weight:700;color:#0F6E78;", big),
              div(style = "font-size:13px;color:#555;", small))
        }
        shiny::tagList(
          card(biggest$label[1], "largest average revision this episode"),
          card(sprintf("%+.2f pp", biggest$mean_signed_rev[1]),
               paste0("its mean revision (", biggest$metric_type[1], ")")),
          card(sprintf("%d of %d", n_down, nrow(es)), "indicators revised downward")
        )
      }, error = function(e) div(class = "info-box", paste("Summary unavailable:", conditionMessage(e))))
    })

    output$d_takeaway <- shiny::renderUI({
      tryCatch({
        s <- sel()
        div(class = "help-box",
            HTML(paste0("Reading: a cell far from zero means that indicator's early estimate was later ",
                        "corrected by a lot during <strong>", s$label, "</strong>. ",
                        "Revisions tend to be largest when the economy is turning, which is exactly when ",
                        "policy and market decisions are made with the least complete information.")))
      }, error = function(e) NULL)
    })

    # ---------- C: small multiples ----------
    output$c_smallmult <- shiny::renderPlot({
      tryCatch({
        shiny::validate(shiny::need(has_obs, "Revision observation cache not available."))
        s <- sel()
        a <- s$start - 365 * 2; b <- s$end + 365
        sub <- revision_obs %>%
          dplyr::filter(observation_date >= a, observation_date <= b) %>%
          dplyr::select(observation_date, label, first_value, latest_value)
        shiny::validate(shiny::need(nrow(sub) > 0, "No data in this window."))
        long <- dplyr::bind_rows(
          sub %>% dplyr::transmute(observation_date, label, Vintage = "First release", value = first_value),
          sub %>% dplyr::transmute(observation_date, label, Vintage = "Latest revised", value = latest_value)
        )
        p <- ggplot2::ggplot(long, ggplot2::aes(observation_date, value, color = Vintage))
        p <- ctx_add_recessions(p, recessions, a, b)
        p +
          ggplot2::geom_line(linewidth = 0.8) +
          ggplot2::geom_point(size = 0.9) +
          ggplot2::annotate("rect", xmin = s$start, xmax = s$end, ymin = -Inf, ymax = Inf,
                            fill = NA, color = "#333333", linetype = "dashed", linewidth = 0.3) +
          ggplot2::facet_wrap(~ label, scales = "free_y") +
          ggplot2::scale_color_manual(values = c("First release" = CTX_FIRST, "Latest revised" = CTX_REVISED), name = NULL) +
          ggplot2::labs(title = paste0("First release vs latest revised \u2014 ", s$label),
                        subtitle = "Dashed box = episode window; grey band = NBER recession",
                        x = NULL, y = NULL) +
          ggplot2::theme_minimal(base_size = 12) +
          ggplot2::theme(legend.position = "top")
      }, error = function(e) ctx_msg_plot(paste("Small multiples unavailable:", conditionMessage(e))))
    })

    # ---------- C: comparable revision direction plot ----------
    output$c_arrows <- shiny::renderPlot({
      tryCatch({
        shiny::validate(shiny::need(has_es, "Episode summary cache not available."))
        s <- sel()
        es <- episode_summary %>%
          dplyr::filter(episode_id == s$id, !is.na(series), n_obs > 0) %>%
          dplyr::mutate(dir = ifelse(mean_signed_rev >= 0, "Revised up", "Revised down"),
                        is_focus = !is.null(focus_series()) & series == (focus_series() %||% ""))
        shiny::validate(shiny::need(nrow(es) > 0, "No data for this episode."))
        ggplot2::ggplot(es, ggplot2::aes(x = mean_signed_rev,
                                         y = stats::reorder(label, mean_signed_rev),
                                         color = dir)) +
          ggplot2::geom_vline(xintercept = 0, color = "#888888") +
          ggplot2::geom_segment(ggplot2::aes(x = 0, xend = mean_signed_rev, yend = label,
                                             linewidth = is_focus),
                                arrow = grid::arrow(length = grid::unit(0.18, "cm"), type = "closed")) +
          ggplot2::geom_point(ggplot2::aes(size = is_focus)) +
          ggplot2::scale_color_manual(values = c("Revised up" = CTX_REVISED, "Revised down" = "#C0392B"), name = NULL) +
          ggplot2::scale_linewidth_manual(values = c(`FALSE` = 1, `TRUE` = 2.2), guide = "none") +
          ggplot2::scale_size_manual(values = c(`FALSE` = 2.2, `TRUE` = 4), guide = "none") +
          ggplot2::labs(x = "Average revision during episode (percentage points)", y = NULL,
                        subtitle = if (!is.null(focus_series())) "Highlighted: your selected indicator" else "Click a row in the Overview tab to highlight one") +
          ggplot2::theme_minimal(base_size = 12) +
          ggplot2::theme(legend.position = "top")
      }, error = function(e) ctx_msg_plot(paste("Revision direction plot unavailable:", conditionMessage(e))))
    })

    output$c_takeaway <- shiny::renderUI({
      tryCatch({
        if (!has_es) return(NULL)
        s <- sel()
        es <- episode_summary %>% dplyr::filter(episode_id == s$id, !is.na(series), n_obs > 0)
        if (nrow(es) == 0) return(NULL)
        n_down <- sum(es$mean_signed_rev < 0, na.rm = TRUE); n <- nrow(es)
        same <- max(n_down, n - n_down)
        div(class = "help-box",
            HTML(paste0("In <strong>", s$label, "</strong>, ", same, " of ", n,
                        " indicators were revised in the same direction \u2014 a sign that revisions are ",
                        "correlated across the economy, because they reflect the same late-arriving source data.")))
      }, error = function(e) NULL)
    })

    # ---------- A: KPI cards ----------
    a_rep <- shiny::reactive({
      if (!has_taylor) return(NULL)
      s <- sel()
      sub <- taylor %>% dplyr::filter(date >= s$start, date <= s$end, !is.na(taylor_rt), !is.na(taylor_rev))
      if (nrow(sub) == 0) return(NULL)
      sub %>% dplyr::arrange(dplyr::desc(abs(taylor_gap))) %>% dplyr::slice(1)
    })

    output$a_kpis <- shiny::renderUI({
      tryCatch({
        r <- a_rep()
        if (is.null(r)) return(div(class = "info-box", "Taylor-rule cache not available for this episode."))
        card <- function(big, small, col = "#0F6E78") {
          div(style = paste0("display:inline-block;min-width:200px;margin:6px 10px 6px 0;padding:12px 16px;",
                             "border:1px solid #e2e2e2;border-radius:10px;vertical-align:top;"),
              div(style = paste0("font-size:22px;font-weight:700;color:", col, ";"), big),
              div(style = "font-size:13px;color:#555;", small))
        }
        ff <- if (is.na(r$fedfunds[1])) "n/a" else sprintf("%.2f%%", r$fedfunds[1])
        shiny::tagList(
          div(style = "font-size:13px;color:#555;margin-bottom:4px;",
              paste0("Most divergent quarter in this episode: ", format(r$date[1], "%b %Y"))),
          card(sprintf("%.2f%%", r$taylor_rt[1]),  "rule on first-release data", CTX_FIRST),
          card(sprintf("%.2f%%", r$taylor_rev[1]), "rule on revised data", CTX_REVISED),
          card(ff, "actual federal funds rate", CTX_ACTUAL),
          card(sprintf("%+.2f pp", r$taylor_gap[1]), "first-release minus revised", "#333333")
        )
      }, error = function(e) div(class = "info-box", paste("KPIs unavailable:", conditionMessage(e))))
    })

    output$a_band <- shiny::renderPlot({
      tryCatch({
        shiny::validate(shiny::need(has_taylor, "Taylor-rule cache not available."))
        s <- sel()
        a <- s$start - 365; b <- s$end + 365
        sub <- taylor %>% dplyr::filter(date >= a, date <= b)
        shiny::validate(shiny::need(nrow(sub) > 0, "No Taylor-rule data in this window."))
        p <- ggplot2::ggplot(sub, ggplot2::aes(x = date))
        p <- ctx_add_recessions(p, recessions, a, b)
        p <- p +
          ggplot2::geom_ribbon(ggplot2::aes(ymin = pmin(taylor_rt, taylor_rev),
                                            ymax = pmax(taylor_rt, taylor_rev)),
                               fill = CTX_BAND, alpha = 0.55) +
          ggplot2::geom_hline(yintercept = 0, color = "#bbbbbb") +
          ggplot2::geom_line(ggplot2::aes(y = taylor_rt,  color = "Rule on first-release data"),  linewidth = 1) +
          ggplot2::geom_line(ggplot2::aes(y = taylor_rev, color = "Rule on revised data"),        linewidth = 1) +
          ggplot2::geom_line(ggplot2::aes(y = fedfunds,   color = "Actual federal funds rate"),
                             linewidth = 0.9, linetype = "dashed")
        # Identify quarters where real-time inflation uses a proxy value
        if ("rt_infl_proxy" %in% names(sub)) {
          pts <- sub %>% dplyr::filter(isTRUE(rt_infl_proxy) | rt_infl_proxy == TRUE)
          if (nrow(pts) > 0) {
            p <- p + ggplot2::geom_point(data = pts, ggplot2::aes(y = taylor_rt),
                                         shape = 1, size = 2.6, color = CTX_FIRST, stroke = 0.9)
          }
        }
        p +
          ggplot2::annotate("rect", xmin = s$start, xmax = s$end, ymin = -Inf, ymax = Inf,
                            fill = NA, color = "#333333", linetype = "dashed", linewidth = 0.3) +
          ggplot2::scale_color_manual(values = c("Rule on first-release data" = CTX_FIRST,
                                                 "Rule on revised data" = CTX_REVISED,
                                                 "Actual federal funds rate" = CTX_ACTUAL), name = NULL) +
          ggplot2::labs(title = paste0("Taylor-rule prescription: real-time vs revised \u2014 ", s$label),
                        subtitle = "Hollow points = quarter where real-time inflation uses a revised-value proxy",
                        x = NULL, y = "Prescribed / actual rate (%)") +
          ggplot2::theme_minimal(base_size = 12) +
          ggplot2::theme(legend.position = "top")
      }, error = function(e) ctx_msg_plot(paste("Policy chart unavailable:", conditionMessage(e))))
    })

    output$a_assumptions <- shiny::renderUI({
      tryCatch({
        p <- (ctx_meta %||% list())$taylor_params
        nairu <- (ctx_meta %||% list())$nairu_source %||% "constant"
        formula <- "i* = r* + \u03c0 + 0.5(\u03c0 \u2212 \u03c0*) + 0.5 \u00d7 gap,  gap = \u2212Okun \u00d7 (u \u2212 u*)"
        params_txt <- if (!is.null(p)) {
          sprintf("r* = %.1f, \u03c0* = %.1f, Okun = %.1f; u* (NAIRU) = %s.",
                  p$r_star %||% NA, p$pi_star %||% NA, p$okun %||% NA, nairu)
        } else "parameters unavailable."
        div(class = "help-box",
            h4("How the rule is computed (transparency)"),
            tags$p(HTML(paste0("<strong>Formula:</strong> ", formula))),
            tags$p(params_txt),
            tags$p((ctx_meta %||% list())$inflation_note %||% ""),
            tags$p(HTML(paste0("<em>", (ctx_meta %||% list())$window_note %||% "", "</em>"))),
            tags$p(style = "color:#777;font-size:12px;",
                   "A teaching rule, not the Fed's actual reaction function; it abstracts from the zero lower bound and from forward guidance."))
      }, error = function(e) div(class = "info-box", paste("Assumptions unavailable:", conditionMessage(e))))
    })
  })
}
