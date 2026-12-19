##  Tab "Ueberblick": Kennzahlen, Zeitverlauf, Warengruppen-Mix, Top-Artikel.

box::use(
  bslib[card, card_body, card_header, layout_columns],
  dplyr[group_by],
  echarts4r,
  shiny,
  stats[aggregate, setNames],
)

box::use(
  app/logic/charts,
  app/logic/fmt,
  app/logic/ui_kit,
  app/logic/vk_stats,
)

#' @export
ui <- function(id) {
  ns <- shiny$NS(id)
  shiny$tagList(
    shiny$uiOutput(ns("kpis"), class = "kpi-row"),
    layout_columns(
      col_widths = c(7, 5),
      card(
        card_header(
          ui_kit$block_titel(
            "Umsatz und Menge im Zeitverlauf",
            "Balken = Umsatz, Linie = verkaufte Einheiten (rechte Achse)."
          )
        ),
        card_body(echarts4r$echarts4rOutput(ns("verlauf"), height = "330px"))
      ),
      card(
        card_header(
          ui_kit$block_titel(
            "Umsatzmix nach Warengruppe",
            "Wie sich der Umsatz auf die Sparten verteilt."
          ),
          shiny$div(
            class = "card-tools",
            shiny$radioButtons(
              ns("mix_modus"), NULL,
              choices = c("Absolut" = "abs", "Anteil" = "rel"),
              selected = "abs", inline = TRUE
            )
          )
        ),
        card_body(echarts4r$echarts4rOutput(ns("mix"), height = "330px"))
      )
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header(
          ui_kit$block_titel("Top-Artikel", "Die zugkraeftigsten Positionen."),
          shiny$div(
            class = "card-tools",
            shiny$radioButtons(
              ns("top_metrik"), NULL,
              choices = c("Umsatz" = "umsatz", "Menge" = "menge"),
              selected = "umsatz", inline = TRUE
            ),
            shiny$uiOutput(ns("top_jahr_ui"), inline = TRUE)
          )
        ),
        card_body(echarts4r$echarts4rOutput(ns("top"), height = "380px"))
      ),
      card(
        card_header(
          ui_kit$block_titel(
            "Umsatzentwicklung je Warengruppe",
            "Indexiert auf das erste ausgewaehlte Jahr = 100."
          )
        ),
        card_body(echarts4r$echarts4rOutput(ns("gruppen_index"),
                                            height = "380px"))
      )
    )
  )
}

#' @export
server <- function(id, daten) {
  shiny$moduleServer(id, function(input, output, session) {

    kpi <- shiny$reactive(vk_stats$kpi_jahr(daten()))
    aj <- shiny$reactive(vk_stats$artikel_jahr(daten()))

    output$kpis <- shiny$renderUI({
      k <- kpi()
      shiny$validate(shiny$need(nrow(k) > 0, "Keine Daten fuer diese Auswahl."))
      letztes <- k[nrow(k), ]
      vorher <- if (nrow(k) > 1) k[nrow(k) - 1, ] else NULL
      d <- function(feld) {
        if (is.null(vorher)) NA_real_ else letztes[[feld]] / vorher[[feld]] - 1
      }
      idx <- vk_stats$preisindex(aj())
      idx_delta <- if (nrow(idx) > 1) {
        idx$index[nrow(idx)] / idx$index[nrow(idx) - 1] - 1
      } else {
        NA_real_
      }

      shiny$tagList(
        ui_kit$kpi_card(
          "Umsatz", fmt$eur(letztes$umsatz), d("umsatz"), k$umsatz,
          hinweis = paste("Jahr", letztes$jahr), farbe = charts$farben$gold
        ),
        ui_kit$kpi_card(
          "Verkaufte Einheiten", fmt$zahl(letztes$menge), d("menge"), k$menge,
          hinweis = paste(fmt$zahl(letztes$n_artikel), "aktive Artikel"),
          farbe = charts$farben$teal
        ),
        ui_kit$kpi_card(
          "Ø Erlös je Einheit", fmt$eur(letztes$preis, 2), d("preis"), k$preis,
          hinweis = "Umsatz / Menge", farbe = charts$farben$blau
        ),
        ui_kit$kpi_card(
          "Preisindex (Laspeyres)", fmt$zahl(idx$index[nrow(idx)], 1),
          idx_delta, idx$index,
          hinweis = paste0("Basis ", idx$jahr[1], " = 100"),
          farbe = charts$farben$rot
        )
      )
    })

    output$verlauf <- echarts4r$renderEcharts4r({
      k <- kpi()
      shiny$req(nrow(k) > 0)
      k$jahr_lab <- as.character(k$jahr)
      k |>
        echarts4r$e_charts(jahr_lab) |>
        echarts4r$e_bar(umsatz, name = "Umsatz", barWidth = "45%") |>
        echarts4r$e_line(menge, name = "Menge", y_index = 1, smooth = TRUE,
                         symbolSize = 10) |>
        echarts4r$e_y_axis(index = 0,
                           formatter = charts$achsen_formatter(" €")) |>
        echarts4r$e_y_axis(index = 1,
                           formatter = charts$achsen_formatter(" Stk.")) |>
        echarts4r$e_color(c(charts$farben$gold, charts$farben$teal)) |>
        charts$vk_tooltip(trigger = "axis") |>
        charts$vk_theme()
    })

    output$mix <- echarts4r$renderEcharts4r({
      g <- vk_stats$gruppe_jahr(daten())
      shiny$req(nrow(g) > 0)
      if (input$mix_modus == "rel") {
        gesamt <- stats_summe(g)
        g$umsatz <- g$umsatz / gesamt[as.character(g$jahr)] * 100
      }
      g$jahr_lab <- as.character(g$jahr)
      einheit <- if (input$mix_modus == "rel") " %" else " €"
      g |>
        group_by(gruppe) |>
        echarts4r$e_charts(jahr_lab) |>
        echarts4r$e_bar(umsatz, stack = "mix", barWidth = "55%") |>
        echarts4r$e_y_axis(formatter = charts$achsen_formatter(einheit)) |>
        charts$vk_tooltip(einheit = einheit, trigger = "axis",
                          digits = if (input$mix_modus == "rel") 1 else 0) |>
        charts$vk_theme()
    })

    output$top_jahr_ui <- shiny$renderUI({
      jahre <- sort(unique(daten()$jahr))
      shiny$req(length(jahre) > 0)
      shiny$selectInput(session$ns("top_jahr"), NULL, choices = jahre,
                        selected = max(jahre), width = "110px")
    })

    output$top <- echarts4r$renderEcharts4r({
      shiny$req(input$top_jahr)
      metrik <- input$top_metrik
      top <- vk_stats$top_artikel(aj(), as.integer(input$top_jahr), metrik, 12)
      shiny$req(nrow(top) > 0)
      top <- top[order(top[[metrik]]), ]
      top$artikel <- factor(top$artikel, levels = top$artikel)
      einheit <- if (metrik == "umsatz") " €" else " Stk."
      farbe <- if (metrik == "umsatz") charts$farben$gold else charts$farben$teal
      e <- top |>
        echarts4r$e_charts(artikel) |>
        echarts4r$e_bar_(metrik, name = if (metrik == "umsatz") "Umsatz" else "Menge",
                         barWidth = "62%")
      e |>
        echarts4r$e_flip_coords() |>
        echarts4r$e_x_axis(formatter = charts$achsen_formatter(einheit)) |>
        echarts4r$e_color(farbe) |>
        charts$vk_tooltip(einheit = einheit, trigger = "axis") |>
        charts$vk_theme(legende = FALSE, links = "1%")
    })

    output$gruppen_index <- echarts4r$renderEcharts4r({
      g <- vk_stats$gruppe_jahr(daten())
      shiny$req(nrow(g) > 0)
      basis <- min(g$jahr)
      ref <- setNames(g$umsatz[g$jahr == basis], g$gruppe[g$jahr == basis])
      g <- g[g$gruppe %in% names(ref)[ref > 0], ]
      g$index <- g$umsatz / ref[g$gruppe] * 100
      g$jahr_lab <- as.character(g$jahr)
      g |>
        group_by(gruppe) |>
        echarts4r$e_charts(jahr_lab) |>
        echarts4r$e_line(index, smooth = TRUE) |>
        charts$vk_tooltip(trigger = "axis", digits = 1) |>
        charts$vk_theme()
    })
  })
}

# Jahresumsatz als benannter Vektor -- Hilfsgroesse fuer die Anteilsdarstellung.
stats_summe <- function(g) {
  agg <- aggregate(list(umsatz = g$umsatz), by = list(jahr = g$jahr), FUN = sum)
  setNames(agg$umsatz, as.character(agg$jahr))
}
