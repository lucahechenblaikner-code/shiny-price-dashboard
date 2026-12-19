##  Tab "Preis & Menge": reagiert die verkaufte Menge auf Preisaenderungen?
##  Geschaetzt wird eine grobe Bogenelastizitaet ueber alle Artikel.

box::use(
  bslib[card, card_body, card_header, layout_columns],
  echarts4r,
  shiny,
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
    card(
      card_header(
        ui_kit$block_titel(
          "Preisänderung gegen Mengenänderung",
          paste("Jeder Punkt ist ein Artikel, die Fläche steht für den",
                "Umsatz im Endjahr.")
        ),
        shiny$div(
          class = "card-tools",
          shiny$uiOutput(ns("jahr_ui"), inline = TRUE),
          shiny$sliderInput(ns("min_menge"), "Mindestmenge", min = 0,
                            max = 200, value = 20, step = 10, width = "180px")
        )
      ),
      card_body(
        shiny$uiOutput(ns("kennzahlen"), class = "kpi-row kpi-row--slim"),
        echarts4r$echarts4rOutput(ns("scatter"), height = "440px"),
        shiny$uiOutput(ns("deutung"))
      )
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header(ui_kit$block_titel(
          "Preis rauf, Menge trotzdem stabil",
          "Artikel mit Preiserhöhung und kaum verlorener Menge."
        )),
        card_body(echarts4r$echarts4rOutput(ns("robust"), height = "320px"))
      ),
      card(
        card_header(ui_kit$block_titel(
          "Preis rauf, Menge runter",
          "Hier hat die Preiserhöhung sichtbar Menge gekostet."
        )),
        card_body(echarts4r$echarts4rOutput(ns("sensibel"), height = "320px"))
      )
    )
  )
}

#' @export
server <- function(id, daten) {
  shiny$moduleServer(id, function(input, output, session) {

    aj <- shiny$reactive(vk_stats$artikel_jahr(daten()))
    jahre <- shiny$reactive(sort(unique(daten()$jahr)))

    output$jahr_ui <- shiny$renderUI({
      j <- jahre()
      shiny$req(length(j) > 1)
      shiny$tagList(
        shiny$selectInput(session$ns("von"), NULL, choices = j,
                          selected = min(j), width = "100px"),
        shiny$span(class = "arrow", "→"),
        shiny$selectInput(session$ns("bis"), NULL, choices = j,
                          selected = max(j), width = "100px")
      )
    })

    modell <- shiny$reactive({
      shiny$req(input$von, input$bis)
      von <- as.integer(input$von)
      bis <- as.integer(input$bis)
      shiny$req(von != bis)
      vk_stats$elastizitaet(aj(), von, bis, input$min_menge)
    })

    output$kennzahlen <- shiny$renderUI({
      m <- modell()
      shiny$validate(shiny$need(m$n >= 3, "Zu wenige Artikel für eine Schätzung."))
      shiny$tagList(
        ui_kit$kpi_card("Geschätzte Elastizität", fmt$zahl(m$beta, 2),
                        hinweis = "Δ% Menge je Δ% Preis",
                        farbe = charts$farben$blau),
        ui_kit$kpi_card("Bestimmtheitsmaß R²", fmt$zahl(m$r2, 2),
                        hinweis = "Erklärte Streuung",
                        farbe = charts$farben$teal),
        ui_kit$kpi_card("Artikel im Modell", fmt$zahl(m$n),
                        hinweis = paste("ab", input$min_menge, "Einheiten"),
                        farbe = charts$farben$gold)
      )
    })

    output$scatter <- echarts4r$renderEcharts4r({
      m <- modell()
      shiny$req(m$n >= 3)
      d <- m$daten
      d$preis_pct <- d$preis_delta * 100
      d$menge_pct <- d$menge_delta * 100
      d |>
        echarts4r$e_charts(preis_pct) |>
        echarts4r$e_scatter(menge_pct, umsatz_bis, bind = artikel,
                            name = "Artikel", symbol_size = 1.5,
                            itemStyle = list(opacity = 0.7)) |>
        echarts4r$e_lm(menge_pct ~ preis_pct, name = "Trend", symbol = "none",
                       lineStyle = list(color = charts$farben$gold, width = 2,
                                        type = "dashed")) |>
        echarts4r$e_x_axis(name = "Δ Preis in %",
                           formatter = charts$achsen_formatter(" %")) |>
        echarts4r$e_y_axis(name = "Δ Menge in %",
                           formatter = charts$achsen_formatter(" %")) |>
        echarts4r$e_color(c(charts$farben$blau, charts$farben$gold)) |>
        charts$punkt_tooltip() |>
        charts$vk_theme(legende = FALSE)
    })

    output$deutung <- shiny$renderUI({
      m <- modell()
      shiny$req(m$n >= 3)
      ui_kit$methoden_box(shiny$HTML(deutung_text(m)))
    })

    output$robust <- echarts4r$renderEcharts4r({
      m <- modell()
      shiny$req(m$n >= 3)
      d <- m$daten[m$daten$preis_delta > 0.02, ]
      shiny$req(nrow(d) > 0)
      d <- d[order(-d$menge_delta), ]
      quadrant_balken(d, charts$farben$teal)
    })

    output$sensibel <- echarts4r$renderEcharts4r({
      m <- modell()
      shiny$req(m$n >= 3)
      d <- m$daten[m$daten$preis_delta > 0.02, ]
      shiny$req(nrow(d) > 0)
      d <- d[order(d$menge_delta), ]
      quadrant_balken(d, charts$farben$rot)
    })
  })
}

deutung_text <- function(m) {
  if (is.na(m$beta)) {
    return("Für diese Auswahl lässt sich kein Zusammenhang schätzen.")
  }
  richtung <- if (m$beta < -0.2) {
    "Preiserhöhungen gehen im Schnitt mit Mengenrückgängen einher"
  } else if (m$beta > 0.2) {
    "teurere Artikel wurden im Schnitt sogar häufiger verkauft"
  } else {
    "die Menge reagiert im Mittel kaum auf den Preis"
  }
  sprintf(
    paste("Umsatzgewichtete Regression von log(Menge) auf log(Preis) über %d",
          "Artikel: <b>%s</b>, das heißt %s. Ein Wert um −1 entspräche",
          "einer Einheitselastizität. Das ist eine Korrelation über",
          "Jahresaggregate – Speisekartenwechsel, Wetter und Gästestruktur",
          "sind nicht kontrolliert, also keine Kausalaussage."),
    m$n, paste0("β = ", fmt$zahl(m$beta, 2)), richtung
  )
}

# Balken der zehn extremsten Mengenreaktionen nach einer Preiserhoehung.
quadrant_balken <- function(d, farbe) {
  d <- d[seq_len(min(10, nrow(d))), ]
  d <- d[order(abs(d$menge_delta)), ]
  d$artikel <- factor(d$artikel, levels = d$artikel)
  d$pct <- d$menge_delta * 100
  d |>
    echarts4r$e_charts(artikel) |>
    echarts4r$e_bar(pct, name = "Δ Menge", barWidth = "62%") |>
    echarts4r$e_flip_coords() |>
    echarts4r$e_x_axis(formatter = charts$achsen_formatter(" %")) |>
    echarts4r$e_color(farbe) |>
    charts$vk_tooltip(einheit = " %", trigger = "axis", digits = 1) |>
    charts$vk_theme(legende = FALSE, links = "1%")
}
