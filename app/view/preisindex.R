##  Tab "Preisindex": Laspeyres-Index gesamt und je Warengruppe sowie die
##  Zerlegung der Umsatzveraenderung in Preis- und Mengeneffekt.

box::use(
  bslib[card, card_body, card_header, layout_columns],
  dplyr[group_by],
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
    layout_columns(
      col_widths = c(8, 4),
      card(
        card_header(ui_kit$block_titel(
          "Hauseigener Preisindex",
          "Laspeyres: der Warenkorb des Basisjahres wird jährlich neu bepreist."
        )),
        card_body(echarts4r$echarts4rOutput(ns("index"), height = "380px"))
      ),
      card(
        card_header(ui_kit$block_titel(
          "Preisdruck je Warengruppe",
          "Veränderung vom ersten zum letzten ausgewählten Jahr."
        )),
        card_body(echarts4r$echarts4rOutput(ns("gruppen"), height = "380px"))
      )
    ),
    card(
      card_header(
        ui_kit$block_titel(
          "Woher kommt die Umsatzveränderung?",
          paste("Zerlegung in Preis- und Mengeneffekt sowie",
                "neu aufgenommene und entfallene Artikel.")
        ),
        shiny$div(class = "card-tools", shiny$uiOutput(ns("jahr_ui"),
                                                       inline = TRUE))
      ),
      card_body(
        echarts4r$echarts4rOutput(ns("bruecke"), height = "360px"),
        shiny$uiOutput(ns("bruecke_text"))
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

    output$index <- echarts4r$renderEcharts4r({
      a <- aj()
      shiny$req(nrow(a) > 0, length(jahre()) > 1)
      gesamt <- vk_stats$preisindex(a)
      gesamt$gruppe <- "Gesamt"
      teile <- vk_stats$preisindex_gruppe(a)
      alle <- rbind(gesamt[, c("jahr", "index", "gruppe")],
                    teile[, c("jahr", "index", "gruppe")])
      alle$jahr_lab <- as.character(alle$jahr)
      alle |>
        group_by(gruppe) |>
        echarts4r$e_charts(jahr_lab) |>
        echarts4r$e_line(index, smooth = TRUE) |>
        echarts4r$e_mark_line(
          data = list(yAxis = 100), silent = TRUE,
          lineStyle = list(color = "#3a4553", type = "dashed"),
          label = list(show = FALSE), symbol = "none"
        ) |>
        charts$vk_tooltip(trigger = "axis", digits = 1) |>
        charts$vk_theme()
    })

    output$gruppen <- echarts4r$renderEcharts4r({
      a <- aj()
      j <- jahre()
      shiny$req(nrow(a) > 0, length(j) > 1)
      idx <- vk_stats$preisindex_gruppe(a, min(j))
      idx <- idx[idx$jahr == max(j), ]
      shiny$req(nrow(idx) > 0)
      idx$wert <- idx$index - 100
      idx <- idx[order(idx$wert), ]
      idx$gruppe <- factor(idx$gruppe, levels = idx$gruppe)
      idx |>
        echarts4r$e_charts(gruppe) |>
        echarts4r$e_bar(wert, name = "Preisänderung", barWidth = "62%") |>
        echarts4r$e_flip_coords() |>
        echarts4r$e_x_axis(formatter = charts$achsen_formatter(" %")) |>
        echarts4r$e_color(charts$farben$gold) |>
        charts$vk_tooltip(einheit = " %", trigger = "axis", digits = 1) |>
        charts$vk_theme(legende = FALSE, links = "1%")
    })

    bruecke_daten <- shiny$reactive({
      shiny$req(input$von, input$bis)
      von <- as.integer(input$von)
      bis <- as.integer(input$bis)
      shiny$req(von != bis)
      a <- aj()
      effekte <- vk_stats$umsatz_bruecke(a, von, bis)
      eck <- vk_stats$umsatz_eckwerte(a, von, bis)
      list(effekte = effekte, eck = eck, von = von, bis = bis)
    })

    output$bruecke <- echarts4r$renderEcharts4r({
      b <- bruecke_daten()
      df <- wasserfall(b$eck[["von"]], b$effekte, b$eck[["bis"]],
                       paste("Umsatz", b$von), paste("Umsatz", b$bis))
      df |>
        echarts4r$e_charts(kategorie) |>
        echarts4r$e_bar(basis, stack = "w", name = "_basis", silent = TRUE,
                        itemStyle = list(color = "transparent"),
                        legendHoverLink = FALSE) |>
        echarts4r$e_bar(total, stack = "w", name = "Umsatz",
                        barWidth = "55%") |>
        echarts4r$e_bar(plus, stack = "w", name = "erhöht") |>
        echarts4r$e_bar(minus, stack = "w", name = "senkt") |>
        echarts4r$e_color(c("transparent", charts$farben$gold,
                            charts$farben$teal, charts$farben$rot)) |>
        echarts4r$e_y_axis(formatter = charts$achsen_formatter(" €")) |>
        charts$vk_tooltip(einheit = " €", trigger = "axis") |>
        charts$vk_theme(legende = FALSE)
    })

    output$bruecke_text <- shiny$renderUI({
      b <- bruecke_daten()
      e <- b$effekte
      differenz <- b$eck[["bis"]] - b$eck[["von"]]
      preis <- e$wert[e$effekt == "Preiseffekt"]
      menge <- e$wert[e$effekt == "Mengeneffekt"]
      ui_kit$methoden_box(
        sprintf(
          paste("Von %d auf %d verändert sich der Umsatz um %s.",
                "Höhere Preise steuern %s bei, die Mengenentwicklung %s.",
                "Für Artikel in beiden Jahren gilt exakt",
                "p₁q₁ − p₀q₀ = (p₁−p₀)·q₁ + (q₁−q₀)·p₀; neu aufgenommene",
                "und entfallene Artikel stehen separat."),
          b$von, b$bis, fmt$eur(differenz), fmt$eur(preis), fmt$eur(menge)
        )
      )
    })
  })
}

# Wasserfall-Datensatz: unsichtbarer Sockel plus farbige Balken je Effekt.
wasserfall <- function(start, effekte, ende, label_start, label_ende) {
  kategorien <- c(label_start, effekte$effekt, label_ende)
  n <- length(kategorien)
  basis <- rep(0, n)
  plus <- rep(NA_real_, n)
  minus <- rep(NA_real_, n)
  total <- rep(NA_real_, n)
  total[1] <- start
  total[n] <- ende
  lauf <- start
  for (i in seq_len(nrow(effekte))) {
    wert <- effekte$wert[i]
    pos <- i + 1
    if (wert >= 0) {
      basis[pos] <- lauf
      plus[pos] <- wert
    } else {
      basis[pos] <- lauf + wert
      minus[pos] <- -wert
    }
    lauf <- lauf + wert
  }
  data.frame(kategorie = factor(kategorien, levels = kategorien),
             basis = basis, total = total, plus = plus, minus = minus)
}
