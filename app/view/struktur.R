##  Tab "Sortiment": Treemap des Sortiments, ABC-/Pareto-Analyse und
##  Sortimentsdynamik (neue vs. entfallene Artikel).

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
          "Sortimentslandkarte",
          "Flächengröße = Beitrag des Artikels. Klick zoomt in eine Gruppe."
        ),
        shiny$div(
          class = "card-tools",
          shiny$radioButtons(
            ns("metrik"), NULL,
            choices = c("Umsatz" = "umsatz", "Menge" = "menge"),
            selected = "umsatz", inline = TRUE
          ),
          shiny$uiOutput(ns("jahr_ui"), inline = TRUE)
        )
      ),
      card_body(echarts4r$echarts4rOutput(ns("treemap"), height = "460px"))
    ),
    layout_columns(
      col_widths = c(7, 5),
      card(
        card_header(ui_kit$block_titel(
          "ABC-Analyse",
          "Balken = Umsatz je Artikel (absteigend), Linie = kumulierter Anteil."
        )),
        card_body(
          echarts4r$echarts4rOutput(ns("pareto"), height = "340px"),
          shiny$uiOutput(ns("pareto_text"))
        )
      ),
      card(
        card_header(ui_kit$block_titel(
          "Sortimentsdynamik",
          "Wie viele Artikel jedes Jahr neu dazukommen bzw. wegfallen."
        )),
        card_body(echarts4r$echarts4rOutput(ns("dynamik"), height = "340px"))
      )
    )
  )
}

#' @export
server <- function(id, daten) {
  shiny$moduleServer(id, function(input, output, session) {

    aj <- shiny$reactive(vk_stats$artikel_jahr(daten()))

    output$jahr_ui <- shiny$renderUI({
      j <- sort(unique(daten()$jahr))
      shiny$req(length(j) > 0)
      shiny$selectInput(session$ns("jahr"), NULL, choices = j,
                        selected = max(j), width = "110px")
    })

    output$treemap <- echarts4r$renderEcharts4r({
      shiny$req(input$jahr)
      a <- aj()
      sub <- a[a$jahr == as.integer(input$jahr), ]
      shiny$req(nrow(sub) > 0)
      sub$wert <- sub[[input$metrik]]
      sub <- sub[sub$wert > 0, ]
      einheit <- if (input$metrik == "umsatz") " €" else " Stk."
      baum(sub) |>
        echarts4r$e_charts() |>
        echarts4r$e_treemap(
          roam = FALSE, nodeClick = "zoomToNode", leafDepth = 2,
          breadcrumb = list(show = TRUE, top = 4),
          label = list(show = TRUE, color = "#0e1116", fontWeight = "600"),
          upperLabel = list(show = TRUE, height = 24, color = "#e6edf3"),
          itemStyle = list(borderColor = "#0e1116", borderWidth = 2,
                           gapWidth = 2)
        ) |>
        charts$vk_tooltip(einheit = einheit, trigger = "item") |>
        charts$vk_theme(legende = FALSE)
    })

    pareto_daten <- shiny$reactive({
      shiny$req(input$jahr)
      vk_stats$pareto(aj(), as.integer(input$jahr))
    })

    output$pareto <- echarts4r$renderEcharts4r({
      p <- pareto_daten()
      shiny$req(nrow(p) > 0)
      p$rang_lab <- as.character(p$rang)
      p$kum <- p$kumuliert * 100
      p |>
        echarts4r$e_charts(rang_lab) |>
        echarts4r$e_bar(umsatz, name = "Umsatz", barWidth = "70%") |>
        echarts4r$e_line(kum, name = "Kumuliert", y_index = 1, symbol = "none",
                         smooth = TRUE) |>
        echarts4r$e_y_axis(index = 1, min = 0, max = 100,
                           formatter = charts$achsen_formatter(" %")) |>
        echarts4r$e_x_axis(axisLabel = list(interval = 24)) |>
        echarts4r$e_color(c(charts$farben$gold, charts$farben$blau)) |>
        charts$vk_tooltip(trigger = "axis", digits = 1) |>
        charts$vk_theme()
    })

    output$pareto_text <- shiny$renderUI({
      p <- pareto_daten()
      shiny$req(nrow(p) > 0)
      n_a <- sum(p$klasse == "A")
      anteil <- n_a / nrow(p)
      ui_kit$methoden_box(
        sprintf(
          paste("%s von %s Artikeln (%s) stehen für 80 %% des Umsatzes",
                "– das ist die A-Klasse. B deckt bis 95 %%, C den Rest."),
          fmt$zahl(n_a), fmt$zahl(nrow(p)), fmt$prozent(anteil, 0)
        )
      )
    })

    output$dynamik <- echarts4r$renderEcharts4r({
      d <- vk_stats$sortiment_dynamik(aj())
      shiny$req(nrow(d) > 0)
      d$jahr_lab <- as.character(d$jahr)
      d |>
        echarts4r$e_charts(jahr_lab) |>
        echarts4r$e_bar(neu, name = "Neu im Sortiment", stack = "s",
                        barWidth = "45%") |>
        echarts4r$e_bar(entfallen, name = "Entfallen", stack = "s") |>
        echarts4r$e_color(c(charts$farben$teal, charts$farben$rot)) |>
        charts$vk_tooltip(einheit = " Artikel", trigger = "axis") |>
        charts$vk_theme()
    })
  })
}

# Aus der flachen Tabelle die zweistufige Hierarchie fuer den Treemap bauen.
baum <- function(sub) {
  unname(lapply(split(sub, sub$gruppe), function(g) {
    g <- g[order(-g$wert), ]
    list(
      name = g$gruppe[1],
      children = unname(lapply(seq_len(nrow(g)), function(i) {
        list(name = g$artikel[i], value = g$wert[i])
      }))
    )
  }))
}
