##  Tab "Preisentwicklung": Preisverlauf einzelner Artikel und eine Tabelle
##  mit Veraenderung, CAGR und Mini-Verlauf je Artikel.

box::use(
  bslib[card, card_body, card_header, layout_columns],
  dplyr[group_by],
  echarts4r,
  reactable,
  shiny,
  tidyr[pivot_wider],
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
          "Preisverlauf ausgewählter Artikel",
          paste("Preis = mengengewichteter Durchschnitt des Jahres",
                "(Umsatz / Menge).")
        ),
        shiny$div(
          class = "card-tools",
          shiny$radioButtons(
            ns("modus"), NULL,
            choices = c("Euro" = "abs", "Index (Start = 100)" = "idx"),
            selected = "abs", inline = TRUE
          )
        )
      ),
      card_body(
        shiny$div(
          class = "picker",
          shiny$selectizeInput(
            ns("artikel"), "Artikel auswählen", choices = NULL, multiple = TRUE,
            width = "100%",
            options = list(plugins = list("remove_button"), maxItems = 12)
          )
        ),
        echarts4r$echarts4rOutput(ns("verlauf"), height = "400px")
      )
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header(ui_kit$block_titel(
          "Stärkste Preissteigerungen",
          "Erstes bis letztes ausgewähltes Jahr, ab 30 verkauften Einheiten."
        )),
        card_body(echarts4r$echarts4rOutput(ns("top_plus"), height = "330px"))
      ),
      card(
        card_header(ui_kit$block_titel(
          "Preissenkungen und Stillstand",
          "Artikel, deren Preis gefallen oder unverändert geblieben ist."
        )),
        card_body(echarts4r$echarts4rOutput(ns("top_minus"), height = "330px"))
      )
    ),
    card(
      card_header(ui_kit$block_titel(
        "Preistabelle",
        "Sortier- und durchsuchbar. Δ und CAGR beziehen sich auf den Zeitraum."
      )),
      card_body(reactable$reactableOutput(ns("tabelle")))
    )
  )
}

#' @export
server <- function(id, daten) {
  shiny$moduleServer(id, function(input, output, session) {

    aj <- shiny$reactive(vk_stats$artikel_jahr(daten()))

    jahre <- shiny$reactive({
      j <- sort(unique(daten()$jahr))
      shiny$req(length(j) > 0)
      j
    })

    # Auswahlliste: nach Umsatz des letzten Jahres sortiert, Top 6 vorbelegt.
    shiny$observe({
      a <- aj()
      shiny$req(nrow(a) > 0)
      letztes <- max(a$jahr)
      rang <- a[a$jahr == letztes & !a$sammelposten, ]
      rang <- rang[order(-rang$umsatz), ]
      alle <- unique(c(rang$artikel, sort(unique(a$artikel))))
      shiny$updateSelectizeInput(
        session, "artikel", choices = alle,
        selected = utils_head(rang$artikel, 6), server = TRUE
      )
    })

    verlauf_daten <- shiny$reactive({
      shiny$req(input$artikel)
      a <- aj()
      d <- a[a$artikel %in% input$artikel, c("artikel", "jahr", "preis")]
      shiny$req(nrow(d) > 0)
      if (input$modus == "idx") {
        d <- d[order(d$artikel, d$jahr), ]
        basis <- d[!duplicated(d$artikel), c("artikel", "preis")]
        names(basis)[2] <- "p0"
        d <- merge(d, basis, by = "artikel")
        d$preis <- d$preis / d$p0 * 100
      }
      d$jahr_lab <- as.character(d$jahr)
      d[order(d$artikel, d$jahr), ]
    })

    output$verlauf <- echarts4r$renderEcharts4r({
      d <- verlauf_daten()
      einheit <- if (input$modus == "idx") "" else " €"
      d |>
        group_by(artikel) |>
        echarts4r$e_charts(jahr_lab) |>
        echarts4r$e_line(preis, smooth = FALSE, symbolSize = 9) |>
        echarts4r$e_y_axis(formatter = charts$achsen_formatter(einheit)) |>
        echarts4r$e_datazoom(x_index = 0, type = "inside") |>
        charts$vk_tooltip(einheit = einheit, trigger = "axis", digits = 2) |>
        charts$vk_theme()
    })

    veraenderung <- shiny$reactive({
      j <- jahre()
      shiny$req(length(j) > 1)
      v <- vk_stats$preis_vergleich(aj(), min(j), max(j))
      v <- v[v$menge_bis >= 30 & v$menge_von >= 30, ]
      v[!is.na(v$preis_delta), ]
    })

    output$top_plus <- echarts4r$renderEcharts4r({
      v <- veraenderung()
      shiny$req(nrow(v) > 0)
      balken(v[order(-v$preis_delta), ], charts$farben$rot)
    })

    output$top_minus <- echarts4r$renderEcharts4r({
      v <- veraenderung()
      shiny$req(nrow(v) > 0)
      balken(v[order(v$preis_delta), ], charts$farben$teal)
    })

    tabelle_daten <- shiny$reactive({
      a <- aj()
      shiny$req(nrow(a) > 0)
      breit <- pivot_wider(a[, c("artikel", "gruppe", "jahr", "preis")],
                           names_from = "jahr", values_from = "preis",
                           names_prefix = "p_")
      breit <- as.data.frame(breit)
      j <- jahre()
      erste <- paste0("p_", min(j))
      letzte <- paste0("p_", max(j))
      breit$delta <- breit[[letzte]] / breit[[erste]] - 1
      breit$cagr <- (breit[[letzte]] / breit[[erste]])^(1 / max(diff(range(j)), 1)) - 1
      umsatz <- a[a$jahr == max(j), c("artikel", "umsatz", "menge")]
      breit <- merge(breit, umsatz, by = "artikel", all.x = TRUE)
      breit[order(-breit$umsatz), ]
    })

    output$tabelle <- reactable$renderReactable({
      d <- tabelle_daten()
      j <- jahre()
      preis_spalten <- paste0("p_", j)
      cols <- list(
        artikel = reactable$colDef(name = "Artikel", minWidth = 180,
                                   sticky = "left"),
        gruppe = reactable$colDef(name = "Warengruppe", minWidth = 120),
        umsatz = reactable$colDef(
          name = paste("Umsatz", max(j)), minWidth = 110,
          cell = function(value) fmt$eur(value)
        ),
        menge = reactable$colDef(
          name = paste("Menge", max(j)), minWidth = 100,
          cell = function(value) fmt$zahl(value)
        ),
        delta = reactable$colDef(
          name = "Δ gesamt", minWidth = 100,
          cell = function(value) fmt$prozent(value, 1, vorzeichen = TRUE),
          style = function(value) {
            list(color = delta_farbe(value), fontWeight = "600")
          }
        ),
        cagr = reactable$colDef(
          name = "Ø p. a.", minWidth = 95,
          cell = function(value) fmt$prozent(value, 1, vorzeichen = TRUE),
          style = function(value) list(color = delta_farbe(value))
        ),
        verlauf = reactable$colDef(
          name = "Verlauf", minWidth = 110, sortable = FALSE, html = TRUE,
          cell = function(value, index) {
            spark <- ui_kit$sparkline(unlist(d[index, preis_spalten]),
                                      charts$farben$gold, 90, 26)
            if (is.null(spark)) "–" else as.character(spark)
          }
        )
      )
      for (sp in preis_spalten) {
        cols[[sp]] <- reactable$colDef(
          name = sub("p_", "", sp), minWidth = 90,
          cell = function(value) fmt$eur(value, 2)
        )
      }
      d$verlauf <- NA
      reactable$reactable(
        d[, c("artikel", "gruppe", preis_spalten, "verlauf", "delta", "cagr",
              "umsatz", "menge")],
        columns = cols, defaultPageSize = 12, searchable = TRUE,
        highlight = TRUE, compact = TRUE, borderless = TRUE,
        defaultSortOrder = "desc", theme = reactable_theme()
      )
    })
  })
}

utils_head <- function(x, n) x[seq_len(min(n, length(x)))]

delta_farbe <- function(value) {
  if (is.na(value)) {
    return("#8b98a9")
  }
  if (value > 0.001) "#f7768e" else if (value < -0.001) "#4cc9b0" else "#8b98a9"
}

# Horizontales Balkendiagramm der 10 staerksten Preisveraenderungen.
balken <- function(v, farbe) {
  v <- v[seq_len(min(10, nrow(v))), ]
  v <- v[order(abs(v$preis_delta)), ]
  v$artikel <- factor(v$artikel, levels = v$artikel)
  v$pct <- v$preis_delta * 100
  v |>
    echarts4r$e_charts(artikel) |>
    echarts4r$e_bar(pct, name = "Preisänderung", barWidth = "62%") |>
    echarts4r$e_flip_coords() |>
    echarts4r$e_x_axis(formatter = charts$achsen_formatter(" %")) |>
    echarts4r$e_color(farbe) |>
    charts$vk_tooltip(einheit = " %", trigger = "axis", digits = 1) |>
    charts$vk_theme(legende = FALSE, links = "1%")
}

reactable_theme <- function() {
  reactable$reactableTheme(
    color = "#c9d4e0",
    backgroundColor = "transparent",
    borderColor = "#1e2630",
    stripedColor = "#141a22",
    highlightColor = "rgba(224,177,90,0.07)",
    cellPadding = "8px 10px",
    headerStyle = list(
      color = "#8b98a9", fontWeight = 600, fontSize = "12px",
      textTransform = "uppercase", letterSpacing = "0.04em",
      borderBottom = "1px solid #1e2630"
    ),
    searchInputStyle = list(
      backgroundColor = "#12171e", color = "#e6edf3",
      border = "1px solid #232c37", borderRadius = "8px", width = "260px"
    ),
    pageButtonStyle = list(color = "#8b98a9"),
    paginationStyle = list(borderTop = "1px solid #1e2630")
  )
}
