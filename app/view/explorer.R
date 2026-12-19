##  Tab "Daten": durchsuchbare Tabelle auf Artikel-Jahres-Ebene bzw. auf
##  Ebene der einzelnen Preispunkte, inklusive CSV-Export.

box::use(
  bslib[card, card_body, card_header],
  reactable,
  shiny,
  utils[write.csv],
)

box::use(
  app/logic/fmt,
  app/logic/ui_kit,
  app/logic/vk_stats,
)

#' @export
ui <- function(id) {
  ns <- shiny$NS(id)
  card(
    card_header(
      ui_kit$block_titel(
        "Datenexplorer",
        paste("Aggregiert = eine Zeile je Artikel und Jahr.",
              "Roh = jede Preisstellung einzeln, so wie im Export.")
      ),
      shiny$div(
        class = "card-tools",
        shiny$radioButtons(
          ns("ebene"), NULL,
          choices = c("Aggregiert" = "agg", "Rohdaten" = "raw"),
          selected = "agg", inline = TRUE
        ),
        shiny$downloadButton(ns("download"), "CSV", class = "btn-dl")
      )
    ),
    card_body(reactable$reactableOutput(ns("tabelle")))
  )
}

#' @export
server <- function(id, daten) {
  shiny$moduleServer(id, function(input, output, session) {

    tabelle <- shiny$reactive({
      if (input$ebene == "raw") {
        d <- daten()
        d[, c("jahr", "nr", "artikel", "gruppe", "mwst", "menge", "preis",
              "umsatz", "sammelposten")]
      } else {
        a <- vk_stats$artikel_jahr(daten())
        a[, c("jahr", "nr", "artikel", "gruppe", "menge", "umsatz", "preis",
              "preis_min", "preis_max", "n_preise", "sammelposten")]
      }
    })

    output$tabelle <- reactable$renderReactable({
      d <- tabelle()
      shiny$req(nrow(d) > 0)
      cols <- spalten_defs()
      reactable$reactable(
        d, columns = cols[names(cols) %in% names(d)],
        defaultPageSize = 15, searchable = TRUE,
        filterable = TRUE, highlight = TRUE, compact = TRUE, borderless = TRUE,
        showSortable = TRUE, theme = tabellen_theme()
      )
    })

    output$download <- shiny$downloadHandler(
      filename = function() {
        sprintf("vkartikel_%s_%s.csv", input$ebene, Sys.Date())
      },
      content = function(file) {
        write.csv(tabelle(), file, row.names = FALSE, fileEncoding = "UTF-8")
      }
    )
  })
}

spalten_defs <- function() {
  euro <- function(digits) {
    function(value) fmt$eur(value, digits)
  }
  list(
    jahr = reactable$colDef(name = "Jahr", maxWidth = 90,
                            cell = function(value) as.character(value)),
    nr = reactable$colDef(name = "Nr.", maxWidth = 80),
    artikel = reactable$colDef(name = "Artikel", minWidth = 200,
                               sticky = "left"),
    gruppe = reactable$colDef(name = "Warengruppe", minWidth = 140),
    mwst = reactable$colDef(name = "MwSt.", maxWidth = 90,
                            cell = function(value) paste0(value, " %")),
    menge = reactable$colDef(name = "Menge", minWidth = 100,
                             cell = function(value) fmt$zahl(value)),
    umsatz = reactable$colDef(name = "Umsatz", minWidth = 110,
                              cell = euro(2)),
    preis = reactable$colDef(name = "Ø Preis", minWidth = 100, cell = euro(2)),
    preis_min = reactable$colDef(name = "min", minWidth = 90, cell = euro(2)),
    preis_max = reactable$colDef(name = "max", minWidth = 90, cell = euro(2)),
    n_preise = reactable$colDef(name = "Preisstufen", minWidth = 110),
    sammelposten = reactable$colDef(
      name = "Sammelposten", minWidth = 120,
      cell = function(value) if (isTRUE(value)) "ja" else "–"
    )
  )
}

tabellen_theme <- function() {
  reactable$reactableTheme(
    color = "#c9d4e0",
    backgroundColor = "transparent",
    borderColor = "#1e2630",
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
    filterInputStyle = list(
      backgroundColor = "#12171e", color = "#e6edf3",
      border = "1px solid #232c37", borderRadius = "6px"
    ),
    pageButtonStyle = list(color = "#8b98a9"),
    paginationStyle = list(borderTop = "1px solid #1e2630")
  )
}
