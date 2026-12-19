##  Anmeldemaske. Solange nicht angemeldet ist, wird das Dashboard gar nicht
##  erst aufgebaut und die Datenreaktive liefert nichts -- es reicht nicht,
##  die Oberflaeche nur zu verstecken.

box::use(
  bsicons[bs_icon],
  shiny,
)

box::use(
  app/logic/auth,
)

#' @export
ui <- function(id) {
  ns <- shiny$NS(id)
  shiny$div(
    class = "login-screen",
    shiny$div(
      class = "login-card",
      shiny$div(class = "login-mark", bs_icon("hexagon-fill")),
      shiny$div(class = "login-title", "Demo-Restaurant"),
      shiny$div(class = "login-sub", "Preis- & Mengen-Cockpit"),
      shiny$passwordInput(ns("passwort"), "Passwort", width = "100%"),
      shiny$actionButton(ns("anmelden"), "Anmelden", class = "btn-login"),
      shiny$uiOutput(ns("meldung")),
      shiny$tags$script(shiny$HTML(enter_taste(ns("passwort"),
                                               ns("anmelden"))))
    )
  )
}

#' Anmeldemodul.
#'
#' @return Reaktive, die `TRUE` liefert, sobald die Session angemeldet ist.
#' @export
server <- function(id) {
  shiny$moduleServer(id, function(input, output, session) {
    # Oeffentliche Demo mit synthetischen Daten: VK_DEMO_OPEN=true ueberspringt
    # die Anmeldung. Fuer echte Daten nie setzen.
    if (tolower(Sys.getenv("VK_DEMO_OPEN", "false")) == "true") {
      return(shiny$reactiveVal(TRUE))
    }
    angemeldet <- shiny$reactiveVal(FALSE)
    meldung <- shiny$reactiveVal(NULL)

    shiny$observeEvent(input$anmelden, {
      ergebnis <- auth$anmeldung_pruefen(input$passwort)
      shiny$updateTextInput(session, "passwort", value = "")
      meldung(if (ergebnis$ok) NULL else ergebnis$meldung)
      angemeldet(ergebnis$ok)
    })

    output$meldung <- shiny$renderUI({
      text <- meldung()
      if (is.null(text)) {
        return(NULL)
      }
      shiny$div(class = "login-error", bs_icon("exclamation-triangle"), " ",
                text)
    })

    angemeldet
  })
}

# Enter im Passwortfeld loest den Button aus -- nur wenn das Feld auch den
# Fokus hat, damit der Handler nach dem Anmelden nichts mehr abfaengt.
enter_taste <- function(feld_id, button_id) {
  sprintf(
    "document.addEventListener('keydown', function(e) {
       if (e.key !== 'Enter') return;
       var aktiv = document.activeElement;
       if (!aktiv || aktiv.id !== '%s') return;
       var knopf = document.getElementById('%s');
       if (knopf) knopf.click();
     });", feld_id, button_id
  )
}
