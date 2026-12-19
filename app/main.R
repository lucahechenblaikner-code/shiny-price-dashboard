##  Einstiegspunkt des Preis-Dashboards.
##
##  Vor dem Dashboard steht eine Anmeldemaske: `page()` haelt nur das Theme
##  und einen Platzhalter, in den je nach Anmeldestatus entweder der Login
##  oder die komplette Navigation gerendert wird. Das Dashboard existiert im
##  Browser also gar nicht, solange niemand angemeldet ist -- und zusaetzlich
##  liefert `daten()` ohne Anmeldung nichts.
##
##  Die Sidebar haelt die globalen Filter (Jahre, Warengruppen,
##  Sammelposten); alle Tabs arbeiten auf demselben gefilterten Datensatz.

box::use(
  box[modul_pfad = file],
  bsicons[bs_icon],
  bslib[bs_add_rules, bs_theme, nav_panel, nav_spacer, navset_bar, page,
        sidebar],
  sass[sass_file],
  shiny,
)

box::use(
  app/logic/vk_data,
  app/view/elastizitaet,
  app/view/explorer,
  app/view/login,
  app/view/overview,
  app/view/preise,
  app/view/preisindex,
  app/view/struktur,
)

# app/styles/main.scss wird beim Start zusammen mit dem Bootstrap-Theme
# kompiliert (rhino.yml: sass = custom). Damit entfaellt ein Build-Schritt
# und die Stylesheets bleiben eine einzige Quelle der Wahrheit.
vk_theme <- bs_add_rules(
  bs_theme(
    version = 5,
    bg = "#0e1116",
    fg = "#e6edf3",
    primary = "#e0b15a",
    secondary = "#4cc9b0",
    base_font = c("Inter", "Segoe UI", "system-ui", "sans-serif"),
    heading_font = c("Inter", "Segoe UI", "system-ui", "sans-serif"),
    "navbar-bg" = "#11161d",
    "border-color" = "#1e2630"
  ),
  sass_file(modul_pfad("styles/main.scss"))
)

#' @export
ui <- function(id) {
  ns <- shiny$NS(id)
  page(
    title = "Preis-Dashboard",
    theme = vk_theme,
    shiny$uiOutput(ns("gate"))
  )
}

#' @export
server <- function(id) {
  shiny$moduleServer(id, function(input, output, session) {

    angemeldet <- login$server("login")

    output$gate <- shiny$renderUI({
      if (!isTRUE(angemeldet())) {
        return(login$ui(session$ns("login")))
      }
      dashboard_ui(session$ns)
    })

    roh <- shiny$reactive({
      shiny$req(angemeldet())
      tryCatch(vk_data$vk_daten(), error = function(e) {
        shiny$showNotification(
          paste("Daten konnten nicht geladen werden:", conditionMessage(e)),
          type = "error", duration = NULL
        )
        NULL
      })
    })

    output$jahr_filter <- shiny$renderUI({
      d <- roh()
      shiny$req(d)
      jahre <- sort(unique(d$jahr))
      shiny$checkboxGroupInput(
        session$ns("jahre"), "Jahre", choices = jahre, selected = jahre,
        inline = TRUE
      )
    })

    output$gruppen_filter <- shiny$renderUI({
      d <- roh()
      shiny$req(d)
      gruppen <- sort(unique(d$gruppe))
      shiny$selectizeInput(
        session$ns("gruppen"), "Warengruppen", choices = gruppen,
        selected = gruppen, multiple = TRUE,
        options = list(plugins = list("remove_button"))
      )
    })

    daten <- shiny$reactive({
      shiny$req(angemeldet())
      d <- roh()
      shiny$req(d, input$jahre, input$gruppen)
      d <- d[d$jahr %in% as.integer(input$jahre) & d$gruppe %in% input$gruppen, ]
      if (!isTRUE(input$sammel)) {
        d <- d[!d$sammelposten, ]
      }
      shiny$validate(shiny$need(
        nrow(d) > 0, "Für diese Filterkombination gibt es keine Daten."
      ))
      d
    })

    output$datenstand <- shiny$renderUI({
      d <- roh()
      shiny$req(d)
      shiny$tagList(
        shiny$div(shiny$strong("Datenbasis")),
        shiny$div(sprintf("%d Jahre · %d Artikel · %d Buchungszeilen",
                          length(unique(d$jahr)), length(unique(d$artikel)),
                          nrow(d)))
      )
    })

    overview$server("overview", daten)
    preise$server("preise", daten)
    struktur$server("struktur", daten)
    preisindex$server("preisindex", daten)
    elastizitaet$server("elastizitaet", daten)
    explorer$server("explorer", daten)
  })
}

# Navigation samt Sidebar. Wird erst nach der Anmeldung erzeugt.
dashboard_ui <- function(ns) {
  navset_bar(
    id = ns("nav"),
    title = shiny$div(
      class = "brand",
      shiny$span(class = "brand__mark", bs_icon("hexagon-fill")),
      shiny$div(
        shiny$div(class = "brand__name", "Demo-Restaurant"),
        shiny$div(class = "brand__sub", "Preis- & Mengen-Cockpit")
      )
    ),
    fillable = FALSE,
    sidebar = sidebar(
      width = 290,
      class = "vk-sidebar",
      shiny$div(class = "sidebar-title", "Filter"),
      shiny$uiOutput(ns("jahr_filter")),
      shiny$uiOutput(ns("gruppen_filter")),
      shiny$checkboxInput(
        ns("sammel"),
        shiny$span("Sammelposten einbeziehen"),
        value = FALSE
      ),
      shiny$div(
        class = "sidebar-note",
        shiny$HTML(paste(
          "Sammelposten sind Buchungen wie <em>KÜCHE</em> oder <em>WEIN</em>,",
          "unter denen mehrere Produkte zusammengefasst wurden.",
          "Ihr Einzelpreis ist ein Mischpreis und verzerrt Preisvergleiche."
        ))
      ),
      shiny$uiOutput(ns("datenstand"), class = "sidebar-foot")
    ),
    nav_panel("Überblick", icon = bs_icon("speedometer2"),
              overview$ui(ns("overview"))),
    nav_panel("Preisentwicklung", icon = bs_icon("graph-up-arrow"),
              preise$ui(ns("preise"))),
    nav_panel("Sortiment", icon = bs_icon("grid-1x2"),
              struktur$ui(ns("struktur"))),
    nav_panel("Preisindex", icon = bs_icon("bar-chart-steps"),
              preisindex$ui(ns("preisindex"))),
    nav_panel("Preis & Menge", icon = bs_icon("bullseye"),
              elastizitaet$ui(ns("elastizitaet"))),
    nav_panel("Daten", icon = bs_icon("table"), explorer$ui(ns("explorer"))),
    nav_spacer()
  )
}
