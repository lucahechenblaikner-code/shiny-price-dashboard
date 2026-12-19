##  Kleine, wiederverwendbare UI-Bausteine (KPI-Kacheln, Inline-Sparklines,
##  Sektionsueberschriften). Bewusst ohne zusaetzliche Abhaengigkeiten:
##  die Sparkline wird als reines SVG erzeugt.

box::use(
  htmltools[HTML, div, span, tagList, tags],
)

box::use(
  app/logic/fmt,
)

#' Inline-Sparkline als SVG.
#'
#' @param werte Numerischer Vektor (mindestens 2 Werte).
#' @param farbe Linienfarbe.
#' @export
sparkline <- function(werte, farbe = "#e0b15a", breite = 132, hoehe = 34) {
  werte <- werte[!is.na(werte)]
  if (length(werte) < 2) {
    return(NULL)
  }
  pad <- 3
  spanne <- range(werte)
  hub <- if (diff(spanne) == 0) 1 else diff(spanne)
  x <- seq(pad, breite - pad, length.out = length(werte))
  y <- hoehe - pad - (werte - spanne[1]) / hub * (hoehe - 2 * pad)
  punkte <- paste(sprintf("%.1f,%.1f", x, y), collapse = " ")
  flaeche <- sprintf("%s %.1f,%.1f %.1f,%.1f", punkte, x[length(x)], hoehe,
                     x[1], hoehe)
  id <- paste0("sg", sample.int(1e6, 1))
  HTML(sprintf(
    '<svg class="spark" viewBox="0 0 %d %d" width="%d" height="%d"
          preserveAspectRatio="none" aria-hidden="true">
       <defs><linearGradient id="%s" x1="0" x2="0" y1="0" y2="1">
         <stop offset="0%%" stop-color="%s" stop-opacity="0.35"/>
         <stop offset="100%%" stop-color="%s" stop-opacity="0"/>
       </linearGradient></defs>
       <polygon points="%s" fill="url(#%s)"/>
       <polyline points="%s" fill="none" stroke="%s" stroke-width="2"
                 stroke-linecap="round" stroke-linejoin="round"/>
       <circle cx="%.1f" cy="%.1f" r="3" fill="%s"/>
     </svg>',
    breite, hoehe, breite, hoehe, id, farbe, farbe, flaeche, id, punkte,
    farbe, x[length(x)], y[length(y)], farbe
  ))
}

#' KPI-Kachel mit Wert, Veraenderung und Sparkline.
#'
#' @param titel Beschriftung.
#' @param wert Bereits formatierter Hauptwert.
#' @param delta Relative Veraenderung zum Vorjahr (Anteil, z. B. 0.042).
#' @param verlauf Numerischer Vektor fuer die Sparkline.
#' @param hinweis Zusatzzeile unter dem Wert.
#' @param invers TRUE, wenn ein Rueckgang positiv zu werten ist.
#' @export
kpi_card <- function(titel, wert, delta = NA_real_, verlauf = NULL,
                     hinweis = NULL, farbe = "#e0b15a", invers = FALSE) {
  div(
    class = "kpi",
    div(class = "kpi__head", span(class = "kpi__title", titel)),
    div(class = "kpi__value", wert),
    div(
      class = "kpi__foot",
      span(
        class = fmt$delta_klasse(delta, invers),
        paste(fmt$delta_pfeil(delta), fmt$prozent(abs(delta), 1))
      ),
      span(class = "kpi__hint", hinweis)
    ),
    div(class = "kpi__spark", sparkline(verlauf, farbe))
  )
}

#' Ueberschrift mit Erklaertext ueber einem Chart-Block.
#' @export
block_titel <- function(titel, erklaerung = NULL) {
  tagList(
    div(class = "block-title", titel),
    if (!is.null(erklaerung)) div(class = "block-sub", erklaerung)
  )
}

#' Hinweisbox fuer methodische Erlaeuterungen.
#' @export
methoden_box <- function(...) {
  div(class = "method", tags$strong("Methodik "), ...)
}
