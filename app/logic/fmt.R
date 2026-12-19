##  Einheitliche Zahlenformatierung im deutschen Format.

#' Betrag in Euro, z. B. "297.057 EUR" bzw. "28,52 EUR".
#' @export
eur <- function(x, digits = 0) {
  ifelse(is.na(x), "–", paste0(zahl(x, digits), " €"))
}

#' Zahl mit Tausenderpunkt und Dezimalkomma.
#' @export
zahl <- function(x, digits = 0) {
  ifelse(is.na(x), "–",
         formatC(x, format = "f", digits = digits, big.mark = ".",
                 decimal.mark = ","))
}

#' Kompakte Zahl fuer Kacheln: 1.234 -> "1,2 Tsd.", 297057 -> "297,1 Tsd."
#' @export
kompakt <- function(x, digits = 1) {
  ifelse(
    is.na(x), "–",
    ifelse(abs(x) >= 1e6, paste0(zahl(x / 1e6, digits), " Mio."),
           ifelse(abs(x) >= 1e4, paste0(zahl(x / 1e3, digits), " Tsd."),
                  zahl(x, 0)))
  )
}

#' Anteil in Prozent, z. B. "+4,2 %".
#' @export
prozent <- function(x, digits = 1, vorzeichen = FALSE) {
  wert <- zahl(x * 100, digits)
  if (vorzeichen) {
    wert <- ifelse(is.na(x) | x < 0, wert, paste0("+", wert))
  }
  ifelse(is.na(x), "–", paste0(wert, " %"))
}

#' CSS-Klasse fuer Veraenderungen: positiv / negativ / neutral.
#' @export
delta_klasse <- function(x, invers = FALSE) {
  if (is.na(x) || x == 0) {
    return("delta delta--neutral")
  }
  gut <- if (invers) x < 0 else x > 0
  if (gut) "delta delta--up" else "delta delta--down"
}

#' Pfeilsymbol passend zur Veraenderung.
#' @export
delta_pfeil <- function(x) {
  if (is.na(x) || x == 0) {
    return("→")
  }
  if (x > 0) "▲" else "▼"
}
