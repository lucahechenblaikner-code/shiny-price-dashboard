##  Passwortschutz fuer das Dashboard.
##
##  Das Passwort steht nie im Code und nie im Repository. Hinterlegt wird nur
##  ein abgeleiteter Hash in der Umgebungsvariable VK_APP_HASH, im Format
##
##      runden$salt_hex$hash_hex
##
##  Erzeugt wird dieser Wert einmalig lokal mit `hash_erzeugen()`.
##
##  Wichtig: fehlt VK_APP_HASH, bleibt die App gesperrt (fail closed). Ein
##  Konfigurationsfehler darf niemals dazu fuehren, dass die Daten offen sind.

box::use(
  box[modul_pfad = file],
  openssl[bcrypt_pbkdf, rand_bytes],
)

# Kosten der Schluesselableitung -- rund 0,25 s je Versuch. Das bremst
# Brute-Force spuerbar, ohne beim normalen Anmelden zu stoeren.
standard_runden <- 64L

# Ab so vielen Fehlversuchen wird gesperrt; Sperrdauer verdoppelt sich danach.
max_versuche <- 5L
basis_sperre <- 30

# Mindestlaenge beim Erzeugen eines Hashes. Zusammen mit der teuren
# Ableitung und der Sperre nach Fehlversuchen reichen 10 Zeichen aus
# Gross-, Kleinbuchstaben, Ziffern und Sonderzeichen fuer diesen Zweck.
min_laenge <- 10L

# R liest `.Renviron` nur einmal beim Start eines Prozesses -- und nur im
# Verzeichnis, in dem der Prozess startet. Beginnt die Session woanders und
# wird die App erst danach geoeffnet (RStudio-Projekt im Repo-Wurzelverzeichnis,
# `shiny::runApp("Pfad/zur/App")`, ein Background Job), oder wurde `.Renviron`
# nach dem Sessionstart angelegt, ist VK_APP_HASH leer -- und die App sperrt
# sich aus, ohne dass etwas falsch konfiguriert waere. Deshalb zieht das Modul
# die Datei aus dem App-Root beim Laden notfalls selbst nach.
#
# Das weicht Fail closed nicht auf: gelesen wird genau die Datei, die R beim
# Start selbst gelesen haette. Fehlt sie -- auf Connect Cloud etwa geht sie
# per `.rscignore` gar nicht mit --, bleibt es beim Secret der Plattform.
lokale_env_datei <- function() {
  file.path(dirname(dirname(modul_pfad())), ".Renviron")
}

renviron_nachziehen <- function() {
  if (nzchar(Sys.getenv("VK_APP_HASH"))) {
    return(invisible(FALSE))
  }
  datei <- lokale_env_datei()
  if (!file.exists(datei)) {
    return(invisible(FALSE))
  }
  readRenviron(datei)
  invisible(TRUE)
}

renviron_nachziehen()

raw_zu_hex <- function(x) {
  paste(sprintf("%02x", as.integer(x)), collapse = "")
}

hex_zu_raw <- function(x) {
  paare <- substring(x, seq(1, nchar(x), 2), seq(2, nchar(x), 2))
  as.raw(strtoi(paare, 16L))
}

ableiten <- function(passwort, salt, runden) {
  raw_zu_hex(bcrypt_pbkdf(passwort, salt, rounds = runden, size = 32L))
}

# Vergleich mit konstanter Laufzeit: bricht nicht beim ersten abweichenden
# Zeichen ab und verraet damit nichts ueber die Laenge des richtigen Praefixes.
gleich_konstant <- function(a, b) {
  if (!is.character(a) || !is.character(b) || nchar(a) != nchar(b)) {
    return(FALSE)
  }
  sum(bitwXor(utf8ToInt(a), utf8ToInt(b))) == 0
}

#' Hinterlegter Hash aus der Umgebung.
#' @export
konfigurierter_hash <- function() {
  Sys.getenv("VK_APP_HASH", "")
}

#' Hash-Zeichenkette fuer ein Passwort erzeugen.
#'
#' Einmalig lokal ausfuehren, das Ergebnis als Secret hinterlegen -- lokal in
#' `.Renviron`, auf Connect Cloud als Variable `VK_APP_HASH`.
#'
#' @param passwort Klartextpasswort, mindestens `min_laenge` Zeichen.
#' @param runden Kostenparameter der Schluesselableitung.
#' @return Zeichenkette "runden$salt$hash".
#' @export
hash_erzeugen <- function(passwort, runden = standard_runden) {
  if (!is.character(passwort) || length(passwort) != 1 ||
        nchar(passwort) < min_laenge) {
    stop(sprintf(
      "Das Passwort muss eine Zeichenkette mit mindestens %d Zeichen sein.",
      min_laenge
    ))
  }
  salt <- rand_bytes(16)
  paste(runden, raw_zu_hex(salt), ableiten(passwort, salt, runden), sep = "$")
}

#' Passwort gegen einen hinterlegten Hash pruefen.
#'
#' @param passwort Eingegebenes Klartextpasswort.
#' @param hash Hinterlegter Hash im Format "runden$salt$hash".
#' @export
passwort_korrekt <- function(passwort, hash = konfigurierter_hash()) {
  if (!is.character(hash) || length(hash) != 1 || !nzchar(hash)) {
    return(FALSE)
  }
  teile <- strsplit(hash, "$", fixed = TRUE)[[1]]
  if (length(teile) != 3) {
    return(FALSE)
  }
  runden <- suppressWarnings(as.integer(teile[1]))
  if (is.na(runden) || runden < 1) {
    return(FALSE)
  }
  ist <- tryCatch(ableiten(passwort, hex_zu_raw(teile[2]), runden),
                  error = function(e) "")
  gleich_konstant(ist, teile[3])
}

# Fehlversuche werden pro R-Prozess gezaehlt, nicht pro Session -- sonst
# koennte man die Sperre durch einen Reload umgehen.
zustand <- new.env(parent = emptyenv())
zustand$fehlversuche <- 0L
zustand$gesperrt_bis <- 0

#' Anmeldeversuch mit Sperre nach wiederholten Fehlversuchen.
#'
#' @param passwort Eingegebenes Klartextpasswort.
#' @return Liste mit `ok` (logisch) und `meldung` (Text fuer die Oberflaeche).
#' @export
anmeldung_pruefen <- function(passwort) {
  jetzt <- as.numeric(Sys.time())
  rest <- zustand$gesperrt_bis - jetzt
  if (rest > 0) {
    return(list(ok = FALSE, meldung = sperrtext(rest)))
  }
  if (!nzchar(konfigurierter_hash())) {
    return(list(ok = FALSE, meldung = paste(
      "Es ist kein Passwort hinterlegt (VK_APP_HASH fehlt).",
      "Die App bleibt gesperrt, bis das Secret gesetzt ist."
    )))
  }
  if (is.null(passwort) || !nzchar(passwort)) {
    return(list(ok = FALSE, meldung = "Bitte Passwort eingeben."))
  }
  if (passwort_korrekt(passwort)) {
    zaehler_zuruecksetzen()
    return(list(ok = TRUE, meldung = ""))
  }
  zustand$fehlversuche <- zustand$fehlversuche + 1L
  if (zustand$fehlversuche >= max_versuche) {
    ueberzaehlig <- zustand$fehlversuche - max_versuche
    dauer <- basis_sperre * 2^min(ueberzaehlig, 5L)
    zustand$gesperrt_bis <- jetzt + dauer
    return(list(ok = FALSE, meldung = sperrtext(dauer)))
  }
  list(ok = FALSE, meldung = "Passwort falsch.")
}

sperrtext <- function(sekunden) {
  sprintf("Zu viele Fehlversuche. Bitte %d Sekunden warten.",
          as.integer(ceiling(sekunden)))
}

#' Fehlversuchszaehler und Sperre zuruecksetzen.
#' @export
zaehler_zuruecksetzen <- function() {
  zustand$fehlversuche <- 0L
  zustand$gesperrt_bis <- 0
  invisible(NULL)
}
