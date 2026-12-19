##  Einlesen und Harmonisieren der VkArtikel-Jahresexporte.
##
##  Die Jahrgaenge 2022/2023 haben ein schmales Spaltenlayout, 2024/2025 ein
##  breites. Gemeinsam sind nr, bezeichnung, grp_a, mwst, menge, einzelpreis
##  und summe -- genau darauf wird reduziert. Ergebnis ist ein langer,
##  tidy Datensatz mit einer Zeile je Artikel / Jahr / Preispunkt.

box::use(
  box[modul_pfad = file],
  config[config_get = get],
  stats[aggregate],
  utils[read.csv2],
)

# Spalten, die in jedem Jahrgang vorhanden sind.
spalten <- c("nr", "bezeichnung", "grp_a", "mwst", "menge", "einzelpreis",
             "summe")

# Artikelnummern, unter denen Sammelbuchungen laufen (z. B. "KUECHE", "WEIN").
sammel_nr <- 981:1000

# Whitespace vereinheitlichen -- 2022 enthaelt "Menue " mit Trailing Space.
normalize_text <- function(x) {
  gsub("\\s+", " ", trimws(as.character(x)))
}

# Jahr aus dem Dateinamen ziehen (Vk_Artikel2022.csv und VkArtikel_2025.csv).
extract_jahr <- function(pfad) {
  as.integer(sub("^.*?(\\d{4})\\.csv$", "\\1", basename(pfad)))
}

# Sammelposten fassen mehrere Produkte unter einem Namen zusammen; ihr
# "Einzelpreis" ist ein Mischpreis und fuer Preisvergleiche unbrauchbar.
# Erkennungsregel: Nummer im Sammelbereich UND durchgaengig Grossschreibung.
ist_sammelposten <- function(nr, artikel) {
  nr %in% sammel_nr & !grepl("[a-zäöüß]", artikel)
}

read_jahr_datei <- function(pfad) {
  df <- read.csv2(pfad, fileEncoding = "latin1", stringsAsFactors = FALSE)
  fehlend <- setdiff(spalten, names(df))
  if (length(fehlend) > 0) {
    stop(sprintf("In '%s' fehlen die Spalten: %s", basename(pfad),
                 paste(fehlend, collapse = ", ")))
  }
  artikel <- normalize_text(df$bezeichnung)
  data.frame(
    jahr = extract_jahr(pfad),
    nr = as.integer(df$nr),
    artikel = artikel,
    gruppe = normalize_text(df$grp_a),
    mwst = as.numeric(df$mwst),
    menge = as.numeric(df$menge),
    preis = as.numeric(df$einzelpreis),
    umsatz = as.numeric(df$summe),
    sammelposten = ist_sammelposten(as.integer(df$nr), artikel),
    stringsAsFactors = FALSE
  )
}

# Ein Artikel kann in einzelnen Jahren einer anderen Warengruppe zugeordnet
# sein (z. B. "Macchiato"). Wir vereinheitlichen auf die umsatzstaerkste.
dominante_gruppe <- function(raw) {
  agg <- aggregate(list(umsatz = raw$umsatz),
                   by = list(artikel = raw$artikel, gruppe = raw$gruppe),
                   FUN = sum)
  agg <- agg[order(agg$artikel, -agg$umsatz), ]
  eindeutig <- agg[!duplicated(agg$artikel), ]
  eindeutig$gruppe[match(raw$artikel, eindeutig$artikel)]
}

#' Verzeichnis mit den VkArtikel-CSVs.
#'
#' Wird aus `config.yml` gelesen (Schluessel `data_dir`), mit Fallback auf den
#' Standardpfad im Repository. Relative Angaben beziehen sich immer auf das
#' App-Root, nicht auf das aktuelle Arbeitsverzeichnis -- so funktioniert der
#' Pfad auch aus `tests/testthat` heraus.
#' @export
data_dir <- function() {
  wurzel <- app_root()
  aus_config <- tryCatch(
    config_get("data_dir", file = file.path(wurzel, "config.yml")),
    error = function(e) NULL
  )
  if (is.null(aus_config) || !nzchar(aus_config)) {
    aus_config <- "../../../Daten/VkArtikel"
  }
  if (grepl("^([A-Za-z]:|/|\\\\)", aus_config)) {
    return(aus_config)
  }
  normalizePath(file.path(wurzel, aus_config), winslash = "/",
                mustWork = FALSE)
}

# Vom Modulverzeichnis app/logic zwei Ebenen hoch zum App-Root.
app_root <- function() {
  dirname(dirname(modul_pfad()))
}

#' Alle Jahres-CSVs einlesen und zu einem langen Datensatz zusammenfuehren.
#'
#' @param dir Verzeichnis mit den CSV-Dateien.
#' @return data.frame mit jahr, nr, artikel, gruppe, mwst, menge, preis,
#'   umsatz, sammelposten.
#' @export
load_raw <- function(dir = data_dir()) {
  dateien <- list.files(dir, pattern = "\\.csv$", full.names = TRUE)
  if (length(dateien) == 0) {
    stop(sprintf("Keine CSV-Dateien in '%s' gefunden.", dir))
  }
  raw <- do.call(rbind, lapply(dateien, read_jahr_datei))
  if (anyNA(raw$jahr)) {
    stop("Aus mindestens einem Dateinamen liess sich kein Jahr ableiten.")
  }
  # Preis 0 sind Speiseaenderungen ohne Aufschlag, keine verkauften Artikel.
  raw <- raw[raw$preis != 0 & raw$menge != 0, ]
  raw$gruppe <- dominante_gruppe(raw)
  raw <- raw[order(raw$jahr, raw$gruppe, raw$artikel), ]
  rownames(raw) <- NULL
  raw
}

cache <- new.env(parent = emptyenv())

#' Einmalig eingelesener Gesamtdatensatz (Cache fuer die Laufzeit der App).
#' @export
vk_daten <- function() {
  if (is.null(cache$raw)) {
    cache$raw <- load_raw()
  }
  cache$raw
}
