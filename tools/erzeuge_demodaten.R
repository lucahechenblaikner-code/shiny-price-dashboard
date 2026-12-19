##  Synthetische VkArtikel-Jahresexporte fuer das Preis-Dashboard.
##
##  Erzeugt vier CSVs im Format der echten Kassenexporte: gleiche Spalten,
##  gleiches Zahlenformat, gleiche Eigenheiten -- schmales Layout 2022/2023,
##  breites Layout 2024/2025, Zeichensatz latin1, Dezimalkomma, CRLF.
##  Der Inhalt ist frei erfunden: fiktive Speisekarte mit von Hand gesetzten
##  Preisen, Mengen und Preispfade aus der Simulation unten. Kein einziger
##  Wert stammt aus dem echten Datensatz.
##
##  Aufruf:  Rscript erzeuge_demodaten.R [ausgabeordner]
##  Die Datei ist UTF-8 kodiert (R >= 4.2 liest das auf Windows nativ).
##
##  Was die Simulation bewusst erzeugt, damit jeder Tab des Dashboards etwas
##  zu zeigen hat:
##    * Preisauftrieb mit Streuung        -> Preisentwicklung, Preisindex
##    * Mengen, die auf ueberdurchschnittliche Preiserhoehungen reagieren
##      (im Modell -0,8; das Dashboard schaetzt daraus je nach Jahrespaar
##      -0,4 bis -0,9, weil der ausgewiesene Jahrespreis ein Mengenmittel
##      ist und diese Messungenauigkeit die Schaetzung Richtung null zieht)
##                                        -> Tab "Preis & Menge"
##    * Zu- und Abgaenge im Sortiment     -> Sortimentsdynamik, Umsatzbruecke
##    * stark schiefe Umsatzverteilung    -> ABC-/Pareto-Analyse
##    * Sammelposten in 981-1000 mit Mischpreisen -> Sammelposten-Filter
##    * Nullpreiszeilen (Aenderungswuensche), die die App wegfiltert

set.seed(20260819)

args <- commandArgs(trailingOnly = TRUE)
ausgabe <- if (length(args) > 0) args[1] else "."
dir.create(ausgabe, showWarnings = FALSE, recursive = TRUE)

jahre <- 2022:2025

# =========================================================== 1. Speisekarte
#
# Je Warengruppe: Gruppennummer, Nummernblock, Steuersatz, Zielumsatz im
# Basisjahr 2022 und die Karte selbst als "Artikel = Preis".
# Oesterreich: Speisen 10 %, Getraenke 20 %, Gutscheine 0 %.
# Die Preise sind von Hand gesetzt, nicht gezogen -- gezogene Preise ergeben
# Unsinn wie ein Kinderschnitzel um 22 Euro.

karte <- list(
  list(gnr = 1, gruppe = "Vorspeisen & Suppen", block = 100, mwst = 10,
       umsatz = 32000, preise = c(
    "Frittatensuppe" = 4.20, "Leberknödelsuppe" = 4.60,
    "Rindsuppe mit Nudeln" = 4.20, "Rindsuppe mit Ei" = 4.40,
    "Gulaschsuppe klein" = 5.90, "Gulaschsuppe groß" = 8.90,
    "Knoblauchcremesuppe" = 5.20, "Kürbiscremesuppe" = 5.40,
    "Tomatensuppe" = 4.90, "Bärlauchsuppe" = 5.20,
    "Speckknödelsuppe" = 5.60, "Grießnockerlsuppe" = 4.40,
    "Käsesuppe" = 5.40, "Brotsuppe" = 4.80, "Rindfleischsalat" = 9.80,
    "Vitello Tonnato" = 12.50, "Carpaccio vom Rind" = 12.90,
    "Räucherforelle" = 11.50, "Speckplatte klein" = 9.50,
    "Speckplatte groß" = 15.90, "Käseteller" = 10.90, "Bruschetta" = 6.50,
    "Blattsalat klein" = 3.90, "Blattsalat groß" = 6.90)),

  list(gnr = 2, gruppe = "Hauptspeisen", block = 200, mwst = 10,
       umsatz = 125000, preise = c(
    "Wiener Schnitzel vom Schwein" = 14.90,
    "Wiener Schnitzel vom Kalb" = 22.90, "Cordon Bleu" = 16.90,
    "Backhendl" = 15.50, "Schweinsbraten" = 13.90,
    "Zwiebelrostbraten" = 21.50, "Rindsgulasch" = 14.50,
    "Tiroler Gröstl" = 13.90, "Kaspressknödel" = 11.50,
    "Spinatknödel" = 11.90, "Käsespätzle" = 12.50, "Schlutzkrapfen" = 12.90,
    "Bauernpfandl" = 14.90, "Forelle Müllerin" = 17.90,
    "Saibling gebraten" = 19.50, "Rindsroulade" = 16.50,
    "Kalbsrahmbeuschel" = 13.50, "Gebackener Emmentaler" = 11.90,
    "Bratwurst mit Sauerkraut" = 10.50, "Frankfurter mit Senf" = 5.20,
    "Leberkäse mit Spiegelei" = 9.90, "Schweinsmedaillons" = 19.90,
    "Hirschragout" = 19.50, "Rehrücken" = 25.90, "Gamsgulasch" = 18.90,
    "Putenschnitzel" = 14.50, "Hendlbrust gegrillt" = 15.90,
    "Spareribs" = 17.50, "Burger klassisch" = 13.90,
    "Burger mit Speck" = 15.50, "Cheeseburger" = 14.50,
    "Pommes-Teller" = 6.90, "Spaghetti Bolognese" = 11.90,
    "Spaghetti Carbonara" = 12.50, "Penne Arrabbiata" = 10.90,
    "Lasagne" = 12.90, "Risotto mit Steinpilzen" = 14.90,
    "Gemüseteller" = 11.50, "Vegetarische Pfanne" = 12.50,
    "Falafelteller" = 11.90, "Bauernsalat mit Hendl" = 13.50,
    "Caesar Salad" = 12.90, "Nudelsalat mit Schinken" = 9.90,
    "Wiener Würstel" = 5.50, "Debreziner" = 5.80, "Käsekrainer" = 6.20,
    "Schnitzelsemmel" = 7.50, "Toast Schinken-Käse" = 6.50,
    "Omelette mit Speck" = 8.90, "Bauernomelette" = 9.50,
    "Eierspeise mit Speck" = 8.50, "Frühstücksteller klein" = 8.90,
    "Frühstücksteller groß" = 13.50, "Wildbratwurst" = 11.50,
    "Krautfleckerl" = 9.90, "Tagesteller Montag" = 10.90,
    "Tagesteller Dienstag" = 10.90, "Tagesteller Mittwoch" = 10.90,
    "Tagesteller Donnerstag" = 10.90, "Tagesteller Freitag" = 11.50,
    "Kinderschnitzel" = 7.90, "Kinderspaghetti" = 6.50)),

  list(gnr = 3, gruppe = "Desserts", block = 300, mwst = 10,
       umsatz = 18000, preise = c(
    "Kaiserschmarrn klein" = 7.90, "Kaiserschmarrn groß" = 11.50,
    "Apfelstrudel" = 4.90, "Topfenstrudel" = 5.20, "Marillenknödel" = 7.50,
    "Germknödel" = 7.90, "Palatschinken Marmelade" = 5.50,
    "Palatschinken Nuss" = 6.20, "Schokokuchen" = 4.80, "Tiramisu" = 5.50,
    "Panna Cotta" = 5.20, "Mohr im Hemd" = 6.90,
    "Eisbecher Vanille" = 5.90, "Eisbecher Schoko" = 6.20,
    "Eiskaffee groß" = 6.50, "Sachertorte" = 4.90, "Buchteln" = 6.50,
    "Topfenknödel" = 7.20)),

  list(gnr = 4, gruppe = "Snacks & Beilagen", block = 350, mwst = 10,
       umsatz = 11000, preise = c(
    "Pommes frites" = 3.90, "Kroketten" = 3.90, "Bratkartoffeln" = 4.20,
    "Petersilkartoffeln" = 3.50, "Reis" = 3.20, "Semmelknödel" = 3.50,
    "Serviettenknödel" = 3.50, "Spätzle" = 3.80, "Gemüsebeilage" = 4.20,
    "Krautsalat" = 3.20, "Gurkensalat" = 3.40, "Kartoffelsalat" = 3.60,
    "Preiselbeeren" = 1.20, "Sauce Tartare" = 1.20, "Ketchup" = 0.90,
    "Mayonnaise" = 0.90, "Extra Semmel" = 1.20, "Brotkorb" = 2.90,
    "Butter" = 1.10, "Aufschnitt klein" = 5.90, "Salzstangerl" = 1.20,
    "Nussbrot" = 2.20)),

  list(gnr = 5, gruppe = "Bier", block = 400, mwst = 20,
       umsatz = 58000, preise = c(
    "Märzen 0,3 l" = 3.20, "Märzen 0,5 l" = 4.40, "Märzen 1,0 l" = 8.20,
    "Pils 0,3 l" = 3.30, "Pils 0,5 l" = 4.50, "Weizen 0,3 l" = 3.40,
    "Weizen 0,5 l" = 4.60, "Weizen dunkel 0,5 l" = 4.70,
    "Radler 0,3 l" = 3.10, "Radler 0,5 l" = 4.20, "Zwickl 0,5 l" = 4.80,
    "Bockbier 0,3 l" = 3.90, "Kellerbier 0,5 l" = 4.90,
    "Alkoholfreies Bier 0,33 l" = 3.60, "Weizen alkoholfrei 0,5 l" = 4.50,
    "Flaschenbier 0,33 l" = 3.80, "Zitronenradler 0,5 l" = 4.30,
    "Almradler 0,33 l" = 3.60, "Festbier 0,5 l" = 4.90,
    "Schnitt 0,2 l" = 2.60, "Pfiff 0,2 l" = 2.60, "Seidl 0,3 l" = 3.20,
    "Krügerl 0,5 l" = 4.40, "Maß 1,0 l" = 8.40,
    "Bierprobe 3x0,2 l" = 7.50, "Hausbier 0,5 l" = 4.60)),

  list(gnr = 6, gruppe = "Wein & Sekt", block = 450, mwst = 20,
       umsatz = 40000, preise = c(
    "Grüner Veltliner 1/8" = 3.20, "Grüner Veltliner 1/4" = 5.80,
    "Grüner Veltliner 0,75 l" = 21.50, "Riesling 1/8" = 3.40,
    "Riesling 1/4" = 6.20, "Riesling 0,75 l" = 24.50,
    "Welschriesling 1/8" = 3.10, "Welschriesling 1/4" = 5.60,
    "Chardonnay 1/8" = 3.60, "Chardonnay 0,75 l" = 26.50,
    "Sauvignon Blanc 1/8" = 3.90, "Sauvignon Blanc 0,75 l" = 28.90,
    "Weißburgunder 1/8" = 3.50, "Weißburgunder 1/4" = 6.40,
    "Muskateller 1/8" = 3.60, "Muskateller 0,75 l" = 25.50,
    "Zweigelt 1/8" = 3.30, "Zweigelt 1/4" = 6.00,
    "Zweigelt 0,75 l" = 22.90, "Blaufränkisch 1/8" = 3.60,
    "Blaufränkisch 0,75 l" = 26.90, "St. Laurent 1/8" = 3.80,
    "Merlot 1/8" = 3.70, "Merlot 0,75 l" = 27.50, "Cuvée rot 1/8" = 4.20,
    "Cuvée rot 0,75 l" = 32.50, "Spätburgunder 0,75 l" = 38.50,
    "Rosé 1/8" = 3.30, "Rosé 0,75 l" = 22.50,
    "Weißer Spritzer 1/4" = 3.20, "Roter Spritzer 1/4" = 3.30,
    "Weißer Spritzer 1/2" = 5.40, "Sturm 1/4" = 3.90, "Hugo 0,2 l" = 5.50,
    "Aperol Spritz 0,2 l" = 5.90, "Prosecco 0,1 l" = 4.20,
    "Prosecco 0,75 l" = 24.90, "Sekt 0,1 l" = 3.90, "Sekt 0,75 l" = 26.50,
    "Champagner 0,75 l" = 138.00, "Glühwein 0,2 l" = 4.20,
    "Glühwein weiß 0,2 l" = 4.20, "Punsch 0,2 l" = 4.40,
    "Kinderpunsch 0,2 l" = 3.20)),

  list(gnr = 7, gruppe = "Spirituosen", block = 500, mwst = 20,
       umsatz = 20000, preise = c(
    "Obstler 2 cl" = 3.20, "Obstler 4 cl" = 5.60, "Zirbenschnaps 2 cl" = 3.40,
    "Zirbenschnaps 4 cl" = 5.90, "Marillenbrand 2 cl" = 3.80,
    "Williamsbirne 2 cl" = 3.60, "Vogelbeere 2 cl" = 4.20,
    "Enzian 2 cl" = 4.40, "Kräuterlikör 2 cl" = 3.00,
    "Magenbitter 2 cl" = 3.00, "Ramazzotti 4 cl" = 4.60,
    "Averna 4 cl" = 4.60, "Fernet 2 cl" = 3.20, "Wodka 4 cl" = 4.80,
    "Gin 4 cl" = 5.20, "Gin Tonic" = 8.50, "Whiskey 4 cl" = 5.80,
    "Whiskey Cola" = 8.90, "Rum 4 cl" = 5.20, "Rum Cola" = 8.50,
    "Bacardi Cola" = 8.50, "Tequila 2 cl" = 3.60, "Baileys 4 cl" = 4.60,
    "Eierlikör 4 cl" = 4.20, "Amaretto 4 cl" = 4.40, "Sambuca 2 cl" = 3.40,
    "Grappa 2 cl" = 3.80, "Cognac 4 cl" = 6.90, "Weinbrand 4 cl" = 5.20,
    "Schnapsprobe 5x2 cl" = 12.50, "Longdrink Standard" = 8.20,
    "Cocktail des Hauses" = 9.80, "Caipirinha" = 9.50, "Mojito" = 9.50)),

  list(gnr = 8, gruppe = "Alkoholfreie Getränke", block = 600, mwst = 20,
       umsatz = 33000, preise = c(
    "Mineralwasser 0,25 l" = 2.40, "Mineralwasser 0,5 l" = 3.60,
    "Mineralwasser 1,0 l" = 6.20, "Cola 0,25 l" = 2.80,
    "Cola 0,33 l" = 3.40, "Cola 0,5 l" = 4.40, "Cola light 0,33 l" = 3.40,
    "Fanta 0,25 l" = 2.80, "Fanta 0,33 l" = 3.40, "Sprite 0,33 l" = 3.40,
    "Almdudler 0,25 l" = 2.80, "Almdudler 0,33 l" = 3.40,
    "Almdudler 0,5 l" = 4.40, "Apfelsaft 0,25 l" = 2.90,
    "Apfelsaft gespritzt 0,25 l" = 2.60, "Apfelsaft gespritzt 0,5 l" = 4.20,
    "Orangensaft 0,25 l" = 3.20, "Orangensaft 0,5 l" = 5.20,
    "Johannisbeersaft 0,25 l" = 3.00, "Traubensaft 0,25 l" = 3.00,
    "Holundersaft gespritzt 0,5 l" = 4.20, "Tomatensaft 0,2 l" = 3.20,
    "Eistee Pfirsich 0,33 l" = 3.40, "Eistee Zitrone 0,5 l" = 4.40,
    "Energydrink 0,25 l" = 4.20, "Bitter Lemon 0,2 l" = 3.20,
    "Tonic Water 0,2 l" = 3.20, "Ginger Ale 0,2 l" = 3.20,
    "Soda Zitrone 0,25 l" = 2.20, "Soda Zitrone 0,5 l" = 3.20,
    "Kracherl 0,33 l" = 3.20, "Sirupwasser 0,25 l" = 2.20,
    "Kindercocktail" = 3.80, "Molke 0,33 l" = 3.40,
    "Buttermilch 0,25 l" = 2.80, "Milch 0,25 l" = 2.40,
    "Kakao kalt 0,25 l" = 3.20, "Zitronenlimonade 0,5 l" = 4.40)),

  list(gnr = 9, gruppe = "Kaffee & Tee", block = 700, mwst = 20,
       umsatz = 22000, preise = c(
    "Kleiner Brauner" = 2.90, "Großer Brauner" = 4.20,
    "Kleiner Schwarzer" = 2.80, "Großer Schwarzer" = 4.10,
    "Verlängerter" = 3.20, "Melange" = 3.60, "Cappuccino" = 3.80,
    "Latte Macchiato" = 4.20, "Espresso" = 2.80,
    "Doppelter Espresso" = 4.20, "Espresso Macchiato" = 3.00,
    "Milchkaffee" = 3.90, "Eiskaffee klein" = 5.20,
    "Kaffee entkoffeiniert" = 3.20, "Häferlkaffee" = 3.40,
    "Tee Kräuter" = 3.20, "Tee Früchte" = 3.20, "Tee Pfefferminz" = 3.20,
    "Tee Schwarztee" = 3.20, "Heiße Schokolade" = 3.90))
)

# Preise auf gastronomieuebliche Endungen bringen: unter 8 Euro auf zehn
# Cent, darueber auf die naechste ,40- oder ,90-Stufe. Nearest, nicht
# abwaerts -- sonst frisst das Runden Jahr fuer Jahr die Preiserhoehung auf.
huebscher_preis <- function(p) {
  ifelse(p < 8, round(p * 10) / 10, round((p + 0.10) * 2) / 2 - 0.10)
}

# Zugpferde und Ladenhueter. Ohne diese Liste wuerde der Zufall entscheiden,
# was das meistverkaufte Gericht ist -- und dann steht im Dashboard das
# Bockbier vor dem Schnitzel. Alles, was hier nicht steht, bekommt 1.
beliebtheit <- c(
  "Wiener Schnitzel vom Schwein" = 9.0, "Schweinsbraten" = 4.0,
  "Tiroler Gröstl" = 3.5, "Käsespätzle" = 3.5, "Cordon Bleu" = 3.0,
  "Backhendl" = 2.6, "Rindsgulasch" = 2.4, "Kinderschnitzel" = 2.0,
  "Frittatensuppe" = 5.0, "Gulaschsuppe klein" = 3.0,
  "Rindsuppe mit Nudeln" = 2.6, "Blattsalat klein" = 2.0,
  "Kaiserschmarrn groß" = 4.0, "Apfelstrudel" = 4.0, "Germknödel" = 2.0,
  "Pommes frites" = 5.0, "Semmelknödel" = 2.4,
  "Märzen 0,5 l" = 10.0, "Märzen 0,3 l" = 4.0, "Radler 0,5 l" = 3.0,
  "Weizen 0,5 l" = 3.0, "Krügerl 0,5 l" = 2.6,
  "Kleiner Brauner" = 6.0, "Cappuccino" = 4.0, "Melange" = 3.0,
  "Verlängerter" = 2.4, "Mineralwasser 0,25 l" = 5.0, "Cola 0,33 l" = 4.0,
  "Almdudler 0,33 l" = 3.0, "Apfelsaft gespritzt 0,5 l" = 3.5,
  "Grüner Veltliner 1/8" = 4.5, "Zweigelt 1/8" = 3.0,
  "Weißer Spritzer 1/4" = 3.5, "Obstler 2 cl" = 3.5,
  "Zirbenschnaps 2 cl" = 2.4,
  # Saisonales und Seltenes
  "Bockbier 0,3 l" = 0.3, "Festbier 0,5 l" = 0.3, "Maß 1,0 l" = 0.3,
  "Bierprobe 3x0,2 l" = 0.3, "Champagner 0,75 l" = 0.2,
  "Spätburgunder 0,75 l" = 0.3, "Sturm 1/4" = 0.4, "Glühwein 0,2 l" = 0.6,
  "Glühwein weiß 0,2 l" = 0.4, "Punsch 0,2 l" = 0.5,
  "Kinderpunsch 0,2 l" = 0.4, "Gamsgulasch" = 0.4, "Rehrücken" = 0.5,
  "Wiener Schnitzel vom Kalb" = 0.5, "Schnapsprobe 5x2 cl" = 0.4
)

# Menge je Artikel: guenstige Artikel gehen oefter ueber die Theke (Exponent),
# Zugpferde zusaetzlich haeufiger, darauf lognormale Streuung. Die Streuung
# ist bewusst breit -- in einer echten Karte tragen wenige Artikel den
# Grossteil des Umsatzes, und genau das soll die ABC-Analyse zeigen.
# Zum Schluss wird die Gruppe auf ihren Zielumsatz skaliert.
mengen_ziehen <- function(namen, preise, zielumsatz) {
  bekannt <- namen %in% names(beliebtheit)
  gewicht <- unname(ifelse(bekannt, beliebtheit[namen], 1))
  # Bei den oben gesetzten Artikeln steht die Beliebtheit fest, der Zufall
  # darf sie nur leicht anschubsen -- sonst landet doch wieder der Zufall
  # an der Spitze der Umsatzliste. Der Rest streut breit.
  streuung <- ifelse(bekannt, 0.35, 0.8)
  roh <- gewicht * (stats::median(preise) / preise)^0.7 *
    exp(stats::rnorm(length(preise), 0, streuung))
  pmax(round(roh * zielumsatz / sum(roh * preise)), 1)
}

stamm <- do.call(rbind, lapply(karte, function(g) {
  data.frame(
    artikel = names(g$preise),
    gruppe = g$gruppe,
    grp_nr = g$gnr,
    nr = g$block + seq_along(g$preise),
    mwst = g$mwst,
    preis0 = unname(g$preise),
    menge0 = mengen_ziehen(names(g$preise), unname(g$preise), g$umsatz),
    sammel = FALSE,
    stringsAsFactors = FALSE
  )
}))

# ------------------------------------------------- Sammelposten (981-1000)
#
# Buchungen, unter denen mehrere Produkte zusammengefasst wurden. Ihr
# "Einzelpreis" ist ein Mischpreis. Die App erkennt sie an Nummer 981-1000
# UND durchgehender Grossschreibung -- beides muss hier zutreffen.
sammelposten <- data.frame(
  artikel = c("SCHANK", "TAGESKARTE", "GRUPPENMENUE", "KUCHENTHEKE",
              "DIVERSES", "GUTSCHEIN"),
  gruppe = "Sonstiges",
  grp_nr = 10,
  nr = 981:986,
  mwst = c(20, 10, 10, 10, 20, 0),
  preis0 = c(5.60, 14.80, 22.50, 4.20, 8.90, 50.00),
  menge0 = c(1750, 520, 190, 310, 210, 60),
  sammel = TRUE,
  stringsAsFactors = FALSE
)

# --------------------------------------------- Aenderungswuensche zum Preis 0
#
# Kassenzeilen ohne Aufschlag ("ohne Zwiebel"). Sie stehen im Export, sind
# aber keine verkauften Artikel -- die App filtert Preis 0 heraus. Sie
# gehoeren trotzdem in die Demodaten, sonst fehlt dem Datensatz eine
# Eigenheit, an der sich die Aufbereitung beweisen muss.
aenderungen <- data.frame(
  artikel = c("ohne Zwiebel", "ohne Sauce", "extra scharf",
              "Beilage tauschen", "Salat statt Pommes", "ohne Speck",
              "gut durch", "medium", "Kinderportion", "extra Teller",
              "zum Mitnehmen", "ohne Eis"),
  gruppe = "Sonstiges",
  grp_nr = 10,
  nr = 901:912,
  mwst = 10,
  preis0 = 0,
  menge0 = round(stats::runif(12, 3, 60)),
  sammel = FALSE,
  stringsAsFactors = FALSE
)

stamm <- rbind(stamm, sammelposten, aenderungen)
n_art <- nrow(stamm)

# ====================================================== 2. Sortimentspflege
#
# Die meisten Artikel laufen durch, ein Teil kommt spaeter dazu oder faellt
# weg. Neuzugaenge bekommen -- wie in der Kasse ueblich -- eine Nummer aus
# einem spaeteren Nummernkreis.
stamm$start <- 2022
stamm$ende <- 2025

# Die Zugpferde bleiben vom Kommen und Gehen ausgenommen -- ein Haus nimmt
# nicht das Schnitzel von der Karte.
kern <- stamm$artikel %in% names(beliebtheit)[beliebtheit >= 1.5]
regulaer <- which(!stamm$sammel & stamm$preis0 > 0 & !kern)

neu23 <- sample(regulaer, 19)
neu24 <- sample(setdiff(regulaer, neu23), 13)
neu25 <- sample(setdiff(regulaer, c(neu23, neu24)), 11)
stamm$start[neu23] <- 2023
stamm$start[neu24] <- 2024
stamm$start[neu25] <- 2025
neu <- c(neu23, neu24, neu25)
stamm$nr[neu] <- 2000 + seq_along(neu)

rest <- setdiff(regulaer, neu)
weg22 <- sample(rest, 21)
weg23 <- sample(setdiff(rest, weg22), 16)
weg24 <- sample(setdiff(rest, c(weg22, weg23)), 12)
stamm$ende[weg22] <- 2022
stamm$ende[weg23] <- 2023
stamm$ende[weg24] <- 2024

# ================================================== 3. Preis- und Mengenpfad

# Allgemeiner Preisauftrieb dieser Jahre. Getraenke ziehen etwas staerker an
# als Speisen -- Wareneinsatz und Energie.
inflation <- c("2023" = 0.085, "2024" = 0.065, "2025" = 0.052)
gruppen_aufschlag <- c(
  "Vorspeisen & Suppen" = 0.000, "Hauptspeisen" = -0.005, "Desserts" = 0.000,
  "Snacks & Beilagen" = 0.010, "Bier" = 0.012, "Wein & Sekt" = 0.008,
  "Spirituosen" = 0.006, "Alkoholfreie Getränke" = 0.015,
  "Kaffee & Tee" = 0.020, "Sonstiges" = 0.000
)

# Gaestefrequenz insgesamt: 2023 noch Nachholeffekt, danach ruecklaeufig.
mengentrend <- c("2023" = 1.06, "2024" = 0.975, "2025" = 0.945)

# Zielelastizitaet: wer den Preis staerker anhebt als das Haus im Schnitt,
# verliert Menge. Der Bezug auf den Gesamtdurchschnitt (nicht den der
# Gruppe) sorgt dafuer, dass die Regression im Dashboard genau diesen
# Koeffizienten wiederfindet.
elastizitaet <- -0.8

preis <- matrix(NA_real_, n_art, length(jahre))
menge <- matrix(NA_real_, n_art, length(jahre))
preis[, 1] <- stamm$preis0
menge[, 1] <- stamm$menge0

for (j in 2:length(jahre)) {
  basis <- inflation[j - 1] + gruppen_aufschlag[stamm$gruppe]
  # Preisklebrigkeit: rund ein Fuenftel der Karte bleibt ein Jahr unveraendert.
  # Nach unten ist bei null Schluss -- Speisekartenpreise sind starr nach
  # unten, ein Haus senkt den Schnitzelpreis nicht.
  klebt <- stats::runif(n_art) < 0.20
  wachstum <- pmax(basis + stats::rnorm(n_art, 0, 0.060), 0)
  wachstum[klebt] <- 0
  preis[, j] <- huebscher_preis(preis[, j - 1] * (1 + wachstum))
  preis[stamm$preis0 == 0, j] <- 0

  lp <- log(preis[, j] / preis[, j - 1])
  lp[!is.finite(lp)] <- 0
  lp_schnitt <- mean(lp[stamm$preis0 > 0])
  lq <- log(mengentrend[j - 1]) + elastizitaet * (lp - lp_schnitt) +
    stats::rnorm(n_art, 0, 0.15)
  menge[, j] <- pmax(round(menge[, j - 1] * exp(lq)), 1)
}

# ============================================== 4. Zeilen je Preisebene
#
# Ein Artikel steht so oft im Export, wie er im Jahr unterschiedliche Preise
# hatte: unterjaehriger Kartenwechsel, Aktionen, Portionsgroessen.
zeilen_anzahl <- function(sammel) {
  if (sammel) {
    return(sample(12:34, 1))
  }
  sample(1:5, 1, prob = c(0.42, 0.34, 0.14, 0.07, 0.03))
}

zeilen <- list()
for (i in seq_len(n_art)) {
  for (j in seq_along(jahre)) {
    jahr <- jahre[j]
    if (jahr < stamm$start[i] || jahr > stamm$ende[i]) {
      next
    }
    p_jahr <- preis[i, j]
    q_jahr <- menge[i, j]
    # Mehrere Preiszeilen gibt es nur, wenn sich der Preis im Jahr auch
    # bewegt hat. Ein unveraenderter Artikel steht mit genau einer Zeile im
    # Export -- sonst taeuscht die Mengengewichtung Preisbewegung vor, die
    # es nie gab.
    bewegt <- j == 1 || preis[i, j] != preis[i, max(j - 1, 1)]
    k <- if (bewegt) min(zeilen_anzahl(stamm$sammel[i]), max(1, q_jahr)) else 1

    if (stamm$sammel[i]) {
      # Mischpreise streuen breit -- genau das macht Sammelposten fuer
      # Preisvergleiche unbrauchbar.
      p_zeile <- round(p_jahr * exp(stats::rnorm(k, 0, 0.55)), 2)
    } else if (k == 1) {
      p_zeile <- p_jahr
    } else {
      # Preiserhoehung im Jahresverlauf: von knapp unter auf knapp ueber
      # den Jahresschnitt.
      p_zeile <- huebscher_preis(p_jahr * seq(0.97, 1.03, length.out = k))
    }
    p_zeile[p_jahr == 0] <- 0

    # Gewichte bewusst unabhaengig von der Preisstufe: sonst laege der
    # mengengewichtete Jahrespreis systematisch neben dem simulierten Pfad.
    gewicht <- stats::runif(k, 0.5, 1.5)
    q_zeile <- pmax(round(q_jahr * gewicht / sum(gewicht)), 1)

    zeilen[[length(zeilen) + 1]] <- data.frame(
      jahr = jahr, nr = stamm$nr[i], bezeichnung = stamm$artikel[i],
      grp_nr = stamm$grp_nr[i], gruppe = stamm$gruppe[i],
      mwst = stamm$mwst[i], menge = q_zeile, einzelpreis = p_zeile,
      stringsAsFactors = FALSE
    )
  }
}
export <- do.call(rbind, zeilen)

# Eine Zeile mit Menge 0 -- eine stornierte Buchung. Steht im echten Export
# genauso drin und wird von der App herausgefiltert.
export$menge[which(export$jahr == 2024 & export$einzelpreis > 0)[1]] <- 0

export$summe <- round(export$menge * export$einzelpreis, 2)
export <- export[order(export$jahr, export$nr, -export$menge), ]

# ================================================== 5. Ausgabe im Kassenformat

komma <- function(x, nk = NULL) {
  vapply(x, function(v) {
    s <- if (is.null(nk)) {
      format(round(v, 2), trim = TRUE, scientific = FALSE)
    } else {
      formatC(v, format = "f", digits = nk)
    }
    sub(".", ",", s, fixed = TRUE)
  }, character(1), USE.NAMES = FALSE)
}

# Das breite Layout rueckt alle Zahlen rechtsbuendig in feste Feldbreiten.
feld <- function(x, breite, nk) {
  formatC(komma(x, nk), width = breite)
}

# Erst zu einer Zeichenkette zusammenkleben, dann in einem Zug nach latin1
# und direkt auf Rohbytes. Wer nach dem iconv noch einmal paste() aufruft,
# bekommt die Zeichen still und leise nach UTF-8 zurueckkonvertiert.
schreibe <- function(text, datei) {
  con <- file(file.path(ausgabe, datei), open = "wb")
  on.exit(close(con))
  ganz <- paste(paste0(text, "\r\n"), collapse = "")
  writeBin(iconv(ganz, "UTF-8", "latin1", sub = "?", toRaw = TRUE)[[1]], con)
}

# Schmales Layout: 2022 und 2023.
schmal <- function(d) {
  c("nr;bezeichnung;grp_a_nr;grp_a;mwst;menge;einzelpreis;gesamtpreis;summe",
    paste(d$nr, d$bezeichnung, d$grp_nr, d$gruppe, d$mwst, komma(d$menge),
          komma(d$einzelpreis), komma(d$summe), komma(d$summe), sep = ";"))
}

# Breites Layout: 2024 und 2025. Die Gruppen b bis h bleiben leer, jedes
# Feld ist gequotet, Zahlen sind in feste Breiten eingerueckt.
breit <- function(d) {
  leere <- paste(rep('"0";"keine Gruppe"', 7), collapse = ";")
  kopf <- paste(
    "nr;bezeichnung;grp_a_nr;grp_a;grp_b_nr;grp_b;grp_c_nr;grp_c;grp_d_nr",
    "grp_d;grp_e_nr;grp_e;grp_f_nr;grp_f;grp_g_nr;grp_g;grp_h_nr;grp_h;mwst",
    "preisebene_nr;preisebene;menge;einzelpreis;gesamtpreis;nachlass;rabatt",
    "summe", sep = ";"
  )
  null <- feld(rep(0, nrow(d)), 19, 2)
  c(kopf, paste0(
    '"', d$nr, '";"', d$bezeichnung, '";"', d$grp_nr, '";"', d$gruppe, '";',
    leere, ';"', feld(d$mwst, 18, 1), '";"1";"Standard";"',
    feld(d$menge, 20, 3), '";"', feld(d$einzelpreis, 19, 2), '";"',
    feld(d$summe, 19, 2), '";"', null, '";"', null, '";"',
    feld(d$summe, 19, 2), '"'
  ))
}

dateien <- c("2022" = "Vk_Artikel2022.csv", "2023" = "Vk_Artikel2023.csv",
             "2024" = "Vk_Artikel2024.csv", "2025" = "VkArtikel_2025.csv")

for (jahr in jahre) {
  d <- export[export$jahr == jahr, ]
  schreibe(if (jahr <= 2023) schmal(d) else breit(d),
           dateien[as.character(jahr)])
  cat(sprintf("%-20s %4d Zeilen  %3d Artikel  Umsatz %s EUR\n",
              dateien[as.character(jahr)], nrow(d), length(unique(d$nr)),
              formatC(round(sum(d$summe)), format = "d", big.mark = ".",
                      decimal.mark = ",")))
}
