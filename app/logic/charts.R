##  Gemeinsames ECharts-Theme, damit alle Grafiken wie aus einem Guss wirken.

box::use(
  echarts4r[e_grid, e_legend, e_theme_custom, e_tooltip],
  htmlwidgets[JS],
)

#' Kategoriale Farbpalette des Dashboards.
#' @export
palette_kategorial <- c("#e0b15a", "#4cc9b0", "#7aa2f7", "#e07a5f", "#b48ead",
                        "#9ece6a", "#f7768e", "#7dcfff", "#c98b5e", "#8b9dc3")

#' Akzentfarben fuer einzelne Bedeutungen.
#' @export
farben <- list(
  gold = "#e0b15a",
  teal = "#4cc9b0",
  blau = "#7aa2f7",
  rot = "#f7768e",
  gruen = "#9ece6a",
  grau = "#8b98a9"
)

theme_json <- paste0(
  '{"color":["', paste(palette_kategorial, collapse = '","'), '"],',
  '"backgroundColor":"transparent",',
  '"textStyle":{"fontFamily":"Inter, Segoe UI, system-ui, sans-serif"},',
  '"title":{"textStyle":{"color":"#e6edf3","fontWeight":"600"},',
  '"subtextStyle":{"color":"#8b98a9"}},',
  '"legend":{"textStyle":{"color":"#8b98a9"},"icon":"roundRect",',
  '"itemWidth":10,"itemHeight":10},',
  '"categoryAxis":{"axisLine":{"lineStyle":{"color":"#2a333f"}},',
  '"axisTick":{"show":false},"axisLabel":{"color":"#8b98a9"},',
  '"splitLine":{"show":false}},',
  '"valueAxis":{"axisLine":{"show":false},"axisTick":{"show":false},',
  '"axisLabel":{"color":"#8b98a9"},',
  '"splitLine":{"lineStyle":{"color":"#1e2630","type":"dashed"}}},',
  '"line":{"symbolSize":8,"lineStyle":{"width":3}},',
  '"bar":{"itemStyle":{"borderRadius":[4,4,0,0]}},',
  '"tooltip":{"backgroundColor":"rgba(14,17,22,0.94)",',
  '"borderColor":"#2a333f","borderWidth":1,',
  '"textStyle":{"color":"#e6edf3"},',
  '"axisPointer":{"lineStyle":{"color":"#3a4553"},',
  '"crossStyle":{"color":"#3a4553"},',
  '"shadowStyle":{"color":"rgba(224,177,90,0.06)"}}}}'
)

# Platzhalter: %1$d Nachkommastellen, %2$s angehaengte Einheit.
tooltip_vorlage <- "function(params) {
  var fmt = function(v) {
    if (v === null || v === undefined || isNaN(v)) return '–';
    return Number(v).toLocaleString('de-DE', {
      minimumFractionDigits: %1$d, maximumFractionDigits: %1$d
    }) + '%2$s';
  };
  if (!Array.isArray(params)) params = [params];
  var kopf = params[0].axisValueLabel || params[0].name || '';
  var out = '<div style=\"font-weight:600;margin-bottom:4px\">' + kopf +
            '</div>';
  params.forEach(function(p) {
    var v = Array.isArray(p.value) ? p.value[p.value.length - 1] : p.value;
    if (v === null || v === undefined) return;
    if (p.seriesName && p.seriesName.charAt(0) === '_') return;
    var label = p.seriesName;
    if (!label || label === kopf) label = p.name || '';
    out += '<div style=\"display:flex;gap:14px;justify-content:space-between\">' +
           '<span>' + (p.marker || '') + ' ' + label + '</span>' +
           '<span style=\"font-weight:600\">' + fmt(v) + '</span></div>';
  });
  return out;
}"

punkt_vorlage <- "function(p) {
  var v = p.value;
  if (!Array.isArray(v)) return '';
  var pct = function(x) {
    return Number(x).toLocaleString('de-DE', {maximumFractionDigits: 1}) + ' %';
  };
  return '<div style=\"font-weight:600;margin-bottom:4px\">' +
         (p.name || '') + '</div>' +
         '<div>Δ Preis: <b>' + pct(v[0]) + '</b></div>' +
         '<div>Δ Menge: <b>' + pct(v[1]) + '</b></div>';
}"

# Platzhalter: %1$s angehaengte Einheit.
achsen_vorlage <- "function(v) {
  if (Math.abs(v) >= 1000000) {
    return (v / 1000000).toLocaleString('de-DE',
      {maximumFractionDigits: 1}) + ' Mio%1$s';
  }
  if (Math.abs(v) >= 1000) {
    return (v / 1000).toLocaleString('de-DE',
      {maximumFractionDigits: 0}) + 'k%1$s';
  }
  return v.toLocaleString('de-DE') + '%1$s';
}"

#' Theme, Grid und Legende in einem Aufruf setzen.
#'
#' @param e echarts4r-Objekt.
#' @param legende Legende anzeigen?
#' @param links Linker Rand (Platz fuer lange Achsenbeschriftungen).
#' @param unten Unterer Rand des Plotbereichs.
#' @param oben Abstand des Plotbereichs zur Legende.
#' @export
vk_theme <- function(e, legende = TRUE, links = "3%", unten = "3%",
                     oben = "17%") {
  e <- e_theme_custom(e, theme_json)
  e <- e_grid(e, left = links, right = "4%", bottom = unten, top = oben,
              containLabel = TRUE)
  # Blaetterbare Legende: bleibt auch bei vielen Serien einzeilig und
  # laeuft dem Plotbereich damit nie ins Gehege.
  e_legend(e, show = legende, type = "scroll", top = 4, left = 0, right = 34,
           itemGap = 18, pageIconColor = "#e0b15a",
           pageIconInactiveColor = "#3a4553",
           pageTextStyle = list(color = "#8b98a9"))
}

#' Tooltip mit deutscher Zahlenformatierung.
#'
#' @param e echarts4r-Objekt.
#' @param einheit " €", " Stk." oder "" -- wird an jeden Wert angehaengt.
#' @param trigger "axis" oder "item".
#' @param digits Nachkommastellen.
#' @export
vk_tooltip <- function(e, einheit = "", trigger = "axis", digits = 0) {
  formatter <- JS(sprintf(tooltip_vorlage, digits, einheit))
  e_tooltip(e, trigger = trigger, formatter = formatter,
            confine = TRUE, appendToBody = TRUE)
}

#' Tooltip fuer die Preis-Mengen-Punktwolke (x = Preis-, y = Mengenaenderung).
#' @export
punkt_tooltip <- function(e) {
  e_tooltip(e, trigger = "item", formatter = JS(punkt_vorlage), confine = TRUE)
}

#' Achsen-Formatter fuer kompakte Euro-/Stueckzahlen.
#' @export
achsen_formatter <- function(einheit = "") {
  JS(sprintf(achsen_vorlage, einheit))
}
