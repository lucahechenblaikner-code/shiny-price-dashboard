##  Kennzahlen und oekonomische Auswertungen auf dem VkArtikel-Datensatz.
##
##  Grundprinzip: der Preis eines Artikels in einem Jahr ist der mit der
##  Menge gewichtete Durchschnittspreis (Umsatz / Menge). Damit sind
##  unterjaehrige Preisaenderungen sauber in einer Zahl verdichtet.

box::use(
  stats[aggregate, coef, lm, weighted.mean],
)

#' Aggregation je Artikel und Jahr.
#'
#' @param raw Langer Datensatz aus `vk_data$load_raw()`.
#' @return data.frame mit artikel, gruppe, jahr, menge, umsatz, preis,
#'   preis_min, preis_max, n_preise, nr.
#' @export
artikel_jahr <- function(raw) {
  if (nrow(raw) == 0) {
    return(leer_artikel_jahr())
  }
  keys <- list(artikel = raw$artikel, gruppe = raw$gruppe, jahr = raw$jahr)
  summen <- aggregate(raw[, c("menge", "umsatz")], by = keys, FUN = sum)
  spanne <- aggregate(list(preis_min = raw$preis), by = keys, FUN = min)
  spanne$preis_max <- aggregate(list(x = raw$preis), by = keys, FUN = max)$x
  spanne$n_preise <- aggregate(list(x = raw$preis), by = keys,
                               FUN = function(p) length(unique(p)))$x
  spanne$nr <- aggregate(list(x = raw$nr), by = keys, FUN = min)$x
  spanne$sammelposten <- aggregate(list(x = raw$sammelposten), by = keys,
                                   FUN = any)$x

  out <- merge(summen, spanne, by = c("artikel", "gruppe", "jahr"))
  out$preis <- ifelse(out$menge > 0, out$umsatz / out$menge, NA_real_)
  out <- out[order(out$artikel, out$jahr), ]
  rownames(out) <- NULL
  out
}

leer_artikel_jahr <- function() {
  data.frame(artikel = character(), gruppe = character(), jahr = integer(),
             menge = numeric(), umsatz = numeric(), preis_min = numeric(),
             preis_max = numeric(), n_preise = integer(), nr = integer(),
             sammelposten = logical(), preis = numeric(),
             stringsAsFactors = FALSE)
}

#' Kennzahlen je Jahr.
#'
#' `preis` ist hier der Durchschnittserloes je verkaufter Einheit
#' (Umsatz / Menge) -- er mischt Preis- und Sortimentseffekte.
#' @export
kpi_jahr <- function(raw) {
  if (nrow(raw) == 0) {
    return(data.frame(jahr = integer(), umsatz = numeric(), menge = numeric(),
                      preis = numeric(), n_artikel = integer()))
  }
  out <- aggregate(raw[, c("menge", "umsatz")], by = list(jahr = raw$jahr),
                   FUN = sum)
  out$preis <- out$umsatz / out$menge
  artikel <- aggregate(list(n_artikel = raw$artikel), by = list(jahr = raw$jahr),
                       FUN = function(x) length(unique(x)))
  out <- merge(out, artikel, by = "jahr")
  out[order(out$jahr), ]
}

#' Umsatz und Menge je Warengruppe und Jahr.
#' @export
gruppe_jahr <- function(raw) {
  if (nrow(raw) == 0) {
    return(data.frame(gruppe = character(), jahr = integer(),
                      menge = numeric(), umsatz = numeric()))
  }
  out <- aggregate(raw[, c("menge", "umsatz")],
                   by = list(gruppe = raw$gruppe, jahr = raw$jahr), FUN = sum)
  out[order(out$gruppe, out$jahr), ]
}

#' Top-N Artikel eines Jahres nach Umsatz oder Menge.
#' @export
top_artikel <- function(aj, jahr, metrik = c("umsatz", "menge"), n = 10) {
  metrik <- match.arg(metrik)
  sub <- aj[aj$jahr == jahr, ]
  if (nrow(sub) == 0) {
    return(sub)
  }
  sub <- sub[order(-sub[[metrik]]), ]
  utils_head(sub, n)
}

utils_head <- function(df, n) {
  df[seq_len(min(n, nrow(df))), , drop = FALSE]
}

#' Preisvergleich zweier Jahre je Artikel.
#'
#' Liefert nur Artikel, die in beiden Jahren verkauft wurden.
#' @export
preis_vergleich <- function(aj, von, bis) {
  a <- aj[aj$jahr == von, c("artikel", "gruppe", "preis", "menge", "umsatz")]
  b <- aj[aj$jahr == bis, c("artikel", "preis", "menge", "umsatz")]
  names(a)[3:5] <- c("preis_von", "menge_von", "umsatz_von")
  names(b)[2:4] <- c("preis_bis", "menge_bis", "umsatz_bis")
  out <- merge(a, b, by = "artikel")
  if (nrow(out) == 0) {
    return(out)
  }
  jahre <- max(bis - von, 1)
  out$preis_delta <- out$preis_bis / out$preis_von - 1
  out$preis_cagr <- (out$preis_bis / out$preis_von)^(1 / jahre) - 1
  out$menge_delta <- out$menge_bis / out$menge_von - 1
  out$umsatz_delta <- out$umsatz_bis - out$umsatz_von
  out[order(-out$umsatz_bis), ]
}

#' Laspeyres-Preisindex (Basisjahr = 100).
#'
#' Fuer jedes Jahr wird der Warenkorb des Basisjahres neu bepreist:
#' `I_t = sum(p_t * q_0) / sum(p_0 * q_0) * 100`. Nur Artikel, die im
#' Basisjahr und im Berichtsjahr verkauft wurden, gehen ein.
#' @export
preisindex <- function(aj, basisjahr = min(aj$jahr)) {
  jahre <- sort(unique(aj$jahr))
  basis <- aj[aj$jahr == basisjahr, c("artikel", "preis", "menge")]
  names(basis) <- c("artikel", "p0", "q0")
  werte <- vapply(jahre, function(j) {
    akt <- aj[aj$jahr == j, c("artikel", "preis")]
    names(akt) <- c("artikel", "pt")
    m <- merge(basis, akt, by = "artikel")
    if (nrow(m) == 0) {
      return(NA_real_)
    }
    sum(m$pt * m$q0) / sum(m$p0 * m$q0) * 100
  }, numeric(1))
  abdeckung <- vapply(jahre, function(j) {
    akt <- aj[aj$jahr == j, "artikel"]
    length(intersect(basis$artikel, akt))
  }, numeric(1))
  data.frame(jahr = jahre, index = werte, n_artikel = abdeckung)
}

#' Laspeyres-Preisindex je Warengruppe.
#' @export
preisindex_gruppe <- function(aj, basisjahr = min(aj$jahr)) {
  gruppen <- sort(unique(aj$gruppe))
  teile <- lapply(gruppen, function(g) {
    idx <- preisindex(aj[aj$gruppe == g, ], basisjahr)
    idx$gruppe <- g
    idx
  })
  out <- do.call(rbind, teile)
  out[!is.na(out$index), ]
}

#' Zerlegung der Umsatzveraenderung zwischen zwei Jahren.
#'
#' Fuer Artikel in beiden Jahren gilt exakt
#' `p1*q1 - p0*q0 = (p1-p0)*q1 + (q1-q0)*p0`, also Preiseffekt plus
#' Mengeneffekt. Dazu kommen neu aufgenommene und entfallene Artikel.
#' @export
umsatz_bruecke <- function(aj, von, bis) {
  a <- aj[aj$jahr == von, c("artikel", "preis", "menge", "umsatz")]
  b <- aj[aj$jahr == bis, c("artikel", "preis", "menge", "umsatz")]
  names(a) <- c("artikel", "p0", "q0", "u0")
  names(b) <- c("artikel", "p1", "q1", "u1")
  gemeinsam <- merge(a, b, by = "artikel")

  preiseffekt <- sum((gemeinsam$p1 - gemeinsam$p0) * gemeinsam$q1)
  mengeneffekt <- sum((gemeinsam$q1 - gemeinsam$q0) * gemeinsam$p0)
  neu <- sum(b$u1[!(b$artikel %in% a$artikel)])
  entfallen <- -sum(a$u0[!(a$artikel %in% b$artikel)])

  data.frame(
    effekt = c("Preiseffekt", "Mengeneffekt", "Neue Artikel",
               "Entfallene Artikel"),
    wert = c(preiseffekt, mengeneffekt, neu, entfallen),
    stringsAsFactors = FALSE
  )
}

#' Umsatz-Startwert und -Endwert fuer die Bruecke.
#' @export
umsatz_eckwerte <- function(aj, von, bis) {
  c(von = sum(aj$umsatz[aj$jahr == von]), bis = sum(aj$umsatz[aj$jahr == bis]))
}

#' Punktwolke Preisaenderung vs. Mengenaenderung inkl. Elastizitaetsschaetzung.
#'
#' Geschaetzt wird `log(q1/q0) ~ log(p1/p0)`, gewichtet mit dem Umsatz des
#' Endjahres. Der Koeffizient ist eine grobe Bogenelastizitaet -- er misst
#' Korrelation, keine Kausalitaet.
#' @export
elastizitaet <- function(aj, von, bis, min_menge = 20) {
  v <- preis_vergleich(aj, von, bis)
  if (nrow(v) == 0) {
    return(list(daten = v, beta = NA_real_, r2 = NA_real_, n = 0))
  }
  v <- v[v$menge_von >= min_menge & v$menge_bis >= min_menge, ]
  v <- v[v$preis_von > 0 & v$preis_bis > 0, ]
  if (nrow(v) < 3) {
    return(list(daten = v, beta = NA_real_, r2 = NA_real_, n = nrow(v)))
  }
  v$log_preis <- log(v$preis_bis / v$preis_von)
  v$log_menge <- log(v$menge_bis / v$menge_von)
  fit <- lm(log_menge ~ log_preis, data = v, weights = v$umsatz_bis)
  list(daten = v, beta = unname(coef(fit)[2]),
       r2 = summary_r2(fit), n = nrow(v))
}

summary_r2 <- function(fit) {
  res <- fit$residuals
  w <- fit$weights
  y <- fit$model[[1]]
  ss_res <- sum(w * res^2)
  ss_tot <- sum(w * (y - weighted.mean(y, w))^2)
  if (ss_tot == 0) NA_real_ else 1 - ss_res / ss_tot
}

#' ABC-/Pareto-Analyse: kumulierter Umsatzanteil je Artikel eines Jahres.
#' @export
pareto <- function(aj, jahr) {
  sub <- aj[aj$jahr == jahr, c("artikel", "gruppe", "umsatz", "menge")]
  if (nrow(sub) == 0) {
    return(cbind(sub, rang = integer(), anteil = numeric(),
                 kumuliert = numeric(), klasse = character()))
  }
  sub <- sub[order(-sub$umsatz), ]
  sub$rang <- seq_len(nrow(sub))
  sub$anteil <- sub$umsatz / sum(sub$umsatz)
  sub$kumuliert <- cumsum(sub$anteil)
  sub$klasse <- ifelse(sub$kumuliert <= 0.8, "A",
                       ifelse(sub$kumuliert <= 0.95, "B", "C"))
  rownames(sub) <- NULL
  sub
}

#' Sortimentsdynamik: neue, entfallene und durchgehende Artikel je Jahr.
#' @export
sortiment_dynamik <- function(aj) {
  jahre <- sort(unique(aj$jahr))
  if (length(jahre) < 2) {
    return(data.frame(jahr = integer(), neu = integer(), entfallen = integer(),
                      bestand = integer()))
  }
  teile <- lapply(seq_along(jahre)[-1], function(i) {
    vor <- unique(aj$artikel[aj$jahr == jahre[i - 1]])
    akt <- unique(aj$artikel[aj$jahr == jahre[i]])
    data.frame(jahr = jahre[i],
               neu = length(setdiff(akt, vor)),
               entfallen = -length(setdiff(vor, akt)),
               bestand = length(intersect(akt, vor)))
  })
  do.call(rbind, teile)
}
