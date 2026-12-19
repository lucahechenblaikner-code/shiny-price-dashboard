box::use(
  testthat[expect_equal, expect_lt, expect_setequal, expect_true, test_that],
)

box::use(
  app/logic/vk_stats,
)

# Zwei Artikel, zwei Jahre, bewusst einfache Zahlen zum Nachrechnen.
beispiel_raw <- function() {
  data.frame(
    jahr = c(2022L, 2022L, 2022L, 2023L, 2023L, 2023L),
    nr = c(1L, 1L, 2L, 1L, 2L, 3L),
    artikel = c("Menü", "Menü", "Bier", "Menü", "Bier", "Spritzer"),
    gruppe = c("Küche", "Küche", "Bier", "Küche", "Bier", "Wein"),
    mwst = c(10, 10, 20, 10, 20, 20),
    menge = c(60, 40, 100, 100, 80, 50),
    preis = c(20, 25, 4, 24, 5, 6),
    umsatz = c(1200, 1000, 400, 2400, 400, 300),
    sammelposten = FALSE,
    stringsAsFactors = FALSE
  )
}

test_that("artikel_jahr bildet den mengengewichteten Preis", {
  aj <- vk_stats$artikel_jahr(beispiel_raw())
  menue22 <- aj[aj$artikel == "Menü" & aj$jahr == 2022, ]

  expect_equal(menue22$menge, 100)
  expect_equal(menue22$umsatz, 2200)
  expect_equal(menue22$preis, 22)
  expect_equal(menue22$preis_min, 20)
  expect_equal(menue22$preis_max, 25)
  expect_equal(menue22$n_preise, 2)
})

test_that("artikel_jahr kommt mit leeren Daten zurecht", {
  aj <- vk_stats$artikel_jahr(beispiel_raw()[0, ])
  expect_equal(nrow(aj), 0)
  expect_true(all(c("artikel", "jahr", "preis") %in% names(aj)))
})

test_that("kpi_jahr rechnet Umsatz, Menge und Durchschnittserloes", {
  k <- vk_stats$kpi_jahr(beispiel_raw())
  expect_equal(k$umsatz, c(2600, 3100))
  expect_equal(k$menge, c(200, 230))
  expect_equal(k$n_artikel, c(2L, 3L))
  expect_equal(k$preis[1], 13)
})

test_that("preisindex ist im Basisjahr 100 und nutzt Basismengen", {
  aj <- vk_stats$artikel_jahr(beispiel_raw())
  idx <- vk_stats$preisindex(aj, 2022)

  expect_equal(idx$index[idx$jahr == 2022], 100)
  # Warenkorb 2022: Menü 100 x 22, Bier 100 x 4 -> 2600
  # gleiche Mengen zu Preisen 2023: 100 x 24 + 100 x 5 -> 2900
  expect_equal(idx$index[idx$jahr == 2023], 2900 / 2600 * 100)
  expect_equal(idx$n_artikel[idx$jahr == 2023], 2)
})

test_that("umsatz_bruecke zerlegt die Veraenderung vollstaendig", {
  aj <- vk_stats$artikel_jahr(beispiel_raw())
  b <- vk_stats$umsatz_bruecke(aj, 2022, 2023)
  eck <- vk_stats$umsatz_eckwerte(aj, 2022, 2023)

  expect_equal(sum(b$wert), unname(eck[["bis"]] - eck[["von"]]))
  expect_equal(b$wert[b$effekt == "Neue Artikel"], 300)
  expect_equal(b$wert[b$effekt == "Entfallene Artikel"], 0)
})

test_that("preis_vergleich liefert nur Artikel aus beiden Jahren", {
  aj <- vk_stats$artikel_jahr(beispiel_raw())
  v <- vk_stats$preis_vergleich(aj, 2022, 2023)

  expect_setequal(v$artikel, c("Menü", "Bier"))
  expect_equal(v$preis_delta[v$artikel == "Menü"], 24 / 22 - 1)
  expect_equal(v$menge_delta[v$artikel == "Bier"], -0.2)
})

test_that("pareto klassifiziert nach kumuliertem Umsatzanteil", {
  aj <- vk_stats$artikel_jahr(beispiel_raw())
  p <- vk_stats$pareto(aj, 2023)

  expect_equal(p$artikel[1], "Menü")
  expect_equal(p$rang, 1:3)
  expect_equal(p$kumuliert[3], 1)
  expect_equal(p$klasse[1], "A")
})

test_that("sortiment_dynamik zaehlt Zu- und Abgaenge", {
  aj <- vk_stats$artikel_jahr(beispiel_raw())
  d <- vk_stats$sortiment_dynamik(aj)

  expect_equal(d$jahr, 2023L)
  expect_equal(d$neu, 1L)
  expect_equal(d$entfallen, 0L)
  expect_equal(d$bestand, 2L)
})

test_that("elastizitaet gibt bei zu wenig Artikeln kein Modell zurueck", {
  aj <- vk_stats$artikel_jahr(beispiel_raw())
  e <- vk_stats$elastizitaet(aj, 2022, 2023, min_menge = 20)

  expect_true(is.na(e$beta))
  expect_lt(e$n, 3)
})
