box::use(
  testthat[expect_equal, test_that],
)

box::use(
  app/logic/fmt,
)

test_that("zahl formatiert im deutschen Format", {
  expect_equal(fmt$zahl(1234567), "1.234.567")
  expect_equal(fmt$zahl(28.5, 2), "28,50")
  expect_equal(fmt$zahl(NA), "–")
})

test_that("eur haengt das Waehrungszeichen an", {
  expect_equal(fmt$eur(297056.5), "297.057 €")
  expect_equal(fmt$eur(28.5, 2), "28,50 €")
})

test_that("kompakt skaliert ab zehntausend", {
  expect_equal(fmt$kompakt(9500), "9.500")
  expect_equal(fmt$kompakt(297056), "297,1 Tsd.")
  expect_equal(fmt$kompakt(2500000), "2,5 Mio.")
})

test_that("prozent kann ein Vorzeichen erzwingen", {
  expect_equal(fmt$prozent(0.042), "4,2 %")
  expect_equal(fmt$prozent(0.042, vorzeichen = TRUE), "+4,2 %")
  expect_equal(fmt$prozent(-0.042, vorzeichen = TRUE), "-4,2 %")
  expect_equal(fmt$prozent(NA), "–")
})

test_that("delta_klasse und delta_pfeil folgen der Richtung", {
  expect_equal(fmt$delta_klasse(0.1), "delta delta--up")
  expect_equal(fmt$delta_klasse(-0.1), "delta delta--down")
  expect_equal(fmt$delta_klasse(-0.1, invers = TRUE), "delta delta--up")
  expect_equal(fmt$delta_klasse(NA), "delta delta--neutral")
  expect_equal(fmt$delta_pfeil(0.1), "▲")
  expect_equal(fmt$delta_pfeil(-0.1), "▼")
  expect_equal(fmt$delta_pfeil(NA), "→")
})
