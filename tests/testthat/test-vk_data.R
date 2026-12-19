box::use(
  testthat[expect_equal, expect_error, expect_false, expect_setequal,
           expect_true, test_that],
  utils[write.table],
)

box::use(
  app/logic/vk_data,
)

impl <- attr(vk_data, "namespace")

# Legt zwei Jahres-CSVs im Layout der echten Exporte an.
fixture_dir <- function() {
  dir <- file.path(tempdir(), paste0("vk_fixture_", sample.int(1e6, 1)))
  dir.create(dir)
  schreibe <- function(name, df) {
    write.table(df, file.path(dir, name), sep = ";", dec = ",",
                row.names = FALSE, quote = FALSE, fileEncoding = "latin1")
  }
  schreibe("Vk_Artikel2022.csv", data.frame(
    nr = c(1L, 1L, 2L, 990L, 3L),
    bezeichnung = c("Menü ", "Menü", "Bier ", "KÜCHE", "Gratis"),
    grp_a = c("Küche", "Küche", "Bier", "Küche", "Küche"),
    mwst = c(10, 10, 20, 10, 10),
    menge = c(10, 10, 100, 5, 7),
    einzelpreis = c(20, 22, 4, 30, 0),
    summe = c(200, 220, 400, 150, 0)
  ))
  schreibe("VkArtikel_2023.csv", data.frame(
    nr = c(2L, 2L),
    bezeichnung = c("Menü", "Bier"),
    grp_a = c("Küche", "Bier"),
    mwst = c(10, 20),
    menge = c(20, 90),
    einzelpreis = c(24, 4.5),
    summe = c(480, 405)
  ))
  dir
}

test_that("normalize_text vereinheitlicht Whitespace", {
  expect_equal(impl$normalize_text(c("Menü ", " Menü", "A  B")),
               c("Menü", "Menü", "A B"))
})

test_that("extract_jahr erkennt beide Dateinamensmuster", {
  expect_equal(impl$extract_jahr("Vk_Artikel2022.csv"), 2022L)
  expect_equal(impl$extract_jahr("/pfad/VkArtikel_2025.csv"), 2025L)
})

test_that("ist_sammelposten trifft nur die Sammelbuchungen in Grossschrift", {
  expect_true(impl$ist_sammelposten(990L, "KÜCHE"))
  expect_false(impl$ist_sammelposten(990L, "0,5 Soda Zitron"))
  expect_false(impl$ist_sammelposten(12L, "KÜCHE"))
})

test_that("load_raw fuehrt Jahre zusammen und filtert Nullpreise", {
  raw <- vk_data$load_raw(fixture_dir())

  expect_setequal(unique(raw$jahr), c(2022L, 2023L))
  expect_false("Gratis" %in% raw$artikel)
  expect_equal(nrow(raw), 6)
  expect_equal(sum(raw$umsatz[raw$jahr == 2022]), 970)
  expect_true(raw$sammelposten[raw$artikel == "KÜCHE"][1])
  expect_false(any(raw$sammelposten[raw$artikel == "Menü"]))
})

test_that("load_raw vereinheitlicht die Warengruppe je Artikel", {
  raw <- vk_data$load_raw(fixture_dir())
  expect_equal(length(unique(raw$gruppe[raw$artikel == "Bier"])), 1)
})

test_that("load_raw meldet ein leeres Verzeichnis", {
  leer <- file.path(tempdir(), "vk_leer")
  dir.create(leer, showWarnings = FALSE)
  expect_error(vk_data$load_raw(leer), "Keine CSV-Dateien")
})
