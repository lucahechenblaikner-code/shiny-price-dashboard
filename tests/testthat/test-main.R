box::use(
  shiny[testServer],
  testthat[expect_equal, expect_error, expect_false, expect_s3_class,
           expect_setequal, expect_true, skip_if, test_that],
  withr[with_envvar],
)

box::use(
  app/logic/auth,
  app/logic/vk_data,
  app/main,
)

ohne_daten <- function() {
  length(list.files(vk_data$data_dir(), pattern = "\\.csv$")) == 0
}

# Warengruppe nicht fest verdrahten: geprueft werden soll die Filterlogik,
# nicht die Speisekarte. Genommen wird die umsatzstaerkste Gruppe des
# geladenen Datensatzes -- so laeuft der Test auch gegen Demodaten.
test_gruppe <- function() {
  d <- vk_data$vk_daten()
  d <- d[d$jahr %in% c(2024L, 2025L) & !d$sammelposten, ]
  names(sort(tapply(d$umsatz, d$gruppe, sum), decreasing = TRUE))[1]
}

test_that("main baut die UI ohne Fehler auf", {
  expect_s3_class(main$ui("app"), "shiny.tag.list")
})

test_that("ohne Anmeldung fliessen keine Daten", {
  skip_if(ohne_daten(), "Keine VkArtikel-CSVs am konfigurierten Pfad.")
  auth$zaehler_zuruecksetzen()

  with_envvar(list(VK_APP_HASH = auth$hash_erzeugen("ein-langes-passwort", 4L)), {
    testServer(main$server, args = list(id = "app"), {
      session$setInputs(jahre = "2025", gruppen = test_gruppe(),
                        sammel = FALSE)

      expect_false(angemeldet()) # nolint: box_usage_linter.
      # req(angemeldet()) bricht die Reaktive ab, bevor gefiltert wird.
      expect_error(daten(), class = "shiny.silent.error") # nolint: box_usage_linter.
    })
  })
  auth$zaehler_zuruecksetzen()
})

test_that("nach der Anmeldung reduzieren die Filter den Datensatz", {
  skip_if(ohne_daten(), "Keine VkArtikel-CSVs am konfigurierten Pfad.")
  auth$zaehler_zuruecksetzen()

  with_envvar(list(VK_APP_HASH = auth$hash_erzeugen("ein-langes-passwort", 4L)), {
    testServer(main$server, args = list(id = "app"), {
      session$setInputs(`login-passwort` = "ein-langes-passwort")
      session$setInputs(`login-anmelden` = 1)
      gruppe <- test_gruppe()
      session$setInputs(jahre = c("2024", "2025"), gruppen = gruppe,
                        sammel = FALSE)

      expect_true(angemeldet()) # nolint: box_usage_linter.

      d <- daten() # nolint: box_usage_linter.
      expect_setequal(unique(d$jahr), c(2024L, 2025L))
      expect_equal(unique(d$gruppe), gruppe)
      expect_false(any(d$sammelposten))
    })
  })
  auth$zaehler_zuruecksetzen()
})

test_that("ein falsches Passwort oeffnet das Dashboard nicht", {
  auth$zaehler_zuruecksetzen()

  with_envvar(list(VK_APP_HASH = auth$hash_erzeugen("ein-langes-passwort", 4L)), {
    testServer(main$server, args = list(id = "app"), {
      session$setInputs(`login-passwort` = "definitiv-falsch")
      session$setInputs(`login-anmelden` = 1)

      expect_false(angemeldet()) # nolint: box_usage_linter.
    })
  })
  auth$zaehler_zuruecksetzen()
})
