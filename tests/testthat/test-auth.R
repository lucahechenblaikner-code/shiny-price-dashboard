box::use(
  testthat[expect_equal, expect_error, expect_false, expect_match, expect_true,
           test_that],
  withr[with_envvar],
)

box::use(
  app/logic/auth,
)

impl <- attr(auth, "namespace")

# Niedrige Rundenzahl, damit die Tests schnell bleiben.
runden <- 4L

test_that("hex-Kodierung ist verlustfrei", {
  roh <- as.raw(c(0, 15, 16, 255, 128))
  expect_equal(impl$hex_zu_raw(impl$raw_zu_hex(roh)), roh)
})

test_that("hash_erzeugen liefert das Format runden$salt$hash", {
  h <- auth$hash_erzeugen("ein-langes-passwort", runden)
  teile <- strsplit(h, "$", fixed = TRUE)[[1]]

  expect_equal(length(teile), 3)
  expect_equal(teile[1], as.character(runden))
  expect_equal(nchar(teile[2]), 32)
  expect_equal(nchar(teile[3]), 64)
})

test_that("hash_erzeugen erzwingt eine Mindestlaenge", {
  expect_error(auth$hash_erzeugen("kurz", runden), "mindestens 10")
  expect_error(auth$hash_erzeugen(strrep("a", 9), runden), "mindestens 10")
  expect_true(is.character(auth$hash_erzeugen(strrep("a", 10), runden)))
})

test_that("gleicher Klartext erzeugt wegen Salt unterschiedliche Hashes", {
  a <- auth$hash_erzeugen("ein-langes-passwort", runden)
  b <- auth$hash_erzeugen("ein-langes-passwort", runden)
  expect_false(identical(a, b))
})

test_that("passwort_korrekt akzeptiert nur das richtige Passwort", {
  h <- auth$hash_erzeugen("ein-langes-passwort", runden)

  expect_true(auth$passwort_korrekt("ein-langes-passwort", h))
  expect_false(auth$passwort_korrekt("ein-langes-passworT", h))
  expect_false(auth$passwort_korrekt("", h))
})

test_that("passwort_korrekt weist kaputte oder fehlende Hashes ab", {
  expect_false(auth$passwort_korrekt("egal", ""))
  expect_false(auth$passwort_korrekt("egal", "kein-format"))
  expect_false(auth$passwort_korrekt("egal", "abc$def$ghi"))
})

test_that("lokale_env_datei zeigt auf die .Renviron im App-Root", {
  pfad <- impl$lokale_env_datei()

  expect_equal(basename(pfad), ".Renviron")
  expect_true(dir.exists(file.path(dirname(pfad), "app", "logic")))
})

test_that("renviron_nachziehen laesst ein gesetztes Secret unangetastet", {
  with_envvar(list(VK_APP_HASH = "von-der-plattform"), {
    expect_false(impl$renviron_nachziehen())
    expect_equal(auth$konfigurierter_hash(), "von-der-plattform")
  })
})

test_that("ohne VK_APP_HASH bleibt die App gesperrt", {
  auth$zaehler_zuruecksetzen()
  with_envvar(list(VK_APP_HASH = ""), {
    ergebnis <- auth$anmeldung_pruefen("irgendwas")
    expect_false(ergebnis$ok)
    expect_match(ergebnis$meldung, "kein Passwort hinterlegt")
  })
})

test_that("anmeldung_pruefen laesst das richtige Passwort durch", {
  auth$zaehler_zuruecksetzen()
  h <- auth$hash_erzeugen("ein-langes-passwort", runden)
  with_envvar(list(VK_APP_HASH = h), {
    expect_true(auth$anmeldung_pruefen("ein-langes-passwort")$ok)
    expect_false(auth$anmeldung_pruefen("falsch-und-lang")$ok)
  })
  auth$zaehler_zuruecksetzen()
})

test_that("nach fuenf Fehlversuchen wird gesperrt", {
  auth$zaehler_zuruecksetzen()
  h <- auth$hash_erzeugen("ein-langes-passwort", runden)
  with_envvar(list(VK_APP_HASH = h), {
    for (i in 1:4) {
      expect_equal(auth$anmeldung_pruefen("falsch-und-lang")$meldung,
                   "Passwort falsch.")
    }
    gesperrt <- auth$anmeldung_pruefen("falsch-und-lang")
    expect_false(gesperrt$ok)
    expect_match(gesperrt$meldung, "Zu viele Fehlversuche")

    # Auch das richtige Passwort kommt waehrend der Sperre nicht durch.
    expect_false(auth$anmeldung_pruefen("ein-langes-passwort")$ok)
  })
  auth$zaehler_zuruecksetzen()
})
