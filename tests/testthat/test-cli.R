# inst/cli.R JSON köprüsü (Python projelerinin çağırdığı yol).

cli_calistir <- function(girdi) {
  betik <- system.file("cli.R", package = "kategorik")
  if (!nzchar(betik)) betik <- testthat::test_path("..", "..", "inst", "cli.R")
  rscript <- file.path(R.home("bin"), "Rscript")
  dosya <- tempfile(fileext = ".json")
  writeLines(girdi, dosya, useBytes = TRUE)
  cikti <- suppressWarnings(system2(rscript, c(shQuote(betik), shQuote(dosya)), stdout = TRUE, stderr = FALSE))
  list(json = jsonlite::fromJSON(paste(cikti, collapse = "\n")), durum = attr(cikti, "status"))
}

test_that("cli.R bagimsizlik_testi: satır satır tablo, adlar ve matris çıktısı", {
  r <- cli_calistir('{"islem": "bagimsizlik_testi", "argumanlar": {"tablo": [[20, 5], [32, 18], [18, 52]]},
                     "adlar": {"satir": ["Üst", "Orta", "Satış"], "sutun": ["Evet", "Hayır"]}}')
  expect_equal(r$json$deger, 29.29671, tolerance = 1e-6)
  expect_equal(r$json$ek$df, 2)
  expect_equal(dim(r$json$ek$beklenen), c(3L, 2L))
  expect_equal(r$json$ek$beklenen[3, 1], 70 * 70 / 145, tolerance = 1e-9)
  expect_match(r$json$yorum, "Satış")
})

test_that("cli.R odds_orani ve iki_oran_testi; izinsiz işlem hatası", {
  r <- cli_calistir('{"islem": "odds_orani", "argumanlar": {"tablo": [[19, 141], [17, 149]], "guven": 0.95}}')
  expect_equal(r$json$deger, 19 * 149 / (141 * 17), tolerance = 1e-12)
  expect_equal(length(r$json$guven_araligi), 2)
  r2 <- cli_calistir('{"islem": "iki_oran_testi", "argumanlar": {"x": [13, 17], "n": [86, 74], "se": "ayri"}}')
  expect_equal(r2$json$deger, -1.2608, tolerance = 1e-4)
  h <- cli_calistir('{"islem": "system", "argumanlar": {}}')
  expect_match(h$json$hata, "islem şunlardan biri")
  expect_equal(h$durum, 1)
})
