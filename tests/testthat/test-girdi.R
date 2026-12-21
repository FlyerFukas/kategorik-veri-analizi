# Girdi denetimi, eksik değer politikası ve yardımcılar.

test_that("tablo girdisi: matrix, table, data.frame aynı sonucu verir", {
  m <- matrix(c(20, 32, 18, 5, 18, 52), 3)
  d <- as.data.frame(m)
  expect_equal(bagimsizlik_testi(m)$deger, bagimsizlik_testi(as.table(m))$deger)
  expect_equal(bagimsizlik_testi(m)$deger, bagimsizlik_testi(d)$deger)
})

test_that("geçersiz tablolar açık hata verir", {
  expect_error(bagimsizlik_testi(matrix(c(1, NA, 3, 4), 2)), "eksik değer")
  expect_error(bagimsizlik_testi(matrix(c(1, -2, 3, 4), 2)), "negatif")
  expect_error(bagimsizlik_testi(matrix(c(1.5, 2, 3, 4), 2)), "tam sayı")
  expect_error(bagimsizlik_testi(matrix(c(0, 0, 3, 4), 2)), "boş bir satır ya da sütun")
  expect_error(bagimsizlik_testi(dv$D2), "iki yönlü")
  expect_error(kismi_risk(dv$D9), "2x2")
  expect_error(bagimsizlik_testi(1:4), "matris")
  expect_error(bagimsizlik_testi(data.frame(a = c("x", "y"), b = 1:2)), "capraz_tablo")
  expect_error(iki_oran_testi(x = c(5, 12), n = c(10, 10)), "0 <= x <= n")
  expect_error(iki_oran_testi(dv$D4, alfa = 0.7), "alfa")
  expect_error(kismi_risk(dv$D5, guven = 95), "guven")
})

test_that("capraz_tablo: düzeyler korunur, eksik değer politikası açık", {
  s <- factor(c("a", "b", "a", "c"), levels = c("a", "b", "c", "d"))
  y <- c("x", "y", "x", "y")
  t <- capraz_tablo(s, y, adlar = c("grup", "sonuc"))
  expect_equal(dim(t), c(4L, 2L))       # boş "d" düzeyi kalır
  expect_equal(names(dimnames(t)), c("grup", "sonuc"))
  expect_error(capraz_tablo(c("a", NA), c("x", "y")), "eksik değer")
  t2 <- capraz_tablo(c("a", NA, "b"), c("x", "y", "y"), eksik = "dusur")
  expect_equal(attr(t2, "dusen"), 1L)
  expect_equal(sum(t2), 2)
  expect_equal(attr(capraz_tablo(c("a", NA), c("x", "y"), eksik = "cikar"), "dusen"), 1L)
  expect_error(capraz_tablo(1:3, 1:2), "aynı uzunlukta")
})

test_that("başarı sütunu adıyla ya da numarasıyla seçilir", {
  a <- kismi_risk(dv$D5, basari = "Memnun değil")
  b <- kismi_risk(dv$D5, basari = 2)
  expect_equal(a$deger, b$deger)
  expect_equal(a$ek$p1, 62 / 582)
  expect_equal(odds_orani(dv$D7, basari = 2)$deger, 1 / odds_orani(dv$D7)$deger)
  expect_error(kismi_risk(dv$D5, basari = "yok"), "basari")
})

test_that("kısmi riskte sıfır başarı gözesi 0.5 düzeltmesiyle, uyarıyla hesaplanır", {
  s <- kismi_risk(matrix(c(0, 6, 40, 34), 2))
  expect_true(s$ek$duzeltme)
  expect_false(varsayimlar_saglandi(s))
  expect_true(is.finite(s$deger))
})

test_that("küçük beklenenli 2x2'de iki oran testi Fisher önerir", {
  s <- iki_oran_testi(x = c(2, 7), n = c(12, 11))
  expect_false(varsayimlar_saglandi(s))
  expect_match(uyarilar(s), "Fisher")
  expect_equal(s$ek$fisher_p, fisher.test(matrix(c(2, 7, 10, 4), 2))$p.value)
})

test_that("Bonferroni eşiği klasik eşiğinden büyük", {
  a <- duzeltilmis_artiklar(dv$D9)
  b <- duzeltilmis_artiklar(dv$D9, cok_karsilastirma = "yok")
  expect_equal(a$ek$kritik, qnorm(1 - 0.05 / 12))
  expect_gt(a$ek$kritik, b$ek$kritik)
  expect_true(all(abs(a$ek$asanlar$artik) > a$ek$kritik))
})

test_that("güven düzeyi Türkçe ekleri", {
  expect_equal(kategorik:::guven_ek(0.95), "%95'i")
  expect_equal(kategorik:::guven_ek(0.99), "%99'u")
  expect_equal(kategorik:::guven_ek(0.90), "%90'ı")
})

test_that("sonuc nesnesi JSON'a çevrilir ve alan adları sözleşmeye uyar", {
  j <- jsonlite::fromJSON(sonuc_json(bagimsizlik_testi(dv$D9)))
  expect_true(all(c("yontem", "istatistik_adi", "deger", "se", "guven_araligi", "guven_duzeyi", "p", "etki",
                    "varsayimlar", "yorum", "ek") %in% names(j)))
  expect_equal(j$etki$ad, "Cramér V")
})
