# Pearson ki-kare, olabilirlik oranı G^2, düzeltilmiş artıklar.

test_that("2x2 kısa formül genel formülle aynı", {
  for (m in list(dv$D8, dv$D10, dv$D4)) {
    m <- unclass(m)
    kisa <- sum(m) * (m[1, 1] * m[2, 2] - m[1, 2] * m[2, 1])^2 / prod(rowSums(m), colSums(m))
    expect_equal(bagimsizlik_testi(m)$deger, kisa)
  }
})

test_that("öğrenme yöntemi, χ² = 0.417 < 6.635", {
  s <- bagimsizlik_testi(dv$D8, alfa = 0.01)
  expect_equal(unname(s$ek$beklenen), matrix(c(24, 24, 6, 6), 2))
  yakin(s$deger, 0.417, 0.0005)
  yakin(s$ek$kritik, 6.635, 0.0005)
  expect_equal(s$ek$df, 1)
  expect_gt(s$p, 0.01)
  expect_match(s$yorum, "reddedilemedi")
})

test_that("pozisyon x memnuniyet, χ² = 29.4 > 5.991", {
  s <- bagimsizlik_testi(dv$D9)
  yakin(s$ek$beklenen, c(12, 24.13, 33.7, 13, 25.8, 36.2), 0.1)
  yakin(s$deger, 29.4, 0.15)
  yakin(s$ek$kritik, 5.991, 0.0005)
  expect_equal(s$ek$df, 2)
  expect_lt(s$p, 0.05)
})

test_that("e31 = 33.79, χ² = 29.30", {
  s <- bagimsizlik_testi(dv$D9)
  expect_equal(round(s$ek$beklenen[3, 1], 2), 33.79)
  expect_equal(round(s$deger, 2), 29.30)
  # Kaynağın yuvarlanmış beklenenleriyle 29.4 çıkar:
  f <- c(20, 5, 32, 18, 18, 52); e <- c(12, 13, 24.13, 25.8, 33.7, 36.2)
  expect_equal(round(sum((f - e)^2 / e), 1), 29.4)
})

test_that("oy tercihi, G² = 230.36 > 3.841", {
  s <- bagimsizlik_testi(dv$D10, yontem = "g2")
  yakin(s$ek$beklenen, c(240.53, 169.47, 199.47, 140.53))
  yakin(s$deger, 230.36, 0.01)
  yakin(s$ek$kritik, 3.841, 0.0005)
  expect_true(varsayimlar_saglandi(s))   # n / (IJ) = 187.5 >= 5
  expect_match(s$yorum, "bağımsız değil")
})

test_that("n / (IJ) < 5 iken G² varsayımı bozulur", {
  s <- bagimsizlik_testi(matrix(c(3, 2, 1, 4, 2, 3), 2), yontem = "g2")
  expect_false(varsayimlar_saglandi(s))
})

test_that("düzeltilmiş artık formülü", {
  m <- unclass(dv$D10); n <- sum(m); e <- outer(rowSums(m), colSums(m)) / n
  pi <- rowSums(m) / n; pj <- colSums(m) / n
  kutu <- (m - e) / sqrt(e * (1 - outer(pi, pj)))
  dogru <- duzeltilmis_artiklar(dv$D10)$ek$artiklar
  expect_equal(unname(dogru), unname(chisq.test(m, correct = FALSE)$stdres))
  expect_equal(round(kutu[1, 1], 2), 7.78)      # kutudaki formül: 7.78
  expect_equal(round(dogru[1, 1], 3), 14.816)   # kaynağın çözümü (14.94) doğru formülü kullanıyor
})

test_that("düzeltilmiş artıklar, klasik kuralı z_{α/2}", {
  s <- duzeltilmis_artiklar(dv$D10, cok_karsilastirma = "yok")
  yakin(s$ek$artiklar, c(14.94, -14.84, -14.82, 14.74), 0.13)
  expect_equal(round(s$ek$kritik, 2), 1.96)
  expect_true(s$ek$bagimsizlik_reddedildi)
  expect_equal(nrow(s$ek$asanlar), 4)
  expect_true(duzeltilmis_artiklar(dv$D10, esik = 3)$ek$bagimsizlik_reddedildi)   # "2 veya 3'ü aşması"
})

test_that("2x2'de dört artık eşit (±14.816)", {
  a <- duzeltilmis_artiklar(dv$D10)$ek$artiklar
  expect_equal(abs(a[1, 1]), abs(a[1, 2]))
  expect_equal(abs(a[1, 1]), abs(a[2, 2]))
  expect_equal(round(abs(a[1, 1]), 3), 14.816)
  expect_equal(a[1, 1]^2, bagimsizlik_testi(dv$D10)$deger)   # 2x2: D.A.^2 = Pearson χ²

  yakin((340 - 240.53) / sqrt(240.53 * (1 - 0.59) * (1 - 0.55)), 14.94, 0.015)
})

test_that("koşul gözlenen değil beklenen frekansla denetlenir", {
  # Gözlenen gözelerin biri 5'ten küçük (4) ama tüm beklenenler >= 5: Cochran sağlanır.
  m <- matrix(c(4, 16, 26, 14), 2)
  s <- bagimsizlik_testi(m)
  expect_lt(min(m), 5)
  expect_gte(min(s$ek$beklenen), 5)
  expect_true(varsayimlar_saglandi(s))
  # Beklenenlerin %50'si 5'ten küçük olan tablo: koşul bozulur, öneri Fisher kesin testi.
  m2 <- matrix(c(5, 0, 5, 30), 2)
  s2 <- bagimsizlik_testi(m2)
  expect_false(varsayimlar_saglandi(s2))
  expect_match(uyarilar(s2), "fisher.test")
})
