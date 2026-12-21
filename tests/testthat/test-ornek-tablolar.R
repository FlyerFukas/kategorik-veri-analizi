# çapraz tablo kurma, ortak / marjinal / koşullu olasılıklar.

test_that("tek yönlü tablo, 900 mavi / 300 beyaz yakalı", {
  t <- table(factor(rep(c("Mavi yakalı", "Beyaz yakalı"), c(900, 300)), levels = c("Mavi yakalı", "Beyaz yakalı")))
  expect_equal(as.vector(t), c(900, 300))
  expect_equal(sum(t), 1200)
})

test_that("90 öğrencinin 2x2 tablosu sözel bilgiden kurulur", {
  # 90 öğrenci, 50 sayısal, 72 başarılı ve bunların 30'u sözel.
  sayisal_basarili <- 72 - 30
  m <- matrix(c(sayisal_basarili, 50 - sayisal_basarili, 30, (90 - 50) - 30), 2, byrow = TRUE)
  expect_equal(m, unclass(dv$D1), ignore_attr = TRUE)
  expect_equal(sum(dv$D1), 90)
})

test_that("üç yönlü tablo, üçüncü katman", {
  # Metin: X, Y, Z ikişer kategorili -> (2x2x2). Çizilen tabloda Z1, Z2, Z3 var (2x2x3), metindeki f_113 de 3. Z'yi kullanıyor.
  set.seed(1)
  x <- sample(1:2, 60, TRUE); y <- sample(1:2, 60, TRUE)
  t222 <- capraz_tablo(x, y, sample(1:2, 60, TRUE))
  t223 <- capraz_tablo(x, y, rep(1:3, 20))
  expect_equal(as.vector(dim(t222)), c(2, 2, 2))
  expect_equal(as.vector(dim(t223)), c(2, 2, 3))  # f_113 ancak bu tabloda vardır
})

test_that("üç yönlü tablo sözel bilgiden kurulur", {
  ogr_uyesi <- 40; ars_gor <- 50
  kadin_ou <- ogr_uyesi - 22; kadin_ag <- ars_gor - 20
  beklenen <- c(15, kadin_ag - 5, kadin_ou - 15, 5, 21, 18, 22 - 21, 20 - 18)
  # 3 = kadın öğr. üyesi etkin değil, 5 = kadın arş. gör. etkin değil (25 etkin)
  expect_equal(kadin_ag - 25, 5)
  expect_equal(as.vector(dv$D2), c(15, 25, 3, 5, 21, 18, 1, 2))
  expect_equal(sum(dv$D2), 90)
  expect_equal(as.vector(dim(dv$D2)), c(2, 2, 2))   # başlıktaki (2x2x3) değil
})

test_that("kadın arş. gör. oranları 0.6 ve 0.33", {
  kadro_cinsiyet <- margin.table(dv$D2, c(1, 3))     # kadro x cinsiyet
  o <- olasiliklar(kadro_cinsiyet)
  expect_equal(o$ek$kosullu_satir["Arş. gör.", "Kadın"], 0.6)    # tüm arş. gör. içinde
  yakin(o$ek$ortak["Arş. gör.", "Kadın"], 0.33)                    # tüm öğretim elemanları içinde
})

test_that("ortak ve marjinal olasılıklar (n = 1072)", {
  o <- olasiliklar(dv$D3)
  yakin(o$ek$ortak, c(0.40, 0.35, 0.13, 0.12))   # sütun sırası: p11, p21, p12, p22
  expect_equal(sum(o$ek$ortak), 1)
  yakin(o$ek$satir_marjinal, c(0.53, 0.47))
  yakin(o$ek$sutun_marjinal, c(0.75, 0.25))
  expect_equal(sum(o$ek$satir_marjinal), 1)
  expect_equal(o$deger, 1072)
})

test_that("koşullu olasılıklar", {
  o <- olasiliklar(dv$D3)
  yakin(o$ek$kosullu_satir["Kadın", ], c(0.75, 0.25))
  yakin(o$ek$kosullu_satir["Erkek", ], c(0.74, 0.26))
  yakin(o$ek$kosullu_sutun[, "Başarılı"], c(0.54, 0.46))
  yakin(o$ek$kosullu_sutun[, "Başarısız"], c(0.52, 0.48))
  expect_equal(unname(rowSums(o$ek$kosullu_satir)), c(1, 1))
  expect_equal(unname(colSums(o$ek$kosullu_sutun)), c(1, 1))
})
