# (iki oran farkı testi) ve kısmi risk, odds oranı.

test_that("iki fabrika, klasik yolu (ayrı varyanslı se)", {
  s <- iki_oran_testi(dv$D4, se = "ayri")
  yakin(s$ek$p1, 0.15)
  yakin(s$ek$p2, 0.23)
  yakin(s$se, 0.06)
  yakin(s$deger, -1.3, 0.05)          # not: Z_H = -1.3 (yaklaşık)
  expect_lt(abs(s$deger), 1.96)       # Z_0.025 = 1.96, H0 reddedilemez
  expect_gt(s$p, 0.05)
})

test_that("iki 'özdeş' formül farklı sayı verir", {
  # Not ayrı varyanslı se formülünü ve frekans formülünü aynı test diye veriyor; frekans formülü havuzlu se'dir.
  m <- unclass(dv$D4)
  z_frekans <- sqrt(sum(m)) * (m[1, 1] * m[2, 2] - m[1, 2] * m[2, 1]) / sqrt(prod(rowSums(m), colSums(m)))
  havuzlu <- iki_oran_testi(dv$D4)
  ayri <- iki_oran_testi(dv$D4, se = "ayri")
  expect_equal(havuzlu$deger, z_frekans)                    # -1.2695
  expect_equal(round(ayri$deger, 4), -1.2608)
  expect_false(isTRUE(all.equal(havuzlu$deger, ayri$deger)))
  expect_equal(havuzlu$deger^2, unname(chisq.test(m, correct = FALSE)$statistic))  # Z^2 = Pearson
})

test_that("reddedilemeyen H0 yorumu", {
  s <- iki_oran_testi(dv$D4)
  expect_match(s$yorum, "eşit olduğunu kanıtlamaz")
  expect_true(s$guven_araligi[1] < 0 && s$guven_araligi[2] > 0)   # fark 0 ile birlikte -0.20 ... 0.04 olabilir
})

test_that("hipotez yönleri", {
  expect_equal(iki_oran_testi(dv$D4, alternatif = "kucuk")$p, pnorm(iki_oran_testi(dv$D4)$deger))
  expect_equal(iki_oran_testi(dv$D4, alternatif = "buyuk")$p, 1 - pnorm(iki_oran_testi(dv$D4)$deger))
})

test_that("vardiya x servis kısmi riski", {
  s <- kismi_risk(dv$D5)
  yakin(s$ek$p1, 0.893)
  yakin(s$ek$p2, 0.736)
  yakin(s$deger, 1.21)
  yakin(s$ek$log_kr, 0.19)
  yakin(s$se, 0.03)
  yakin(s$ek$log_aralik[1], 0.13)
  yakin(s$guven_araligi[1], 1.14)
  expect_match(s$yorum, "%21.3 fazla")   # (K.R. - 1) x 100
})

test_that("üst sınır 0.25, antilog 1.29", {
  s <- kismi_risk(dv$D5)
  expect_equal(round(s$ek$log_aralik[2], 3), 0.252)
  expect_equal(round(0.19 + 1.96 * 0.03, 2), 0.25)       # kaynağın kendi yuvarlanmış değerleriyle bile
  expect_equal(round(s$guven_araligi[2], 2), 1.29)       # not: 1.27
  expect_gt(abs(s$guven_araligi[2] - 1.27), 0.01)
})

test_that("sermaye yapısı x batma, %99 aralık", {
  s <- kismi_risk(dv$D6, guven = 0.99)
  yakin(s$ek$p1, 0.0171, 0.00005)
  yakin(s$ek$p2, 0.0094, 0.00005)
  yakin(s$deger, 1.82)
  yakin(s$ek$log_kr, 0.60)
  yakin(s$se, 0.12, 0.002)
  yakin(s$guven_araligi[2], 2.48, 0.01)
  expect_equal(round(s$ek$z, 2), 2.58)
})

test_that("alt sınır kesin 1.33", {
  s <- kismi_risk(dv$D6, guven = 0.99)
  expect_equal(round(s$guven_araligi[1], 2), 1.33)
  expect_equal(round(exp(0.60 - 2.58 * 0.12), 2), 1.34)   # kaynağın yolu: yuvarlanmış ln ve se
  # Yorum: K.R. batma olasılıklarının oranıdır, batan işletme sayılarının değil (189 / 104 = 1.817 tesadüfen yakın).
  expect_match(s$yorum, "olasılığı")
})

test_that("odds oranı ortak olasılıklardan ve frekanslardan aynı", {
  m <- unclass(dv$D7); p <- m / sum(m)
  s <- odds_orani(dv$D7)
  expect_equal(s$deger, (p[1, 1] / p[1, 2]) / (p[2, 1] / p[2, 2]))
  expect_equal(s$ek$odds_1 / s$ek$odds_2, s$deger)
})

test_that("sıfır gözede 0.5 süreklilik düzeltmesi", {
  m <- matrix(c(0, 10, 12, 8), 2)
  s <- odds_orani(m)
  expect_equal(s$deger, (0.5 * 8.5) / (12.5 * 10.5))
  expect_true(s$ek$duzeltme)
  expect_false(varsayimlar_saglandi(s))
  expect_error(odds_orani(m, duzeltme = "yok"), "Sıfır göze")
  expect_equal(odds_orani(dv$D7, duzeltme = "hep")$deger, 19.5 * 149.5 / (141.5 * 17.5))
})

test_that("yönetici x uzman bilişim odds oranı", {
  s <- odds_orani(dv$D7)
  yakin(s$deger, 1.18)
  yakin(s$ek$log_theta, 0.166, 0.001)
  yakin(s$se, 0.354, 0.001)
  yakin(s$ek$log_aralik, c(-0.527, 0.860), 0.001)
  yakin(s$guven_araligi, c(0.59, 2.36))
  expect_equal(s$ek$kr_iliskisi, s$deger)            # theta = K.R. (1 - p2) / (1 - p1)
})

test_that("aralığın üst ucu 2.36", {
  s <- odds_orani(dv$D7)
  expect_equal(round(s$guven_araligi[2], 2), 2.36)
  expect_false(isTRUE(all.equal(s$guven_araligi[2], 0.95, tolerance = 0.01)))
})

test_that("aralık 1'i içeriyor, ilişki gösterilemez; odds olasılık oranı değil", {
  s <- odds_orani(dv$D7)
  expect_true(s$guven_araligi[1] < 1 && s$guven_araligi[2] > 1)
  expect_gt(s$p, 0.05)
  expect_match(s$yorum, "bağımlılık gösterilemez")
  # Not: "kullanma olasılığı ... 1.18 kat"; olasılık oranı 1.16.
  expect_equal(round(s$ek$kismi_risk, 3), 1.160)
  expect_equal(round(kismi_risk(dv$D7)$deger, 3), 1.160)
})
