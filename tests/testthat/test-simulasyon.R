# Simülasyon: log aralıkların kapsama oranı ve bağımsızlık testinin I. tür hatası (yöntem sınaması, ek yöntem).

test_that("odds oranı ve kısmi risk %95 aralıkları gerçek değeri ~%95 kapsar", {
  set.seed(2026)
  p1 <- 0.30; p2 <- 0.18; n1 <- 220; n2 <- 260
  gercek_or <- (p1 / (1 - p1)) / (p2 / (1 - p2)); gercek_kr <- p1 / p2
  tekrar <- 2000
  kapsar <- replicate(tekrar, {
    x1 <- rbinom(1, n1, p1); x2 <- rbinom(1, n2, p2)
    m <- matrix(c(x1, x2, n1 - x1, n2 - x2), 2)
    o <- odds_orani(m)$guven_araligi; k <- kismi_risk(m)$guven_araligi
    c(o[1] <= gercek_or && gercek_or <= o[2], k[1] <= gercek_kr && gercek_kr <= k[2])
  })
  oran <- rowMeans(kapsar)
  se <- sqrt(0.95 * 0.05 / tekrar)
  expect_true(all(abs(oran - 0.95) < 4 * se), label = paste(round(oran, 4), collapse = " / "))
})

test_that("bağımsızlık altında χ² ve G² testlerinin I. tür hatası ~ α", {
  set.seed(7)
  pr <- c(0.2, 0.3, 0.5); pc <- c(0.4, 0.6)
  tekrar <- 2000
  red <- replicate(tekrar, {
    m <- matrix(rmultinom(1, 300, outer(pr, pc)), 3)
    c(bagimsizlik_testi(m)$p < 0.05, bagimsizlik_testi(m, "g2")$p < 0.05)
  })
  oran <- rowMeans(red)
  se <- sqrt(0.05 * 0.95 / tekrar)
  expect_true(all(abs(oran - 0.05) < 4 * se), label = paste(round(oran, 4), collapse = " / "))
})

test_that("iki oran testi (havuzlu) H0 altında I. tür hatası ~ α", {
  set.seed(9)
  red <- replicate(2000, {
    x <- rbinom(2, c(150, 120), 0.35)
    iki_oran_testi(x = x, n = c(150, 120))$p < 0.05
  })
  expect_true(abs(mean(red) - 0.05) < 4 * sqrt(0.05 * 0.95 / 2000), label = round(mean(red), 4))
})
