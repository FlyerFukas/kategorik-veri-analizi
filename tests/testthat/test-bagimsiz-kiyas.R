# Bağımsız kaynaklarla kıyas: stats::chisq.test, prop.test, fisher.test, glm (lojistik, log-binom, Poisson
# log-doğrusal), MASS::loglm, vcd::assocstats. Klasik tabloları + rasgele tablolar.

rasgele_tablolar <- function(k, r, c, seed) {
  set.seed(seed)
  lapply(seq_len(k), function(i) matrix(rpois(r * c, runif(1, 8, 60)) + 1, r, c))
}

test_that("Pearson χ², beklenenler ve düzeltilmiş artıklar chisq.test ile birebir", {
  for (m in c(lapply(dv[c("D1", "D3", "D4", "D5", "D7", "D8", "D9", "D10")], unclass),
              rasgele_tablolar(10, 3, 4, 11), rasgele_tablolar(5, 2, 2, 12))) {
    r <- suppressWarnings(chisq.test(m, correct = FALSE))
    s <- bagimsizlik_testi(m)
    expect_equal(s$deger, unname(r$statistic), tolerance = 1e-12)
    expect_equal(s$p, r$p.value, tolerance = 1e-10)
    expect_equal(unname(s$ek$beklenen), unname(r$expected), tolerance = 1e-12)
    expect_equal(unname(s$ek$artiklar), unname(r$stdres), tolerance = 1e-10)
  }
})

test_that("Yates düzeltmesi chisq.test(correct = TRUE) ile aynı", {
  for (m in lapply(dv[c("D4", "D8", "D7")], unclass)) {
    expect_equal(bagimsizlik_testi(m, yates = TRUE)$deger, unname(chisq.test(m)$statistic), tolerance = 1e-12)
  }
})

test_that("G² = Poisson log-doğrusal bağımsızlık modelinin sapması (glm ve MASS::loglm)", {
  skip_if_not_installed("MASS")
  for (m in c(lapply(dv[c("D3", "D9", "D10")], unclass), rasgele_tablolar(5, 3, 3, 21))) {
    d <- as.data.frame(as.table(m)); names(d)[1:2] <- c("Var1", "Var2")
    g <- glm(Freq ~ Var1 + Var2, family = poisson, data = d)
    s <- bagimsizlik_testi(m, yontem = "g2")
    expect_equal(s$deger, deviance(g), tolerance = 1e-9)
    expect_equal(s$ek$df, df.residual(g))
    expect_equal(s$deger, MASS::loglm(~ 1 + 2, m)$lrt, tolerance = 1e-9)
  }
})

test_that("Cramér V ve G² vcd::assocstats ile aynı", {
  skip_if_not_installed("vcd")
  for (m in c(lapply(dv[c("D9", "D10", "D5")], unclass), rasgele_tablolar(5, 4, 3, 31))) {
    a <- vcd::assocstats(m)
    s <- bagimsizlik_testi(m)
    expect_equal(s$etki$deger, a$cramer, tolerance = 1e-12)
    expect_equal(s$ek$g2, a$chisq_tests["Likelihood Ratio", "X^2"], tolerance = 1e-10)
  }
})

test_that("İki oran testi (havuzlu) Z² = prop.test; ayrı se Wald aralığı elle", {
  for (m in c(lapply(dv[c("D4", "D5", "D6", "D7", "D8")], unclass), rasgele_tablolar(8, 2, 2, 41))) {
    s <- iki_oran_testi(m)
    pt <- prop.test(m, correct = FALSE)
    expect_equal(s$deger^2, unname(pt$statistic), tolerance = 1e-10)
    expect_equal(s$p, pt$p.value, tolerance = 1e-10)
    expect_equal(s$guven_araligi, pt$conf.int[1:2], tolerance = 1e-10)   # prop.test düzeltmesiz aralığı Wald
    expect_equal(s$ek$fisher_p, fisher.test(m)$p.value)
  }
})

test_that("Odds oranı ve log SE lojistik regresyonla (glm logit) birebir", {
  for (m in c(lapply(dv[c("D4", "D5", "D6", "D7", "D8", "D10")], unclass), rasgele_tablolar(8, 2, 2, 51))) {
    d <- data.frame(grup = factor(c("a", "b"), levels = c("b", "a")), basari = m[, 1], basarisiz = m[, 2])
    g <- glm(cbind(basari, basarisiz) ~ grup, family = binomial, data = d)
    s <- odds_orani(m)
    expect_equal(log(s$deger), unname(coef(g)[2]), tolerance = 1e-8)
    expect_equal(s$se, unname(sqrt(diag(vcov(g)))[2]), tolerance = 1e-6)
  }
})

test_that("Odds oranı aralığı vcd::oddsratio (Woolf) ile aynı", {
  skip_if_not_installed("vcd")
  for (m in lapply(dv[c("D5", "D7", "D10")], unclass)) {
    o <- vcd::oddsratio(m, log = FALSE)
    expect_equal(odds_orani(m)$guven_araligi, unname(confint(o)[1, ]), tolerance = 1e-10)
  }
})

test_that("Kısmi risk ve log SE log-bağlantılı binom glm ile birebir", {
  for (m in c(lapply(dv[c("D4", "D5", "D6", "D7")], unclass), rasgele_tablolar(6, 2, 2, 61))) {
    d <- data.frame(grup = factor(c("a", "b"), levels = c("b", "a")), basari = m[, 1], basarisiz = m[, 2])
    p0 <- m[2, 1] / sum(m[2, ])
    g <- suppressWarnings(glm(cbind(basari, basarisiz) ~ grup, family = binomial(link = "log"), data = d,
                              start = c(log(p0), 0)))
    s <- kismi_risk(m)
    expect_equal(log(s$deger), unname(coef(g)[2]), tolerance = 1e-7)
    expect_equal(s$se, unname(sqrt(diag(vcov(g)))[2]), tolerance = 1e-5)
  }
})
