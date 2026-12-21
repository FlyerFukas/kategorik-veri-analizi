# (2x2) tablolarda oranların karşılaştırılması:
# iki kitle oranı farkının testi, kısmi risk (göreli risk) ve odds (üstünlük) oranı.
#
# Ortak düzen: satırlar iki grup (iki örneklem), "başarı" ilgilenilen sütun (varsayılan 1. sütun).
# p_1 = f_11 / f_1.  (1. satırda başarı oranı), p_2 = f_21 / f_2.

# x = c(x1, x2), n = c(n1, n2) verilirse 2x2 tabloya çevirir.
iki_grup_tablosu <- function(tablo, x, n, basari) {
  if (!is.null(tablo)) return(basari_sirala(tablo_al(tablo, ikili = TRUE), basari))
  if (is.null(x) || is.null(n)) stop("tablo ya da x ve n verilmeli.", call. = FALSE)
  if (length(x) != 2 || length(n) != 2 || anyNA(c(x, n)) || any(x < 0) || any(n <= 0) || any(x > n) ||
      !tam_sayi_mi(c(x, n)))
    stop("x ve n iki elemanlı, 0 <= x <= n tam sayılar olmalı.", call. = FALSE)
  tablo_al(matrix(c(x, n - x), 2, dimnames = list(c("1. örneklem", "2. örneklem"), c("başarı", "başarısızlık"))),
           ikili = TRUE)
}

#' İki kitle oranı arasındaki farkın testi
#'
#' H0: P1 = P2. Test istatistiği Z = (p1 - p2) / se. Varsayılan `se = "havuzlu"`: H0 altında ortak oran
#' p = (x1 + x2) / (n1 + n2) ile se = sqrt(p q (1/n1 + 1/n2)); bu, klasik frekans formülü
#' sqrt(n)(f11 f22 - f12 f21) / sqrt(f1. f2. f.1 f.2) ile özdeştir ve Z^2 = Pearson ki-kare (prop.test, düzeltmesiz).
#' Klasik yolu `se = "ayri"`: sqrt(p1 q1 / n1 + p2 q2 / n2).
#' Fark için güven aralığı her iki durumda ayrı varyanslı (Wald) kurulur.
#'
#' @param tablo 2x2 frekans tablosu (satırlar iki grup). Ya da `x`, `n`.
#' @param x,n Başarı sayıları ve örneklem büyüklükleri, `c(grup1, grup2)`.
#' @param alternatif "iki_yonlu" (P1 != P2), "kucuk" (P1 < P2) ya da "buyuk" (P1 > P2).
#' @param se "havuzlu" (varsayılan, literatür) ya da "ayri" (klasik yolu).
#' @param alfa Anlamlılık düzeyi; aralık 1 - alfa güvenle kurulur.
#' @param basari Başarı sütunu (numara ya da ad).
#' @return `sonuc`: `deger` = Z, `p`, fark için `guven_araligi`, `etki` = Cohen h.
#' @examples
#' iki_oran_testi(x = c(13, 17), n = c(86, 74))
#' @export
iki_oran_testi <- function(tablo = NULL, x = NULL, n = NULL, alternatif = c("iki_yonlu", "kucuk", "buyuk"),
                           se = c("havuzlu", "ayri"), alfa = 0.05, basari = 1) {
  alternatif <- match.arg(alternatif)
  se_turu <- match.arg(se)
  alfa_denetle(alfa)
  m <- iki_grup_tablosu(tablo, x, n, basari)
  n_i <- rowSums(m)
  p1 <- m[1, 1] / n_i[1]
  p2 <- m[2, 1] / n_i[2]
  p_ort <- sum(m[, 1]) / sum(m)
  se_havuzlu <- sqrt(p_ort * (1 - p_ort) * (1 / n_i[1] + 1 / n_i[2]))
  se_ayri <- sqrt(p1 * (1 - p1) / n_i[1] + p2 * (1 - p2) / n_i[2])
  se_test <- if (se_turu == "havuzlu") se_havuzlu else se_ayri
  if (se_test == 0) stop("Standart hata 0 (iki grupta da oran 0 ya da 1); Z tanımsız, fisher.test() kullanın.", call. = FALSE)
  z <- unname((p1 - p2) / se_test)
  p <- switch(alternatif, iki_yonlu = 2 * stats::pnorm(-abs(z)), kucuk = stats::pnorm(z), buyuk = stats::pnorm(-z))
  zk <- stats::qnorm(1 - alfa / 2)
  aralik <- unname((p1 - p2) + c(-1, 1) * zk * se_ayri)
  h <- unname(2 * asin(sqrt(p1)) - 2 * asin(sqrt(p2)))
  h_yorum <- if (abs(h) < 0.2) "ihmal edilebilir" else if (abs(h) < 0.5) "küçük" else if (abs(h) < 0.8) "orta" else "büyük"
  e <- beklenen_frekans(m)
  fisher_alt <- switch(alternatif, iki_yonlu = "two.sided", kucuk = "less", buyuk = "greater")
  fisher_p <- stats::fisher.test(m, alternative = fisher_alt)$p.value
  varsayimlar <- list(
    varsayim("Büyük örneklem (normal yaklaşım)", min(e) >= 5,
             sprintf("en küçük beklenen frekans %s (koşul: n_i p_i ve n_i q_i >= 5).", sayi(min(e))),
             sprintf("Fisher kesin testi kullanın (ek$fisher_p = %s).", sayi(fisher_p))),
    varsayim("İki grup bağımsız rasgele örneklem", NA,
             "veriyle sınanamaz; aynı birimler iki kez ölçüldüyse (önce / sonra) bu test geçersiz.",
             "Eşleştirilmiş oranlar için McNemar testi (stats::mcnemar.test).")
  )
  aralik <- pmin(pmax(aralik, -1), 1)  # oran farkı [-1, 1] dışına çıkamaz
  red <- p < alfa
  satir <- rownames(m)
  yorum <- if (red) {
    sprintf(paste0("'%s' için oran %s, '%s' için %s: fark %s puan ve α = %s düzeyinde anlamlı (Z = %s, %s). ",
                   "Etki %s (Cohen h = %s); bu yöntemle kurulan aralıkların %s gerçek farkı kapsar: [%s, %s]."),
            satir[1], yuzde(p1), satir[2], yuzde(p2), formatC(100 * (p1 - p2), format = "f", digits = 1),
            sayi(alfa), sayi(z), p_metni(p), h_yorum, sayi(h, 3), guven_ek(1 - alfa),
            sayi(aralik[1], 3), sayi(aralik[2], 3))
  } else {
    sprintf(paste0("'%s' için oran %s, '%s' için %s; fark α = %s düzeyinde anlamlı değil (Z = %s, %s). ",
                   "Bu, iki kitle oranının eşit olduğunu kanıtlamaz: %s güvenle fark [%s, %s] aralığında olabilir ",
                   "(bu yöntemle kurulan aralıkların %s gerçek farkı kapsar)."),
            satir[1], yuzde(p1), satir[2], yuzde(p2), sayi(alfa), sayi(z), p_metni(p), yuzde(1 - alfa, 0),
            sayi(aralik[1], 3), sayi(aralik[2], 3), guven_ek(1 - alfa))
  }
  sonuc(sprintf("İki kitle oranı farkının Z testi (%s standart hata)", if (se_turu == "havuzlu") "havuzlu" else "ayrı varyanslı"),
        deger = z, istatistik_adi = "Z", yorum = yorum, se = unname(se_test), p = p,
        guven_araligi = aralik, guven_duzeyi = 1 - alfa,
        etki = list(ad = "Cohen h", deger = h, yorum = h_yorum),
        varsayimlar = varsayimlar,
        ek = list(p1 = unname(p1), p2 = unname(p2), fark = unname(p1 - p2), se_havuzlu = unname(se_havuzlu),
                  se_ayri = unname(se_ayri), z_kritik = if (alternatif == "iki_yonlu") zk else stats::qnorm(1 - alfa),
                  alternatif = alternatif, fisher_p = fisher_p, beklenen = e))
}

#' Kısmi risk (göreli risk) ve güven aralığı
#'
#' K.R. = p1 / p2: 1. gruptaki "başarı" olasılığının 2. gruptakinin kaç katı olduğu. (K.R. - 1) x 100,
#' p1'in p2'den yüzde kaç fazla (ya da az) olduğudur. Aralık log ölçekte kurulur:
#' ln(p1/p2) -/+ z sqrt((1-p1)/(n1 p1) + (1-p2)/(n2 p2)), sonra üstel alınır.
#' Başarı gözelerinden biri 0 ise ln tanımsızdır: her gözeye 0.5 eklenir ve varsayım bozuk işaretlenir (ek yöntem).
#'
#' @param tablo 2x2 frekans tablosu (satırlar iki grup).
#' @param guven Güven düzeyi.
#' @param basari Başarı sütunu (numara ya da ad).
#' @return `sonuc`: `deger` = K.R., log ölçek `se`, `guven_araligi`, H0: K.R. = 1 için Wald `p`.
#' @examples
#' kismi_risk(matrix(c(520, 375, 62, 134), 2))
#' @export
kismi_risk <- function(tablo, guven = 0.95, basari = 1) {
  m <- basari_sirala(tablo_al(tablo, ikili = TRUE), basari)
  z <- z_guven(guven)
  duzeltildi <- any(m[, 1] == 0)
  mh <- if (duzeltildi) m + 0.5 else m
  n_i <- rowSums(mh)
  p1 <- mh[1, 1] / n_i[1]
  p2 <- mh[2, 1] / n_i[2]
  kr <- unname(p1 / p2)
  se_log <- unname(sqrt((1 - p1) / (n_i[1] * p1) + (1 - p2) / (n_i[2] * p2)))
  log_aralik <- log(kr) + c(-1, 1) * z * se_log
  aralik <- exp(log_aralik)
  p <- 2 * stats::pnorm(-abs(log(kr) / se_log))
  oo <- unname((p1 / (1 - p1)) / (p2 / (1 - p2)))
  varsayimlar <- list(
    varsayim("Başarı gözelerinde sıfır yok", !duzeltildi,
             if (duzeltildi) "bir grupta hiç başarı yok; tüm gözelere 0.5 eklendi (ek yöntem)." else "iki grupta da en az bir başarı var.",
             "Sıfır göze varsa kesin yöntem tercih edin (ör. fisher.test ile odds oranı aralığı)."),
    varsayim("Log K.R. için normal yaklaşım", min(m) >= 5,
             sprintf("en küçük göze frekansı %s (kaba sınır 5).", sayi(min(m))),
             "Küçük gözelerde aralık güvenilmez; score / kesin aralık (ör. epitools::riskratio) kullanın."),
    varsayim("İki grup bağımsız rasgele örneklem (ya da ileriye dönük izleme)", NA,
             "veriyle sınanamaz; vaka-kontrol tasarımında satır oranları kitleyi temsil etmez, K.R. değil odds oranı kullanılır.",
             "Vaka-kontrol verisinde odds_orani().")
  )
  satir <- rownames(m)
  basari_adi <- colnames(m)[1]
  degisim <- if (kr >= 1) sprintf("%s fazla", yuzde(kr - 1)) else sprintf("%s az", yuzde(1 - kr))
  anlam <- if (aralik[1] > 1 || aralik[2] < 1) "Aralık 1'i içermiyor: iki grubun riski farklı." else
    "Aralık 1'i içeriyor: bu veriyle iki grubun riskinin farklı olduğu gösterilemez."
  yorum <- sprintf(paste0("'%s' grubunda '%s' olasılığı (%s), '%s' grubundakinin (%s) %s katı, yani %s. ",
                          "Bu yöntemle kurulan aralıkların %s gerçek K.R.'yi kapsar: [%s, %s]. %s"),
                   satir[1], basari_adi, yuzde(p1), satir[2], yuzde(p2), sayi(kr, 4), degisim,
                   guven_ek(guven), sayi(aralik[1], 4), sayi(aralik[2], 4), anlam)
  sonuc("Kısmi risk (göreli risk, log aralık)", deger = kr, istatistik_adi = "K.R.", yorum = yorum,
        se = se_log, guven_araligi = aralik, guven_duzeyi = guven, p = p,
        etki = list(ad = "K.R.", deger = kr, yorum = degisim),
        varsayimlar = varsayimlar,
        ek = list(p1 = unname(p1), p2 = unname(p2), log_kr = log(kr), se_log = se_log, log_aralik = log_aralik,
                  odds_orani = oo, duzeltme = duzeltildi, z = z))
}

#' Odds (üstünlük) oranı ve güven aralığı
#'
#' theta = (f11 f22) / (f12 f21) = Odds_1 / Odds_2, Odds_i = başarı / başarısızlık (i. satırda).
#' Bağımsızlıkta theta = 1. Aralık log ölçekte (Woolf): ln(theta) -/+ z sqrt(1/f11 + 1/f12 + 1/f21 + 1/f22).
#' Sıfır göze varsa her gözeye 0.5 ekler (Haldane-Anscombe düzeltmesi).
#'
#' @param tablo 2x2 frekans tablosu.
#' @param guven Güven düzeyi.
#' @param duzeltme "otomatik" (yalnız sıfır göze varsa 0.5 ekle), "yok" ya da "hep" (her zaman 0.5 ekle).
#' @param basari Başarı sütunu (numara ya da ad).
#' @return `sonuc`: `deger` = theta, log ölçek `se`, `guven_araligi`, H0: theta = 1 için Wald `p`.
#' @examples
#' odds_orani(matrix(c(19, 17, 141, 149), 2))
#' @export
odds_orani <- function(tablo, guven = 0.95, duzeltme = c("otomatik", "yok", "hep"), basari = 1) {
  duzeltme <- match.arg(duzeltme)
  m <- basari_sirala(tablo_al(tablo, ikili = TRUE), basari)
  z <- z_guven(guven)
  sifir <- any(m == 0)
  if (sifir && duzeltme == "yok")
    stop("Sıfır göze var: odds oranı 0 ya da sonsuz; duzeltme = \"otomatik\" ya da fisher.test() kullanın.", call. = FALSE)
  eklendi <- duzeltme == "hep" || (duzeltme == "otomatik" && sifir)
  mh <- if (eklendi) m + 0.5 else m
  theta <- (mh[1, 1] * mh[2, 2]) / (mh[1, 2] * mh[2, 1])
  se_log <- sqrt(sum(1 / mh))
  log_aralik <- log(theta) + c(-1, 1) * z * se_log
  aralik <- exp(log_aralik)
  p <- 2 * stats::pnorm(-abs(log(theta) / se_log))
  p1 <- m[1, 1] / sum(m[1, ])
  p2 <- m[2, 1] / sum(m[2, ])
  kr <- p1 / p2
  varsayimlar <- list(
    varsayim("Sıfır göze yok", !sifir,
             if (sifir) "sıfır göze var; tüm gözelere 0.5 eklendi (Haldane-Anscombe düzeltmesi)." else "tüm gözeler pozitif.",
             "Kesin koşullu aralık için stats::fisher.test()."),
    varsayim("Log odds oranı için normal yaklaşım", min(m) >= 5,
             sprintf("en küçük göze frekansı %s (kaba sınır 5).", sayi(min(m))),
             "Küçük gözelerde stats::fisher.test() kesin aralığını kullanın.")
  )
  satir <- rownames(m)
  anlam <- if (aralik[1] > 1 || aralik[2] < 1) "Aralık 1'i içermiyor: iki değişken bağımlı." else
    "Aralık 1'i içeriyor: bu veriyle iki değişken arasında bağımlılık gösterilemez."
  yorum <- sprintf(paste0("'%s' grubunun '%s' odds'u, '%s' grubununkinin %s katı. Bu yöntemle kurulan aralıkların %s ",
                          "gerçek odds oranını kapsar: [%s, %s]. %s Odds oranı olasılık oranı değildir; olasılık oranı ",
                          "(K.R.) %s (olay seyrekse ikisi yakınlaşır)."),
                   satir[1], colnames(m)[1], satir[2], sayi(theta, 4), guven_ek(guven),
                   sayi(aralik[1], 4), sayi(aralik[2], 4), anlam, sayi(kr, 4))
  sonuc("Odds (üstünlük) oranı (log aralık, Woolf)", deger = theta, istatistik_adi = "θ", yorum = yorum,
        se = se_log, guven_araligi = aralik, guven_duzeyi = guven, p = p,
        etki = list(ad = "ln θ", deger = log(theta),
                    yorum = if (theta > 1) sprintf("'%s' lehine", satir[1]) else if (theta < 1) sprintf("'%s' lehine", satir[2]) else "ilişki yok"),
        varsayimlar = varsayimlar,
        ek = list(odds_1 = mh[1, 1] / mh[1, 2], odds_2 = mh[2, 1] / mh[2, 2], log_theta = log(theta),
                  se_log = se_log, log_aralik = log_aralik, kismi_risk = kr, p1 = p1, p2 = p2,
                  kr_iliskisi = kr * (1 - p2) / (1 - p1), duzeltme = eklendi))
}
