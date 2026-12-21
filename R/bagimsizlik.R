# İki yönlü (nominal-nominal) tablolarda bağımsızlık testleri:
# Pearson ki-kare, olabilirlik oranı G^2 ve düzeltilmiş artıklara dayanan test.

# Düzeltilmiş (Haberman) artık: (f - e) / sqrt(e (1 - p_i.) (1 - p_.j)).
# Not: klasik kutu formülü paydada (1 - p_i. p_.j) yazıyor; çözümlü örnek bu doğru biçimi kullanıyor.
haberman_artik <- function(m) {
  e <- beklenen_frekans(m)
  n <- sum(m)
  (m - e) / sqrt(e * outer(1 - rowSums(m) / n, 1 - colSums(m) / n))
}

g2_istatistigi <- function(m, e) 2 * sum(ifelse(m > 0, m * log(m / e), 0))

cramer_v_yorum <- function(v) if (v < 0.1) "ihmal edilebilir" else if (v < 0.3) "zayıf" else if (v < 0.5) "orta" else "güçlü"

#' Bağımsızlık testi: Pearson ki-kare ya da olabilirlik oranı (G^2)
#'
#' H0: satır ve sütun değişkenleri bağımsız. Beklenen frekans e_ij = f_i. f_.j / n.
#' Pearson: X^2 = sum (f - e)^2 / e. G^2 = 2 sum f ln(f / e) (f = 0 gözesi 0 katkı verir).
#' İkisi de (r - 1)(c - 1) serbestlik dereceli ki-kare ile karşılaştırılır. Etki büyüklüğü Cramér V
#' (ek yöntem): sqrt(X^2 / (n (min(r, c) - 1))). `ek$artiklar` düzeltilmiş artıkları taşır; yorum
#' en büyük mutlak artıklı gözeyi ("farkı yaratan hücre") adıyla söyler.
#'
#' @param tablo İki yönlü frekans tablosu.
#' @param yontem "pearson" ya da "g2".
#' @param alfa Anlamlılık düzeyi.
#' @param yates 2x2 tabloda Yates süreklilik düzeltmesi (yalnız Pearson; varsayılan FALSE).
#' @return `sonuc`: `deger` = X^2 ya da G^2, `p`, `etki` = Cramér V, `ek`: `df`, `beklenen`, `artiklar`,
#'   `pearson`, `g2`, `kritik`.
#' @examples
#' bagimsizlik_testi(matrix(c(20, 32, 18, 5, 18, 52), 3))
#' @export
bagimsizlik_testi <- function(tablo, yontem = c("pearson", "g2"), alfa = 0.05, yates = FALSE) {
  yontem <- match.arg(yontem)
  alfa_denetle(alfa)
  m <- tablo_al(tablo)
  n <- sum(m)
  e <- beklenen_frekans(m)
  df <- (nrow(m) - 1) * (ncol(m) - 1)
  pearson <- sum((m - e)^2 / e)
  yates_uygulandi <- isTRUE(yates) && yontem == "pearson" && df == 1
  if (yates_uygulandi) pearson_test <- sum((pmax(abs(m - e) - 0.5, 0))^2 / e) else pearson_test <- pearson
  g2 <- g2_istatistigi(m, e)
  istatistik <- if (yontem == "pearson") pearson_test else g2
  p <- stats::pchisq(istatistik, df, lower.tail = FALSE)
  kritik <- stats::qchisq(1 - alfa, df)
  v <- sqrt(pearson / (n * (min(dim(m)) - 1)))
  artik <- haberman_artik(m)
  enb <- arrayInd(which.max(abs(artik)), dim(artik))
  oneri_kucuk <- if (df == 1) "2x2 için stats::fisher.test() (kesin test)." else
    "Seyrek kategorileri birleştirin ya da stats::fisher.test(simulate.p.value = TRUE) / chisq.test(simulate.p.value = TRUE) kullanın."
  varsayimlar <- list(cochran_varsayimi(e, oneri_kucuk))
  if (yontem == "g2")
    varsayimlar[[length(varsayimlar) + 1]] <- varsayim(
      "G² için n / (IJ) >= 5 (klasik koşul)", n / length(m) >= 5,
      sprintf("n / (IJ) = %s / %d = %s.", sayi(n, 8), length(m), sayi(n / length(m))),
      "Seyrek tabloda G²'nin ki-kare yaklaşımı Pearson'dan kötüdür; Pearson ya da kesin test kullanın.")
  varsayimlar[[length(varsayimlar) + 1]] <- varsayim(
    "Gözlemler bağımsız (her birim tek gözede)", NA,
    "veriyle sınanamaz; aynı birim birden çok gözeye sayıldıysa test geçersiz.",
    "Eşleştirilmiş 2x2 için stats::mcnemar.test().")
  ad <- if (yontem == "pearson") "χ²" else "G²"
  hucre <- sprintf("'%s' × '%s'", rownames(m)[enb[1]], colnames(m)[enb[2]])
  hucre_yon <- if (artik[enb] > 0) "beklenenden fazla" else "beklenenden az"
  yorum <- if (p < alfa) {
    sprintf(paste0("İki değişken bağımsız değil (%s = %s, sd = %d, %s, α = %s). İlişki %s (Cramér V = %s). ",
                   "Farkı en çok %s gözesi yaratıyor: %s gözlem %s (düzeltilmiş artık %s)."),
            ad, sayi(istatistik, 5), df, p_metni(p), sayi(alfa), cramer_v_yorum(v), sayi(v, 3),
            hucre, sayi(m[enb], 8), hucre_yon, sayi(artik[enb], 4))
  } else {
    sprintf(paste0("Bağımsızlık reddedilemedi (%s = %s, sd = %d, %s, α = %s); Cramér V = %s (%s). ",
                   "Bu, değişkenlerin bağımsız olduğunu kanıtlamaz, yalnız bu örneklemle ilişki gösterilemedi."),
            ad, sayi(istatistik, 5), df, p_metni(p), sayi(alfa), sayi(v, 3), cramer_v_yorum(v))
  }
  baslik <- if (yontem == "pearson") {
    if (yates_uygulandi) "Pearson ki-kare bağımsızlık testi (Yates düzeltmeli)" else "Pearson ki-kare bağımsızlık testi"
  } else "Olabilirlik oranı (G²) bağımsızlık testi"
  sonuc(baslik, deger = istatistik, istatistik_adi = ad, yorum = yorum, p = p,
        etki = list(ad = "Cramér V", deger = v, yorum = cramer_v_yorum(v)),
        varsayimlar = varsayimlar,
        ek = list(df = df, n = n, beklenen = e, artiklar = artik, pearson = pearson, g2 = g2,
                  kritik = kritik, yates = yates_uygulandi, frekans = m))
}

#' Düzeltilmiş artıklara dayanan bağımsızlık testi
#'
#' Her göze için D.A._ij = (f_ij - e_ij) / sqrt(e_ij (1 - p_i.)(1 - p_.j)); H0 altında yaklaşık N(0, 1).
#' En az bir |D.A.| eşiği aşarsa bağımsızlık reddedilir ve aşan gözeler ilişkinin nerede olduğunu gösterir.
#' Eşik: varsayılan Bonferroni z_{alfa / (2 r c)} (gözeler ayrı ayrı sınandığı için, literatür);
#' klasik yolu `cok_karsilastirma = "yok"` (z_{alfa/2}) ya da `esik = 2` / `esik = 3` (klasik "uygulamada" kuralı).
#'
#' @param tablo İki yönlü frekans tablosu.
#' @param alfa Anlamlılık düzeyi.
#' @param cok_karsilastirma "bonferroni" (varsayılan) ya da "yok" (klasik).
#' @param esik Doğrudan mutlak eşik (verilirse alfa ve düzeltme yok sayılır).
#' @return `sonuc`: `deger` = en büyük |D.A.|, `ek$artiklar` matris, `ek$asanlar` eşiği aşan gözeler.
#' @examples
#' duzeltilmis_artiklar(matrix(c(340, 70, 100, 240), 2))
#' @export
duzeltilmis_artiklar <- function(tablo, alfa = 0.05, cok_karsilastirma = c("bonferroni", "yok"), esik = NULL) {
  cok_karsilastirma <- match.arg(cok_karsilastirma)
  alfa_denetle(alfa)
  m <- tablo_al(tablo)
  artik <- haberman_artik(m)
  e <- beklenen_frekans(m)
  if (!is.null(esik)) {
    if (!is.numeric(esik) || length(esik) != 1 || esik <= 0) stop("esik pozitif tek bir sayı olmalı.", call. = FALSE)
    kritik <- esik
    kural <- sprintf("sabit eşik %s", sayi(esik))
  } else {
    k <- if (cok_karsilastirma == "bonferroni") length(m) else 1
    kritik <- stats::qnorm(1 - alfa / (2 * k))
    kural <- if (k > 1) sprintf("Bonferroni, %d göze: z = %s", k, sayi(kritik)) else sprintf("z_{α/2} = %s", sayi(kritik))
  }
  idx <- which(abs(artik) > kritik, arr.ind = TRUE)
  asanlar <- data.frame(satir = rownames(m)[idx[, 1]], sutun = colnames(m)[idx[, 2]],
                        gozlenen = m[idx], beklenen = e[idx], artik = artik[idx], stringsAsFactors = FALSE)
  asanlar <- asanlar[order(-abs(asanlar$artik)), , drop = FALSE]
  rownames(asanlar) <- NULL
  enb <- max(abs(artik))
  varsayimlar <- list(cochran_varsayimi(e, "Seyrek kategorileri birleştirin; artıkların normal yaklaşımı küçük beklenenlerde bozulur."))
  yorum <- if (nrow(asanlar) > 0) {
    ilk <- asanlar[1, ]
    sprintf(paste0("%d gözede |D.A.| eşiği (%s) aşıyor: bağımsızlık reddedilir. En güçlü sapma '%s' × '%s' ",
                   "(gözlenen %s, beklenen %s, D.A. = %s): bu kombinasyon bağımsızlıkta beklenenden %s."),
            nrow(asanlar), kural, ilk$satir, ilk$sutun, sayi(ilk$gozlenen, 8), sayi(ilk$beklenen, 5), sayi(ilk$artik, 4),
            if (ilk$artik > 0) "sık" else "seyrek")
  } else {
    sprintf("Hiçbir gözede |D.A.| eşiği (%s) aşmıyor (en büyük %s): bağımsızlık reddedilemedi.", kural, sayi(enb, 4))
  }
  sonuc("Düzeltilmiş artıklara dayanan bağımsızlık testi", deger = enb, istatistik_adi = "max |D.A.|", yorum = yorum,
        varsayimlar = varsayimlar,
        ek = list(artiklar = artik, beklenen = e, kritik = kritik, kural = kural, asanlar = asanlar,
                  bagimsizlik_reddedildi = nrow(asanlar) > 0))
}
