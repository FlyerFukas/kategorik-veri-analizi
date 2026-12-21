# Çapraz tablo kurma ve ortak / marjinal / koşullu olasılıklar.

#' Ham kategorik veriden çapraz tablo
#'
#' İki ya da üç kategorik değişkenden (satır, sütun, isteğe bağlı katman) frekans tablosu kurar.
#' Factor düzeyleri korunur (boş kategoriler de tabloda kalır). Eksik değer sessizce düşürülmez:
#' varsayılan `eksik = "hata"`; `"dusur"` / `"cikar"` seçilirse düşen birim sayısı `attr(, "dusen")`'e yazılır.
#'
#' @param satir,sutun Kategorik vektörler (factor, karakter, mantıksal ya da tam sayı).
#' @param katman Üçüncü değişken (üç yönlü tablo için); `NULL` ise iki yönlü.
#' @param adlar Değişken adları (satır, sütun, katman sırasıyla).
#' @param eksik "hata", "dusur" ya da "cikar".
#' @return `table` nesnesi.
#' @examples
#' capraz_tablo(c("a", "b", "a"), c("x", "x", "y"))
#' @export
capraz_tablo <- function(satir, sutun, katman = NULL, adlar = NULL, eksik = c("hata", "dusur", "cikar")) {
  eksik <- eksik_politikasi(eksik)
  degiskenler <- list(satir, sutun)
  if (!is.null(katman)) degiskenler[[3]] <- katman
  uz <- vapply(degiskenler, length, integer(1))
  if (length(unique(uz)) != 1) stop("satir, sutun ve katman aynı uzunlukta olmalı.", call. = FALSE)
  if (uz[1] == 0) stop("Veri boş.", call. = FALSE)
  na <- Reduce(`|`, lapply(degiskenler, is.na))
  if (any(na)) {
    if (eksik == "hata")
      stop(sprintf("%d birimde eksik değer var; eksik = \"dusur\" ile çıkarılabilir (sayısı kayda geçer).", sum(na)), call. = FALSE)
    degiskenler <- lapply(degiskenler, function(v) v[!na])
  }
  degiskenler <- lapply(degiskenler, function(v) if (is.factor(v)) v else factor(v))
  if (is.null(adlar)) adlar <- c("satir", "sutun", "katman")[seq_along(degiskenler)]
  if (length(adlar) != length(degiskenler)) stop("adlar değişken sayısı kadar olmalı.", call. = FALSE)
  names(degiskenler) <- adlar
  t <- do.call(table, degiskenler)
  attr(t, "dusen") <- sum(na)
  t
}

#' Ortak, marjinal ve koşullu olasılıklar
#'
#' İki yönlü frekans tablosundan ortak olasılık p_ij = f_ij / n, marjinal olasılıklar p_i. ve p_.j,
#' satır verildiğinde sütun koşullu olasılıkları p(C_j | R_i) = f_ij / f_i. ve sütun verildiğinde
#' satır koşullu olasılıkları p(R_i | C_j) = f_ij / f_.j. Yuvarlama yapılmaz.
#'
#' @param tablo İki yönlü frekans tablosu (matrix / table).
#' @return `sonuc`; `deger` = n, `ek`: `ortak`, `satir_marjinal`, `sutun_marjinal`, `kosullu_satir`
#'   (her satır toplamı 1), `kosullu_sutun` (her sütun toplamı 1).
#' @examples
#' olasiliklar(matrix(c(430, 370, 142, 130), 2))
#' @export
olasiliklar <- function(tablo) {
  m <- tablo_al(tablo)
  n <- sum(m)
  ortak <- m / n
  satir_m <- rowSums(m) / n
  sutun_m <- colSums(m) / n
  kos_satir <- m / rowSums(m)
  kos_sutun <- t(t(m) / colSums(m))
  # Satır profilleri arasındaki en büyük fark: ilişkinin kaba göstergesi (yorum için).
  fark <- apply(kos_satir, 2, function(s) max(s) - min(s))
  j <- which.max(fark)
  enb <- arrayInd(which.max(m), dim(m))
  yorum <- sprintf(paste0("n = %s birimin en kalabalık gözesi %s × %s (%s). '%s' sütununun oranı satırlar arasında ",
                          "%s ile %s arasında değişiyor (fark %s puan); fark büyükse iki değişken ilişkili olabilir, ",
                          "sınamak için bagimsizlik_testi() kullanın."),
                   sayi(n, 8), rownames(m)[enb[1]], colnames(m)[enb[2]], yuzde(ortak[enb]),
                   colnames(m)[j], yuzde(min(kos_satir[, j])), yuzde(max(kos_satir[, j])),
                   formatC(100 * fark[j], format = "f", digits = 1))
  sonuc("Çapraz tablo olasılıkları (ortak, marjinal, koşullu)", deger = n, istatistik_adi = "n", yorum = yorum,
        ek = list(ortak = ortak, satir_marjinal = satir_m, sutun_marjinal = sutun_m,
                  kosullu_satir = kos_satir, kosullu_sutun = kos_sutun, frekans = m))
}
