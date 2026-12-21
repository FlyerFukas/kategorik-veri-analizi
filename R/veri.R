# taki çözümlü örneklerin frekans tabloları (test ve örnekler için).

tablo2 <- function(f, satir, sutun, ad_satir, ad_sutun) {
  m <- matrix(f, length(satir), length(sutun), byrow = TRUE)
  dn <- list(satir, sutun)
  names(dn) <- c(ad_satir, ad_sutun)
  dimnames(m) <- dn
  as.table(m)
}

#' Örnek tablolar
#'
#' Adlar: `D1` (2x2 bölüm × başarı), `D2` (2x2x2 cinsiyet / kadro / görüş),
#' `D3` (cinsiyet × başarı), `D4` (iki fabrika), `D5` (vardiya × servis),
#' `D6` (sermaye × batma), `D7` (yönetici × bilişim), `D8` (öğrenme yöntemi),
#' `D9` (pozisyon × memnuniyet), `D10` (oy tercihi).
#' @return Adlandırılmış `table` listesi.
#' @export
ornek_verileri <- function() {
  d2 <- array(c(15, 25, 3, 5, 21, 18, 1, 2), dim = c(2, 2, 2),
              dimnames = list(kadro = c("Öğr. üyesi", "Arş. gör."), gorus = c("Etkin", "Etkin değil"),
                              cinsiyet = c("Kadın", "Erkek")))
  list(
    D1 = tablo2(c(42, 8, 30, 10), c("Sayısal", "Sözel"), c("Başarılı", "Başarısız"), "bolum", "basari"),
    D2 = as.table(d2),
    D3 = tablo2(c(430, 142, 370, 130), c("Kadın", "Erkek"), c("Başarılı", "Başarısız"), "cinsiyet", "basari"),
    D4 = tablo2(c(13, 73, 17, 57), c("1. fabrika", "2. fabrika"), c("Hatalı", "Sağlam"), "fabrika", "durum"),
    D5 = tablo2(c(520, 62, 375, 134), c("Vardiyalı", "Vardiyasız"), c("Memnun", "Memnun değil"), "vardiya", "memnuniyet"),
    D6 = tablo2(c(189, 10845, 104, 10933), c("Yerli", "Yabancı"), c("Batan", "Batmayan"), "sermaye", "durum"),
    D7 = tablo2(c(19, 141, 17, 149), c("Profesyonel yönetici", "İşletme sahibi"), c("Var", "Yok"), "yonetici", "bilisim"),
    D8 = tablo2(c(23, 7, 25, 5), c("Geleneksel", "Deneysel"), c("Doğru", "Yanlış"), "yontem", "program"),
    D9 = tablo2(c(20, 5, 32, 18, 18, 52), c("Üst düzey yönetici", "Orta düzey yönetici", "Satış temsilcisi"),
                c("Memnun", "Memnun değil"), "pozisyon", "memnuniyet"),
    D10 = tablo2(c(340, 100, 70, 240), c("İlk kez", "Daha önce kullanmış"), c("Adaya", "Partiye"), "deneyim", "oy")
  )
}
