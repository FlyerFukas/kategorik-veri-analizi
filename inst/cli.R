# JSON köprüsü: Python ya da başka bir dilden kategorik fonksiyonlarını çağırır.
#
#   Rscript cli.R girdi.json        (ya da "-" ile standart girişten)
#
# Girdi: {"islem": "<fonksiyon adı>", "argumanlar": {...}}
# Çıktı: sonuc nesnesinin JSON'u. Hata: {"hata": "<mesaj>"} ve çıkış kodu 1.
#
# Tablo satır satır yazılır: "tablo": [[340, 100], [70, 240]]. İsteğe bağlı kategori adları:
# "adlar": {"satir": ["İlk kez", "Daha önce"], "sutun": ["Adaya", "Partiye"]}.
# Matrisler (beklenen, artıklar, olasılıklar) JSON'da yine satır satır dizi olarak döner.

IZINLI <- c("olasiliklar", "iki_oran_testi", "kismi_risk", "odds_orani", "bagimsizlik_testi",
            "duzeltilmis_artiklar")

paketi_yukle <- function() {
  if (suppressWarnings(requireNamespace("kategorik", quietly = TRUE))) return(asNamespace("kategorik"))
  # Kurulmamış geliştirme kopyası: inst/../R altındaki dosyalar.
  betik <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  kok <- normalizePath(file.path(dirname(betik), ".."), mustWork = FALSE)
  ortam <- new.env()
  for (f in list.files(file.path(kok, "R"), "\\.R$", full.names = TRUE)) sys.source(f, ortam, keep.source = FALSE)
  ortam
}

yaz <- function(metin) writeLines(enc2utf8(as.character(metin)), stdout(), useBytes = TRUE)

calistir <- function() {
  arg <- commandArgs(TRUE)
  metin <- if (length(arg) && arg[1] != "-") readLines(arg[1], encoding = "UTF-8", warn = FALSE)
           else readLines(file("stdin"), encoding = "UTF-8", warn = FALSE)
  girdi <- jsonlite::fromJSON(paste(metin, collapse = "\n"), simplifyVector = TRUE)
  if (is.null(girdi$islem) || !(girdi$islem %in% IZINLI))
    stop(sprintf("islem şunlardan biri olmalı: %s.", paste(IZINLI, collapse = ", ")), call. = FALSE)
  ns <- paketi_yukle()
  argumanlar <- as.list(girdi$argumanlar)
  if (!is.null(argumanlar$tablo)) {
    m <- argumanlar$tablo
    if (!is.matrix(m)) stop("tablo satır satır iki boyutlu dizi olmalı: [[a, b], [c, d]].", call. = FALSE)
    storage.mode(m) <- "double"
    if (!is.null(girdi$adlar)) dimnames(m) <- list(girdi$adlar$satir, girdi$adlar$sutun)
    argumanlar$tablo <- m
  }
  sonuc <- do.call(get(girdi$islem, envir = ns), argumanlar)
  yaz(get("sonuc_json", envir = ns)(sonuc))
}

tryCatch(calistir(), error = function(e) {
  yaz(jsonlite::toJSON(list(hata = conditionMessage(e)), auto_unbox = TRUE))
  quit(status = 1)
})
