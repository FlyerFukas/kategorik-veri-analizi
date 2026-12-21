# Ham kayıtlardan tablo, olasılıklar ve eksik değer politikası (uydurma anket).
library(kategorik)

set.seed(42)
n <- 400
bolge <- sample(c("Kuzey", "Güney", "Batı"), n, TRUE)
memnun <- ifelse(runif(n) < ifelse(bolge == "Güney", 0.55, 0.72), "Evet", "Hayır")
memnun[sample(n, 6)] <- NA

t <- capraz_tablo(bolge, memnun, adlar = c("bolge", "memnun"), eksik = "dusur")
attr(t, "dusen")              # 6 birim düştü, sessiz değil
olasiliklar(t)$ek$kosullu_satir
bagimsizlik_testi(t)
