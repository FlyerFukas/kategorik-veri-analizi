# (2x2) oran karşılaştırmaları: uydurma bir hat karşılaştırması.
library(kategorik)

# İki üretim hattı, hatalı / sağlam sayıları (uydurma).
hat <- matrix(c(31, 14, 569, 586), 2, dimnames = list(hat = c("Hat A", "Hat B"), durum = c("Hatalı", "Sağlam")))

iki_oran_testi(hat)                  # oranlar farklı mı (havuzlu Z, varsayılan)
iki_oran_testi(hat, se = "ayri")     # klasik formülü
kismi_risk(hat)                      # Hat A'da hata riski kaç kat
odds_orani(hat)                      # odds oranı ve K.R. ile farkı
