# r x c bağımsızlık: uydurma bir müşteri hizmetleri tablosu.
library(kategorik)

sikayet <- matrix(c(120, 45, 30,
                     60, 80, 25,
                     40, 35, 65), 3, byrow = TRUE,
                  dimnames = list(kanal = c("Telefon", "E-posta", "Uygulama"),
                                  tur = c("Fatura", "Teslimat", "Teknik")))

bagimsizlik_testi(sikayet)                 # Pearson χ², Cramér V, farkı yaratan göze
bagimsizlik_testi(sikayet, yontem = "g2")  # olabilirlik oranı
duzeltilmis_artiklar(sikayet)              # Bonferroni eşiğini aşan gözeler
duzeltilmis_artiklar(sikayet, cok_karsilastirma = "yok")  # klasik kuralı (z_{α/2})
cat(sonuc_json(bagimsizlik_testi(sikayet)), "\n")
