# Seçim rehberi: hangi durumda hangi yöntem

## Karar ağacı

```
Elimde ne var?
│
├─ Ham kayıtlar (her satır bir birim, kategorik sütunlar)
│     → capraz_tablo(satir, sutun [, katman])  sonra aşağıdan devam
│
└─ Frekans tablosu
   │
   ├─ Yalnız betimlemek istiyorum (yüzde kaç, hangi grupta ne oran)
   │     → olasiliklar(): ortak, marjinal, koşullu (satır / sütun profilleri)
   │
   ├─ 2x2: iki grup, iki sonuç (başarı / başarısızlık)
   │  │
   │  ├─ Aynı birimler iki kez mi ölçüldü (önce / sonra, iki değerlendirici)?
   │  │     → EVET: bu depo değil, stats::mcnemar.test()
   │  │
   │  ├─ Soru "oranlar farklı mı?" (A/B testi, iki fabrika)
   │  │     → iki_oran_testi()           beklenenler >= 5
   │  │     → ek$fisher_p / fisher.test() beklenenlerden biri < 5
   │  │
   │  ├─ Soru "risk kaç kat?" (ileriye dönük ya da rasgele örneklem, satır oranları anlamlı)
   │  │     → kismi_risk()               oranlar 0'a ya da 1'e yakınken farktan daha bilgilendirici
   │  │
   │  └─ Soru "ilişkinin gücü?" ya da vaka-kontrol tasarımı (satır toplamları seçilmiş)
   │        → odds_orani()               tasarımdan bağımsız tek ölçü; lojistik regresyonun katsayısı
   │
   └─ r x c (en az bir değişken 2'den çok kategorili)
      │
      ├─ İki değişken bağımlı mı?
      │     → bagimsizlik_testi(yontem = "pearson")     varsayılan
      │     → bagimsizlik_testi(yontem = "g2")          iç içe modeller / log-doğrusal model bağlamında
      │     Cochran bozuksa: kategori birleştir ya da fisher.test(simulate.p.value = TRUE)
      │
      └─ Bağımlı; fark NEREDE?
            → duzeltilmis_artiklar()     |D.A.| > Bonferroni eşiği olan gözeler
```

## Ölçüleri karıştırmamak için

| Ölçü | Soru | 1'e / 0'a göre | Tasarım şartı |
|---|---|---|---|
| Oran farkı p₁ − p₂ | "kaç puan fark?" | 0 = fark yok | iki bağımsız örneklem |
| K.R. = p₁ / p₂ | "risk kaç kat?" | 1 = fark yok | satır oranları kitleyi temsil etmeli |
| θ = odds₁ / odds₂ | "odds kaç kat?" | 1 = bağımsız | her tasarımda geçerli (vaka-kontrol dahil) |
| Cramér V | "r x c'de ilişki ne güçlü?" | 0 = bağımsız | yön söylemez |
| D.A. | "hangi göze sapıyor?" | 0 = beklenen kadar | karar için Bonferroni |

## Yaygın yanlış kullanımlar

1. **Reddedilemeyen H0'ı "eşit / bağımsız" diye okumak.** α yanlış red olasılığıdır; "kabul"ün yanılma payı β
   bilinmez. Aralığa bakın: [−0,20; 0,04] "fark yok" değil, "20 puana kadar fark olabilir" der.
2. **Odds oranını olasılık oranı diye yorumlamak.** Olay yaygınsa ikisi çok ayrışır (K.R. 1,21 iken θ 3,00). Yorumda
   "olasılığı X katı" demek için `kismi_risk()` kullanın (B11).
3. **Aralığı 1'i içeren odds oranına / K.R.'ye "en az … en fazla … kat" demek.** 1 içerideyse ilişki gösterilemedi (B10).
4. **Ki-kare koşulunu gözlenen frekansla denetlemek.** Koşul beklenen frekansla (B9); fonksiyon bunu kendisi yapar.
5. **Her gözenin artığını 1,96 ile ayrı ayrı karşılaştırıp "en az biri aştı → bağımlı" demek.** 3x4 tabloda bu,
   bağımsızlık doğruyken bile yüksek olasılıkla en az bir "anlamlı" göze üretir; Bonferroni ya da önce genel test (L4).
6. **Yüzdeleri tek başına yorumlamak.** "Kadınların %75'i başarılı, erkeklerin %74'ü" farkı n = 1072'de bile anlamsız
   olabilir; `bagimsizlik_testi()` ile sınayın, `olasiliklar()` yalnız betimler.
7. **Aynı birimi birden çok gözeye saymak** (çoklu seçimli anket sorusu). Gözlemler bağımsız değil, χ² geçersiz.
8. **Vaka-kontrol verisinde K.R. hesaplamak.** Satır toplamlarını araştırmacı seçtiyse p₁, p₂ kitleyi temsil etmez.
9. **Üç yönlü tabloyu katmanları toplayıp iki yönlüye indirmek.** Katman değişkeni ilişkiyi tersine çevirebilir
   (Simpson paradoksu). Bu depo kısmi tabloları yalnız kurar, katmanlı test (Mantel-Haenszel) içermez.
