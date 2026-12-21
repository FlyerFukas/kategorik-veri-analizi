# Kategorik Veri Analizi

<p align="center">
  <img src=".github/kapak.gif" alt="1973 Berkeley başvuruları: toplamda erkekler yüzde 44,5, kadınlar yüzde 30,4 kabul almış; altı bölümün dördünde kadınların oranı daha yüksek" width="100%">
</p>

<p align="center"><b>Bir yüzdeye göre karar vermeden önce ikinci kez bak.</b></p>

<p align="center">
  <a href="LICENSE"><img src="https://img.shields.io/badge/license-PolyForm%20Noncommercial-0b2545" alt="license: PolyForm Noncommercial"></a>
  <a href="DESCRIPTION"><img src="https://img.shields.io/badge/R-4.1%2B-276DC3" alt="R: 4.1+"></a>
  <a href="tests/testthat"><img src="https://img.shields.io/badge/tests-450%20passing-2e7d32" alt="tests: 450 passing"></a>
</p>

<p align="center">
  <a href="#dene">Dene</a> · <a href="#hangi-soru-hangi-fonksiyon">Hangi soru, hangi fonksiyon</a> · <a href="#neden-güvenesin">Neden güvenesin</a> · <a href="README.md">English</a>
</p>

1973'te Berkeley'in en büyük altı bölümü başvuran erkeklerin %44,5'ini, kadınların %30,4'ünü kabul etmiş. Tablo çok açık görünüyor. Aynı başvuruları bölüm bölüm ayırınca altı bölümün dördünde kadınların kabul oranı daha yüksek çıkıyor, çünkü kadınlar çoğunlukla başvuranların çoğunu geri çeviren bölümlere başvurmuş.

Satış raporlarında, anketlerde ve A/B testlerinde de aynı şey oluyor. Bu R paketi o tablolar için: fark gerçek mi, ne kadar büyük ve hangi gözeden geliyor, onu söylüyor.

## Fark gerçek, peki önemli mi?

Bir sayfanın A sürümü 2.400 ziyaretçiden 120'sini, B sürümü 2.400 ziyaretçiden 156'sını müşteriye çevirsin.

```r
iki_oran_testi(x = c(120, 156), n = c(2400, 2400))
```

| | |
|---|---|
| Fark | 1,5 puan (%5,0'a karşı %6,5) |
| p değeri | 0,026; yalnız şansla açıklamak zor |
| %95 aralık | 0,2 ile 2,8 puan arası |
| Etki büyüklüğü | Cohen h 0,06; ihmal edilebilir |

Çoğu araç p değerinde duruyor. Burada aralık ve etki büyüklüğü aynı cevapta geliyor, sen de 0,2 puanlık bir farkın emeğe değip değmeyeceğine bakabiliyorsun.

## Dene

```r
# install.packages("remotes")
remotes::install_github("FlyerFukas/categorical-data-analysis")

library(kategorik)
kabul <- t(apply(UCBAdmissions, 1:2, sum))   # Berkeley tablosu, R ile geliyor
bagimsizlik_testi(kabul)                     # ki-kare 92,2, p < 0,001, Cramér V 0,143
duzeltilmis_artiklar(kabul)                  # farkı hangi göze yaratıyor
```

## Hangi soru, hangi fonksiyon

| Sorun | Fonksiyon |
|---|---|
| Elimde tablo yok, ham satırlar var | `capraz_tablo`, iki ya da üç yönlü |
| Her grubun yüzde kaçı evet demiş? | `olasiliklar` |
| İki yüzde birbirinden farklı mı? | `iki_oran_testi` |
| Kaç kat daha olası? | `kismi_risk` (göreli risk), `odds_orani` |
| İki kategori arasında ilişki var mı? | `bagimsizlik_testi`, Pearson ve G² |
| Farkı hangi göze yaratıyor? | `duzeltilmis_artiklar`, Bonferroni sınırıyla |

Her sonuç denetlediği varsayımları da yazar. Biri bozulursa yerine hangi testin geleceğini söyler: Fisher kesin testi ya da McNemar gibi.

## Neden güvenesin

450 otomatik kontrol var. Sonuçlar R'nin `chisq.test`, `prop.test`, `fisher.test` ve `glm` fonksiyonlarıyla, ayrıca `vcd` ve `MASS` paketleriyle karşılaştırılıyor. Yöntem seçerken [seçim rehberine](dokuman/SECIM-REHBERI.md) bakabilirsin, sık yapılan yanlışlar da orada.

İlgili: çarpık ya da sıralı veri için [nonparametric-tests](https://github.com/FlyerFukas/nonparametric-tests), regresyon için [regression-analysis](https://github.com/FlyerFukas/regression-analysis).

## Lisans

Kaynağı açık. Kişisel kullanım, öğrenme ve araştırma için ücretsiz: [PolyForm Noncommercial 1.0.0](LICENSE). Ticari kullanım için izin gerekir: [COMMERCIAL.md](COMMERCIAL.md).

Yapan: [Furkan Akduman](https://flyerfukas.github.io/tr/). Kendi işini denetleyen yapay zekâ sistemleri kuruyorum. [Diğer projeler](https://github.com/FlyerFukas) · [LinkedIn](https://www.linkedin.com/in/furkanakduman/)
