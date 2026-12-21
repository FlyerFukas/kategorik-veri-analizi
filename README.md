# Categorical Data Analysis

<p align="center">
  <img src=".github/kapak.gif" alt="Berkeley admissions in 1973: men 44.5 percent and women 30.4 percent overall, yet women lead in four of six departments" width="100%">
</p>

<p align="center"><b>Before you act on a percentage, check whether it survives a second look.</b></p>

<p align="center">
  <a href="LICENSE"><img src="https://img.shields.io/badge/license-PolyForm%20Noncommercial-0b2545" alt="license: PolyForm Noncommercial"></a>
  <a href="DESCRIPTION"><img src="https://img.shields.io/badge/R-4.1%2B-276DC3" alt="R: 4.1+"></a>
  <a href="tests/testthat"><img src="https://img.shields.io/badge/tests-450%20passing-2e7d32" alt="tests: 450 passing"></a>
</p>

<p align="center">
  <a href="#try-it">Try it</a> · <a href="#which-question-which-function">Which question, which function</a> · <a href="#why-trust-it">Why trust it</a> · <a href="README.tr.md">Türkçe</a>
</p>

In 1973 the six largest departments at Berkeley admitted 44.5% of the men who applied and 30.4% of the women. It looks like an open and shut case. Split the same applications by department and women had the higher rate in four of the six. They had mostly applied to the departments that turned most applicants away.

The same thing happens in sales reports, surveys and A/B tests. This R package is for those tables: it tells you whether a difference is real, how big it is, and which cell causes it.

## Real, but does it matter?

Say version A of a page converts 120 of 2,400 visitors and version B converts 156 of 2,400.

```r
iki_oran_testi(x = c(120, 156), n = c(2400, 2400))
```

| | |
|---|---|
| Difference | 1.5 points (5.0% against 6.5%) |
| p value | 0.026, so chance alone is an unlikely explanation |
| 95% interval | between 0.2 and 2.8 points |
| Effect size | Cohen's h 0.06, which counts as negligible |

Many tools stop at the p value. Here the interval and the effect size arrive in the same answer, so you can decide whether 0.2 points would still pay for the work.

## Try it

```r
# install.packages("remotes")
remotes::install_github("FlyerFukas/categorical-data-analysis")

library(kategorik)
kabul <- t(apply(UCBAdmissions, 1:2, sum))   # the Berkeley table, built into R
bagimsizlik_testi(kabul)                     # chi-square 92.2, p < 0.001, Cramér's V 0.143
duzeltilmis_artiklar(kabul)                  # which cell is responsible
```

Function names and the written explanations are in Turkish.

## Which question, which function

| Your question | Function |
|---|---|
| I have raw rows, not a table | `capraz_tablo`, two-way or three-way |
| What share of each group said yes? | `olasiliklar` |
| Do two percentages differ? | `iki_oran_testi` |
| How many times more likely is it? | `kismi_risk` (risk ratio), `odds_orani` (odds ratio) |
| Are two categories related at all? | `bagimsizlik_testi`, Pearson and G² |
| Which cell causes it? | `duzeltilmis_artiklar`, with a Bonferroni limit |

Every result also lists the assumptions it checked. If one fails, it names the test to use instead, such as Fisher's exact test or McNemar.

## Why trust it

450 automated checks. Results are compared with R's own `chisq.test`, `prop.test`, `fisher.test` and `glm`, and with the `vcd` and `MASS` packages. A [guide to choosing a method](dokuman/SECIM-REHBERI.md) (in Turkish) covers the usual mistakes.

Related: [nonparametric-tests](https://github.com/FlyerFukas/nonparametric-tests) for skewed or ranked data, [regression-analysis](https://github.com/FlyerFukas/regression-analysis) for regression.

## Licence

Source-available. Free for personal use, study and research under [PolyForm Noncommercial 1.0.0](LICENSE). Commercial use needs a licence: see [COMMERCIAL.md](COMMERCIAL.md).

Built by [Furkan Akduman](https://flyerfukas.github.io): I build AI systems that check their own work. [More projects](https://github.com/FlyerFukas) · [LinkedIn](https://www.linkedin.com/in/furkanakduman/)
