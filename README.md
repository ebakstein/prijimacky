# prijimacky

Analýza výsledků přijímacího řízení na střední školy (data CERMAT 2017–2026) a odhad náročnosti pro další rok.
Zpracovány jsou všechny školy a kraje; hlavní zájem jsou gymnázia (osmiletá, čtyřletá) a technické obory v Praze.

Stav: hotová datová vrstva a exploratorní analýza. Další kroky: modelování cyklů a trendů s projekcí 2027 (`analysis/02_…Rmd`), potom Shiny prohlížeč.

## Struktura

```
prijimacky/
  code/                  # tento repozitář
    R/                   # knihovna (načítá se přes source všech souborů)
      sources.R          # katalog zdrojů a URL, cesta k datům
      download.R         # stahování + MANIFEST
      read_cermat.R      # čtení xlsx CERMAT
      harmonize.R        # názvy sloupců, číselníky
      demografie.R       # MŠMT a ČSÚ: stažení, čtení, projekce ročníků
      derive.R           # odvozené tabulky (percentily, číselníky, řada poptávky)
      checks.R           # kontroly
      load.R             # load_data() – rozhraní pro Rmd a Shiny
      analyza.R          # analytické funkce (přehledy, šance, test střídání)
      plot.R             # vzhled grafů
    scripts/01_download.R, scripts/02_build.R
    analysis/01_eda.Rmd
    tests/testthat/
  data/                  # mimo git
    raw/                 # stažené soubory + MANIFEST.csv (url, datum, velikost, sha256)
    processed/           # sjednocené tabulky .rds
  docs/01_eda.html       # vyrenderovaná analýza
```

## Spuštění

Z adresáře `code/`:

```sh
Rscript scripts/01_download.R     # stáhne chybějící soubory do ../data/raw (už stažené přeskočí)
Rscript scripts/02_build.R        # postaví ../data/processed/*.rds a vypíše kontroly
Rscript -e 'rmarkdown::render("analysis/01_eda.Rmd", output_dir = "../docs")'
Rscript -e 'testthat::test_dir("tests/testthat")'
```

Potřebné balíčky: dplyr, tidyr, readxl, ggplot2, DT, rmarkdown, curl, digest, jsonlite, rvest, xml2, data.table, stringi, testthat.
Umístění dat lze změnit proměnnou prostředí `PRIJIMACKY_DATA`.

V R:

```r
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f)
skolobory <- load_data("skolobory")
prehled_oboru(skolobory) |> dplyr::filter(kraj == "CZ010", typ_skoly == "GY8", rok == 2026, kolo == 1)
```

## Zdroje dat

| Zdroj | Co | Roky | Soubory |
|---|---|---|---|
| [CERMAT, agregovaná data JPZ](https://data.cermat.gov.cz/data-a-analyticke-vystupy-jednotna-prijimaci-zkouska/agregovana-data-jpz.html) | školy × obory: kapacity, přihlášky, výsledky | 2024–2026, kola 1 a 2 | `PZ{ROK}_kolo{K}_skolobory_{kapacity,prihlasky,vysledky}.xlsx` |
| tamtéž | výsledky JPZ po školách a skupinách oborů | 2017–2023 | `JPZ{ROK}_skoly-skolobory_vysledky.xlsx` |
| [CERMAT, datové soubory](https://data.cermat.gov.cz/data-a-analyticke-vystupy-jednotna-prijimaci-zkouska/datove-soubory.html) | anonymizovaní uchazeči a jejich přihlášky | 2024–2026, kola 1 a 2 | `PZ{ROK}_kolo{K}_uchazeci_prihlasky_vysledky.xlsx` |
| [MŠMT, statistická ročenka školství](https://statis.msmt.gov.cz/rocenka/rocenka.asp), tabulka C1.4.1 | žáci ZŠ podle ročníků a krajů (k 30. 9.) | 2015/16–2025/26 | HTML tabulka z formuláře |
| [ČSÚ, otevřená data, sada 130181](https://vdb.czso.cz/pll/eweb/package_show?id=130181r25) | obyvatelé podle jednotek věku a krajů (k 31. 12.) | 2022–2024 | CSV |

Staženo 31. 12. 2026 (přesné časy a kontrolní součty v `data/raw/MANIFEST.csv`). Položková data testů (odpovědi po úlohách) se nestahují.
Soubor `vysledky` obsahuje vše, co je v `kapacity` a `prihlasky`; ty se stahují pro úplnost a `build` je nepoužívá.

## Zpracované tabulky (`load_data()`)

| Tabulka | Jednotka | Obsah |
|---|---|---|
| `skolobory` | rok × kolo × škola × obor × zaměření × forma (`id_sof`) | identifikace školy a oboru, `kapacita`, `prihlasky`, `prihlasky_p1..p5`, `prijati`, `prijati_p1..p5`, výsledky JPZ všech (`cjma_/cj_/ma_` + `skor_/percentil_` + `prumer/min/max`) a přijatých (`…_prijati`), `nepr_*` (důvody nepřijetí), `technicky`, `skola` (popisek s adresou) |
| `uchazeci` | uchazeč × přihláška | `id_uchazec` (umělé, jen v rámci roku a kola), `cjma` (0–200), `cj`, `ma`, `percentil_*`, `test` (8/6/4), `priorita`, `redizo`, `kkov`, `prijat`, `vysledek`, připojený `typ_skoly`, `skupina_oboru`, `kraj` školy |
| `obory` | rok × kolo × redizo × kkov × forma | číselník pro propojení uchazečů se školami (zaměření sloučena) |
| `legacy` | rok × škola × skupina oborů | `prihlaseni`, `konali_*`, průměrný percentil a sm. odchylka z ČJ a MA; `souhrn_4lete` značí součtové řádky školy |
| `skoly` | REDIZO | název, obec, kraj, zřizovatel, ve kterých letech škola v datech je |
| `rada_poptavky` | rok × škola × skupina oborů, 2017–2026 | `prihlasky`, `rezim` (do2023 / od2024), `podil` v kraji; od 2024 i `prihlasky_p1`, `kapacita`, `prijati`, percentily přijatých |
| `demografie` | rok přijímaček × kraj × ročník (5, 7, 9) | `zaci` (MŠMT), `zdroj` (skutecnost / projekce), `kohorta_csu` |
| `msmt_rocniky`, `obyvatelstvo_vek` | | zdrojová demografická data v dlouhém formátu |

`vysledek` u přihlášky: `prijat`, `vyssi_priorita` (přijat na škole s vyšší prioritou – není neúspěch), `kapacita`, `podminky`, `vzdal_se`, `vzdal_se_prijeti_po_terminu`.

Percentil se počítá stejně jako u CERMATu: střední pořadí mezi uchazeči se stejným testem v daném roce a kole (ověřeno proti agregovaným datům).

## Kontroly

`02_build.R` ověřuje kontrolní součty pražských gymnázií v 1. kole (školy / místa / přihlášky / přijatí) – sedí pro všech šest kombinací roku a typu –
a shodu individuálních dat s agregovanou tabulkou (2024–2025 přesná).

## Známá omezení

- Přihlášky nejsou uchazeči; od 2024 má uchazeč až 3 (+2) přihlášky podle priority. Lepší mírou zájmu jsou 1. priority na místo.
- Minimum bodů přijatých není bodová hranice školy (školy započítávají i prospěch, vlastní zkoušky apod.).
- Body nejsou mezi roky srovnatelné, percentily ano.
- Data uchazečů nemají zaměření oboru, bydliště ani ročník (ten jen 2026/2. kolo); typ testu se odvozuje z KKOV.
- V individuálních datech 2026 chybí kategorie „vzdal se přijetí“, tito uchazeči jsou vedeni jako přijatí (asi 2 tisíce v 1. kole).
- Zlom 2024: starší data (2 přihlášky, bez priorit, bez kapacit a přijetí) nejsou s novými přímo srovnatelná. V roce 2021 chybí Praha a část škol (covid).
- Starší data skrývají malé počty (`NA`).
- Demografie je podle kraje ZŠ, ne podle bydliště uchazečů o konkrétní školu; žáci nižších ročníků víceletých gymnázií v počtech ZŠ nejsou.
- Sada ČSÚ 130181 má být v roce 2026 ukončena (nahrazuje ji DataStat); stažené soubory zůstávají v `data/raw`.

## Co chybí

- **Kapacity a přihlášky 2027**: CERMAT zatím zveřejnil jen konzervatoře. Až budou soubory `PZ2027_kolo1_skolobory_*.xlsx`, stačí rozšířit `ROKY_PZ` v `R/sources.R` a spustit oba skripty.
- Kritéria přijímacího řízení jednotlivých škol (váhy JPZ, prospěch, školní zkouška) – jsou jen na webech škol.
