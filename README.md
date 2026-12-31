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
      kriteria.R         # kritéria škol z DiPSy: stažení dokumentů, čtení ruční tabulky
    data_manual/         # ručně udržovaná data (kriteria_{rok}.csv)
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
Rscript scripts/01_download.R     # stáhne chybějící soubory do ../data/raw (už stažené přeskočí; kritéria škol až po prvním buildu)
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
| `skolobory` | rok × kolo × škola × obor × zaměření × forma (`id_sof`) | identifikace školy a oboru, `kapacita`, `prihlasky`, `prihlasky_p1..p5`, `prijati`, `prijati_p1..p5`, výsledky JPZ všech (`cjma_/cj_/ma_` + `body_/percentil_` + `prumer/min/max`) a přijatých (`…_prijati`), `nepr_*` (důvody nepřijetí), `technicky`, `skola` (popisek s adresou) |
| `uchazeci` | uchazeč × přihláška | `id_uchazec` (umělé, jen v rámci roku a kola), `cjma` (body 0–100), `cj`, `ma` (0–50), `percentil_*`, `test` (8/6/4), `priorita`, `redizo`, `kkov`, `prijat`, `vysledek`, připojený `typ_skoly`, `skupina_oboru`, `kraj` školy |
| `obory` | rok × kolo × redizo × kkov × forma | číselník pro propojení uchazečů se školami (zaměření sloučena) |
| `legacy` | rok × škola × skupina oborů | `prihlaseni`, `konali_*`, průměrný percentil a sm. odchylka z ČJ a MA; `souhrn_4lete` značí součtové řádky školy |
| `skoly` | REDIZO | název, obec, kraj, zřizovatel, ve kterých letech škola v datech je |
| `rada_poptavky` | rok × škola × skupina oborů, 2017–2026 | `prihlasky`, `rezim` (do2023 / od2024), `podil` v kraji; od 2024 i `prihlasky_p1`, `kapacita`, `prijati`, percentily přijatých |
| `kriteria` | obor (`id_sof`), zatím Praha 2026: gymnázia a technické obory | `max_body_celkem`, `jpz_max_body`, `jpz_cj_max`, `jpz_ma_max`, `jpz_vaha_pct`, školní zkouška, prospěch, soutěže a jiná kritéria (`*_max_body`, `*_popis`, `*_podil`), `min_hranice`, `rovnost_bodu`, `jistota`, `overeno`, odkaz na `dokument` |
| `demografie` | rok přijímaček × kraj × ročník (5, 7, 9) | `zaci` (MŠMT), `zdroj` (skutecnost / projekce), `kohorta_csu` |
| `msmt_rocniky`, `obyvatelstvo_vek` | | zdrojová demografická data v dlouhém formátu |

`vysledek` u přihlášky: `prijat`, `vyssi_priorita` (přijat na škole s vyšší prioritou – není neúspěch), `kapacita`, `podminky`, `vzdal_se`, `vzdal_se_prijeti_po_terminu`.

**Body:** CERMAT uvádí procentní skór (0–100 % za předmět, 0–200 za ČJ+MA). Při čtení se převádí na skutečné body testu
(0–50 za předmět, 0–100 dohromady; 1 bod = 2 %), sloupce se jmenují `*_body_*`.

Percentil se počítá stejně jako u CERMATu: střední pořadí mezi uchazeči se stejným testem v daném roce a kole (ověřeno proti agregovaným datům).

## Kritéria škol (body za olympiády, prospěch, školní zkoušky)

Zdroj je veřejné rozhraní portálu [DiPSy](https://dipsy.gov.cz): u každého oboru (ID shodné s `id_sof` v datech CERMAT) je dokument
„podmínky pro přijetí“, který škola nahrála.

- **Automaticky** (`R/kriteria.R`, volá se z `01_download.R`, jakmile existuje tabulka `skolobory`): stáhne detail oboru a dokument do
  `data/raw/kriteria/{rok}/` (`detail/*.json`, `dokumenty/*.pdf`, `index.csv`). Výchozí rozsah určuje `kriteria_rozsah()`:
  Praha, 1. kolo, denní studium, GY8 + GY4 + technické obory (209 oborů, 124 škol). Jiný kraj nebo typ školy = jiný filtr.
- **Ručně** (`data_manual/kriteria_{rok}.csv`, verzováno v repozitáři): obsah dokumentů je volný text, takže strukturovaná tabulka vznikla
  přepisem pomocí jazykového modelu (Claude; 162 unikátních dokumentů, z toho 12 skenů). Každý řádek má `jistota` (vysoka / stredni / nizka)
  a `overeno` (FALSE, dokud řádek někdo neporovná s originálem – pak ručně přepsat na TRUE). `02_build.R` z CSV dělá tabulku `kriteria`.

Na co pozor:

- Body jsou ve škále dané školy (některé školy používají 100, jiné 166, 916, kredity nebo vážené pořadí). Mezi školami je srovnatelná
  `jpz_vaha_pct` a podíly `*_podil`.
- Kde dokument neuvádí strop (např. body za soutěže bez omezení), je maximum prázdné a pravidlo je v popisu.
- Jeden dokument často platí pro víc oborů; kde se pravidla liší, je to rozlišeno sloupcem `plati_pro`.
- Tabulka je pro přijímací řízení 2026. Kritéria 2027 školy zveřejňují do 31. 1. 2027; po zveřejnění oborů 2027 skript stáhne nové dokumenty,
  přepis do CSV je potřeba udělat znovu (stačí porovnat s loňským řádkem).
- U většiny oborů je v DiPSy i soubor s výsledky přijímacího řízení (`vysledky_file_id` v `index.csv`); nestahuje se.

## Aplikace (Shiny)

```
Rscript scripts/03_app_data.R                                   # předpočítané tabulky do ../data/app (asi 3 MB)
Rscript -e 'shiny::runApp("app", launch.browser = TRUE)'        # spouštět z code/
```

Záložky: **Přehled škol** (kraj klikáním do mapy nebo výběrem, typ školy, zřizovatel; řazení podle průměru nebo minima přijatých, v bodech
nebo percentilech; filtry podle kritérií), **Detail školy** (vývoj po letech, rozdělení uchazečů podle bodů a výsledku, křivka šance,
dlouhá řada 2017–2026, kritéria, zaměření), **Moje šance** (zadané body → percentil → odhad šance na každé škole ve výběru), **Moje školy** (oblíbené), **Demografie**.

- Aplikace čte jen `data/app/*.rds` (staví `R/app_data.R`), ne individuální data uchazečů.
- **Šance** = logistická křivka přijetí podle percentilu ČJ+MA, zvlášť pro každou školu a obor, ze všech let 2024–2026 dohromady,
  bez přihlášek „přijat na vyšší prioritu“. Nezná vysvědčení, školní zkoušky ani soutěže a nepočítá s meziroční změnou zájmu.
- **Šance s bonusy** (jen školy se známými kritérii): body školy za soutěže se přepočtou na body testu (1 bod školy = 100 / `jpz_max_body`
  bodů testu) a přičtou – polovina stropu při okresním kole, celý při krajském; bez vyznamenání se odečte polovina bodů za vysvědčení.
  Angličtina se nepřepočítává, jen se vypíše. Hrubý odhad, ne pravidla školy.
- Škola v aplikaci = REDIZO + kraj (PORG má pod jedním REDIZO školy v Praze, Brně a Ostravě). Data uchazečů pracoviště nerozlišují,
  takže u takové školy rozdělení uchazečů a odhad šance chybí.
- Filtry podle kritérií fungují jen tam, kde kritéria máme (Praha 2026). „Bez cizího jazyka“ je odhad z textu popisu kritérií.
- **Moje školy**: hvězdičkou v tabulkách nebo tlačítkem v detailu se škola uloží do seznamu oblíbených. Seznam je v úložišti
  prohlížeče (`localStorage`, klíč `moje_skoly`), ne na serveru – je tedy vázaný na prohlížeč a zařízení.
- Mapa krajů: Eurostat GISCO (NUTS 3), čte se bez balíčku `sf`.

### Statická verze pro web (shinylive)

Aplikaci lze vyexportovat jako statický web, ve kterém R běží přímo v prohlížeči (webR), takže
není potřeba žádný server:

```bash
Rscript scripts/04_shinylive.R                      # vytvoří site/ (není v gitu), ~95 MB
Rscript -e 'httpuv::runStaticServer("site")'        # lokální náhled
```

Skript složí soběstačnou aplikaci (`app.R`, potřebné `R/*.R` a `data/app/*.rds` vedle sebe) a
zavolá `shinylive::export()`. Návštěvník si při první návštěvě stáhne asi 70 MB (z toho ~43 MB
samotné R, ~23 MB balíčky, ~4 MB aplikace s daty), start trvá kolem 20 s; další návštěvy jdou
z mezipaměti prohlížeče. Aplikace proto záměrně nepoužívá `tidyr` ani `stringi` (dalších ~17 MB).

Zveřejnění na GitHub Pages (větev `gh-pages`, bez historie, aby repozitář nerostl):

```bash
cd site
git init -b gh-pages && git add -A && git commit -m "web"
git push -f https://github.com/ebakstein/prijimacky.git gh-pages
rm -rf .git
```

V nastavení repozitáře pak Settings → Pages → Source „Deploy from a branch“, větev `gh-pages`,
složka `/ (root)`.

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
- Kritéria škol pro rok 2027 a pro školy mimo Prahu / mimo gymnázia a technické obory.

## Licence

Kód je pod licencí MIT, data připravená v tomto projektu (přepis kritérií, odvozené tabulky) pod
CC BY 4.0; viz `LICENSE`. Původní data se řídí podmínkami svých zdrojů (CERMAT, DiPSy, MŠMT, ČSÚ,
Eurostat GISCO – © EuroGeographics pro administrativní hranice).
