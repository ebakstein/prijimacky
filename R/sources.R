# Katalog zdrojů dat. Jediné místo, kde jsou URL.
# Rozcestníky CERMAT:
#   https://data.cermat.gov.cz/data-a-analyticke-vystupy-jednotna-prijimaci-zkouska/agregovana-data-jpz.html
#   https://data.cermat.gov.cz/data-a-analyticke-vystupy-jednotna-prijimaci-zkouska/datove-soubory.html

CERMAT_BASE <- "https://data.cermat.gov.cz/files"
ROKY_LEGACY <- 2017:2023   # jen výsledky testů po školách, bez údajů o přijetí
ROKY_PZ     <- 2024:2026   # nový systém (DiPSy): priority, kapacity, přijetí
KOLA        <- 1:2
TYPY_SKOLOBORY <- c("kapacity", "prihlasky", "vysledky")

#' Cesta ke kořeni dat (data/ vedle code/); lze přepsat proměnnou PRIJIMACKY_DATA.
data_dir <- function(...) {
  root <- Sys.getenv("PRIJIMACKY_DATA", unset = NA)
  if (is.na(root)) {
    here <- normalizePath(getOption("prijimacky.code_dir", "."), mustWork = TRUE)
    while (!file.exists(file.path(here, "R", "sources.R")) && dirname(here) != here) here <- dirname(here)
    root <- file.path(dirname(here), "data")
  }
  file.path(root, ...)
}

#' Tabulka všech stahovaných souborů CERMAT: sada, rok, kolo, typ, url, cesta (relativně k data/raw).
cermat_sources <- function() {
  legacy <- data.frame(
    sada = "legacy", rok = ROKY_LEGACY, kolo = NA_integer_, typ = "vysledky",
    soubor = sprintf("JPZ%d_skoly-skolobory_vysledky.xlsx", ROKY_LEGACY)
  )
  legacy$url <- file.path(CERMAT_BASE, "files/JPZ/agregovana_data_skoly", legacy$soubor)
  legacy$cesta <- file.path("cermat/agregovana", legacy$soubor)

  g <- expand.grid(typ = TYPY_SKOLOBORY, kolo = KOLA, rok = ROKY_PZ, stringsAsFactors = FALSE)
  so <- data.frame(sada = "skolobory", rok = g$rok, kolo = g$kolo, typ = g$typ,
                   soubor = sprintf("PZ%d_kolo%d_skolobory_%s.xlsx", g$rok, g$kolo, g$typ))
  so$url <- file.path(CERMAT_BASE, "files/JPZ/agregovana_data_skoly", so$soubor)
  so$cesta <- file.path("cermat/agregovana", so$soubor)

  g <- expand.grid(kolo = KOLA, rok = ROKY_PZ)
  uch <- data.frame(sada = "uchazeci", rok = g$rok, kolo = g$kolo, typ = "uchazeci",
                    soubor = sprintf("PZ%d_kolo%d_uchazeci_prihlasky_vysledky.xlsx", g$rok, g$kolo))
  uch$url <- sprintf("%s/JPZ-polozkova-data/%d/Uchazeci/%s", CERMAT_BASE, uch$rok, uch$soubor)
  uch$cesta <- file.path("cermat/uchazeci", uch$soubor)

  rbind(legacy, so, uch)
}

# Hranice krajů pro mapu v aplikaci: Eurostat GISCO, NUTS 3 (kódy shodné s kódy krajů CZ0xx), měřítko 1:10 mil.
GEO_URL <- "https://gisco-services.ec.europa.eu/distribution/v2/nuts/geojson/NUTS_RG_10M_2021_4326_LEVL_3.geojson"
GEO_CESTA <- "geo/NUTS_RG_10M_2021_4326_LEVL_3.geojson"

# Nestahuje se (není potřeba): položková data testů po úlohách,
#   {CERMAT_BASE}/JPZ-polozkova-data/{ROK}/Polozkova_data/JPZ{ROK}_{CJL|MA}{4|6|8}_polozkova_data.xlsx (2017–2024)
#   {CERMAT_BASE}/JPZ-polozkova-data/{ROK}/Polozkova_data/JPZ{ROK}_{C|M}{4|6|8}_polozkova_data.xlsx   (2025–2026)
