# Načítání zpracovaných tabulek (data/processed/*.rds). Toto rozhraní používají Rmd i budoucí Shiny.
TABULKY <- c(
  skolobory = "Školy × obory × zaměření 2024+ (obě kola): kapacita, přihlášky a přijatí podle priorit, JPZ všech i přijatých",
  uchazeci = "Uchazeč × přihláška 2024+ (obě kola): body, percentil, priorita, škola, obor, výsledek",
  obory = "Číselník oborů (rok × kolo × redizo × kkov × forma) pro propojení uchazečů a školoborů",
  legacy = "Výsledky JPZ 2017-2023: škola × skupina oborů (přihlášení, konali, průměrný percentil)",
  skoly = "Číselník škol (REDIZO) napříč roky",
  rada_poptavky = "Řada 2017-2026: přihlášky po škole × skupině oborů (se zlomem 2024)",
  kriteria = "Kritéria přijímacího řízení škol (ruční přepis dokumentů z DiPSy): váha JPZ, školní zkouška, prospěch, soutěže",
  demografie = "Velikost ročníku ZŠ (5., 7., 9.) podle kraje a roku přijímaček 2017-2030, vč. projekce",
  msmt_rocniky = "MŠMT: žáci ZŠ podle ročníků, krajů a školních roků",
  obyvatelstvo_vek = "ČSÚ: obyvatelé krajů podle jednotek věku k 31. 12.")

#' Načte zpracovanou tabulku podle jména (viz `names(TABULKY)`).
load_data <- function(tabulka = names(TABULKY)) {
  tabulka <- match.arg(tabulka)
  p <- data_dir("processed", paste0(tabulka, ".rds"))
  if (!file.exists(p)) stop("Chybí ", p, " - spusťte scripts/02_build.R")
  readRDS(p)
}
