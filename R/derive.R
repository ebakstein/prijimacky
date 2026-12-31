# Odvozené tabulky nad načtenými daty.
suppressPackageStartupMessages({ library(dplyr); library(tidyr) })

#' Percentil (0-100) stejně jako CERMAT: střední pořadí mezi uchazeči se stejným testem, 100 * (pořadí - 0,5) / n.
percentil <- function(x) 100 * (rank(x, ties.method = "average", na.last = "keep") - 0.5) / sum(!is.na(x))

#' Číselník oborů pro připojení k datům uchazečů: rok × kolo × redizo × kkov × forma × zkrácené.
#' (Zaměření v datech uchazečů není, proto se zde slučují.)
build_obory <- function(skolobory) {
  skolobory %>% group_by(rok, kolo, redizo, kkov, forma_vzdelavani, zkracene_studium) %>%
    summarise(nazev_skoly = first(nazev_skoly), obec = first(obec), kraj = first(kraj), okres_nazev = first(okres_nazev),
              typ_skoly = first(typ_skoly), skupina_oboru = first(skupina_oboru), obor_nazev = first(obor_nazev),
              rocnik_obor = first(rocnik), jpz = first(jpz), n_zamereni = n(), kapacita_obor = sum(kapacita, na.rm = TRUE), .groups = "drop")
}

#' Doplní k přihláškám uchazečů údaje o oboru, typ testu a percentil.
#' `test`: "8"/"6"/"4" podle KKOV. `percentil_cjma`: v rámci rok × kolo × test, počítáno přes uchazeče (ne přihlášky).
enrich_uchazeci <- function(uchazeci, obory) {
  u <- uchazeci %>% mutate(test = test_z_kkov(kkov))
  pu <- u %>% distinct(id_uchazec, rok, kolo, test, cjma, cj, ma) %>% group_by(rok, kolo, test) %>%
    mutate(percentil_cjma = percentil(cjma), percentil_cj = percentil(cj), percentil_ma = percentil(ma)) %>% ungroup() %>%
    select(id_uchazec, test, percentil_cjma, percentil_cj, percentil_ma)
  u %>% left_join(pu, by = c("id_uchazec", "test")) %>%
    left_join(obory %>% select(rok, kolo, redizo, kkov, forma_vzdelavani, zkracene_studium, nazev_skoly, kraj, typ_skoly, skupina_oboru, jpz),
              by = c("rok", "kolo", "redizo", "kkov", "forma_vzdelavani", "zkracene_studium"))
}

#' Číselník škol napříč roky (poslední známý název a adresa).
build_skoly <- function(skolobory, legacy) {
  a <- skolobory %>% arrange(desc(rok), kolo) %>% group_by(redizo) %>%
    summarise(nazev_skoly = first(nazev_skoly), obec = first(obec), kraj = first(kraj), okres_nazev = first(okres_nazev),
              zrizovatel = first(zrizovatel), zrizovatel_nazev = first(zrizovatel_nazev), roky_pz = paste(sort(unique(rok)), collapse = ","), .groups = "drop")
  b <- legacy %>% arrange(desc(rok)) %>% group_by(redizo) %>%
    summarise(nazev_legacy = first(nazev_skoly), kraj_legacy = first(kraj), zrizovatel_legacy = first(zrizovatel),
              roky_legacy = paste(sort(unique(rok)), collapse = ","), .groups = "drop")
  full_join(a, b, by = "redizo") %>%
    mutate(nazev_skoly = coalesce(nazev_skoly, nazev_legacy), kraj = coalesce(kraj, kraj_legacy), zrizovatel = coalesce(zrizovatel, zrizovatel_legacy)) %>%
    select(-nazev_legacy, -kraj_legacy, -zrizovatel_legacy)
}

#' Dlouhá řada poptávky 2017-2026 po škole × skupině oborů (jen obory s JPZ, 1. kolo, denní forma u 2024+).
#' POZOR na zlom 2024: do 2023 `prihlasky` = přihlášení k testu na škole (max. 2 přihlášky na uchazeče, bez priorit),
#' od 2024 = přihlášky v DiPSy (až 3 + 2 priority). Meziročně srovnatelné jsou tedy jen roky uvnitř jednoho režimu;
#' pro srovnání přes zlom slouží `podil` = podíl školy na všech přihláškách dané skupiny oborů v kraji a roce.
#' Od 2024 navíc `prihlasky_p1` (1. priority), `kapacita`, `prijati`, percentily přijatých.
build_rada_poptavky <- function(skolobory, legacy) {
  a <- legacy %>% filter(!souhrn_4lete) %>%
    transmute(rok, redizo, skupina_oboru, kraj, rezim = "do2023", prihlasky = prihlaseni,
              percentil_prumer = (cj_percentil_prumer + ma_percentil_prumer) / 2)
  b <- skolobory %>% filter(kolo == 1, jpz, forma_vzdelavani == "den", !zkracene_studium) %>%
    group_by(rok, redizo, skupina_oboru, kraj) %>%
    summarise(rezim = "od2024", n_radku = n(), prihlasky = sum(prihlasky, na.rm = TRUE), prihlasky_p1 = sum(prihlasky_p1, na.rm = TRUE),
              kapacita = sum(kapacita, na.rm = TRUE), prijati = sum(prijati, na.rm = TRUE),
              percentil_prumer = weighted.mean((cj_percentil_prumer + ma_percentil_prumer) / 2, pmax(cjma_konali, 0), na.rm = TRUE),
              percentil_prumer_prijati = weighted.mean(cjma_percentil_prumer_prijati, pmax(cjma_konali_prijati, 0), na.rm = TRUE),
              percentil_min_prijati = suppressWarnings(min(cjma_percentil_min_prijati, na.rm = TRUE)), .groups = "drop") %>%
    mutate(percentil_min_prijati = ifelse(is.finite(percentil_min_prijati), percentil_min_prijati, NA_real_))
  bind_rows(a, b) %>% group_by(rok, kraj, skupina_oboru) %>% mutate(podil = prihlasky / sum(prihlasky, na.rm = TRUE)) %>% ungroup() %>%
    left_join(skolobory %>% arrange(desc(rok)) %>% distinct(redizo, .keep_all = TRUE) %>% select(redizo, nazev_skoly), by = "redizo") %>%
    arrange(redizo, skupina_oboru, rok)
}
