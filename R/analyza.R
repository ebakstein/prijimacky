# Analytické funkce nad zpracovanými tabulkami (používá EDA, později modelování a Shiny).
suppressPackageStartupMessages({ library(dplyr); library(tidyr) })

#' Přehled náročnosti: 1 řádek = škola × obor × zaměření v daném roce a kole.
#' previs = přihlášky / kapacita; p1_na_misto = přihlášky s 1. prioritou / kapacita (lepší míra skutečného zájmu);
#' podil_p1_prijati = podíl přijatých, kteří měli školu jako 1. prioritu.
prehled_skol <- function(skolobory) {
  skolobory %>% transmute(
    rok, kolo, redizo, id_sof, skola, obec, kraj, kraj_nazev, zrizovatel_nazev, typ_skoly, skupina_oboru, kkov, obor_nazev,
    zamereni = zamereni_oboru, technicky, kapacita, prihlasky, prihlasky_p1, prijati,
    previs = ifelse(kapacita > 0, prihlasky / kapacita, NA_real_),
    p1_na_misto = ifelse(kapacita > 0, prihlasky_p1 / kapacita, NA_real_),
    podil_p1_prijati = ifelse(prijati > 0, prijati_p1 / prijati, NA_real_),
    naplnenost = ifelse(kapacita > 0, prijati / kapacita, NA_real_),
    body_min_prijati = cjma_body_min_prijati, body_prumer_prijati = cjma_body_prumer_prijati,
    percentil_min_prijati = cjma_percentil_min_prijati, percentil_prumer_prijati = cjma_percentil_prumer_prijati,
    percentil_prumer_vsichni = cjma_percentil_prumer, nepr_kapacita, nepr_podminky, nepr_vyssi_priorita)
}

#' Empirická šance na přijetí podle percentilu JPZ.
#' Jednotka = přihláška, o které se skutečně rozhodovalo: vyřazeny přihlášky s výsledkem "vyssi_priorita"
#' (uchazeč byl přijat na škole, kterou chtěl víc - není to neúspěch a nevíme, jak by dopadl).
#' @param sirka šířka pásma percentilu
sance_podle_percentilu <- function(uchazeci, sirka = 5, skupiny = c("rok", "typ_skoly")) {
  uchazeci %>% filter(!is.na(percentil_cjma), vysledek != "vyssi_priorita", !is.na(vysledek)) %>%
    mutate(pasmo = pmin(floor(percentil_cjma / sirka) * sirka, 100 - sirka) + sirka / 2) %>%
    group_by(across(all_of(c(skupiny, "pasmo")))) %>%
    summarise(n = n(), prijato = sum(prijat), sance = prijato / n, .groups = "drop")
}

#' Úspěšnost uchazečů (ne přihlášek): byl uchazeč přijat aspoň někam / na 1. prioritu / na obor daného typu?
uspesnost_uchazecu <- function(uchazeci, typ = NULL) {
  u <- uchazeci
  u %>% group_by(rok, kolo, test, id_uchazec) %>%
    summarise(percentil_cjma = first(percentil_cjma), n_prihlasek = first(n_prihlasek),
              prijat_nekam = any(prijat, na.rm = TRUE), prijat_p1 = any(prijat & priorita == 1, na.rm = TRUE),
              priorita_prijeti = ifelse(any(prijat, na.rm = TRUE), min(priorita[prijat %in% TRUE]), NA_integer_),
              hlasi_se_na_typ = if (is.null(typ)) NA else any(typ_skoly %in% typ),
              prijat_na_typ = if (is.null(typ)) NA else any(prijat & typ_skoly %in% typ, na.rm = TRUE), .groups = "drop")
}

#' Převod bodů na percentil: jaké skóre ČJ+MA odpovídá danému percentilu v roce a testu (1. kolo).
body_na_percentil <- function(uchazeci, p = c(25, 50, 75, 80, 85, 90, 95, 99)) {
  uchazeci %>% filter(kolo == 1, !is.na(cjma)) %>% distinct(id_uchazec, rok, test, cjma) %>% group_by(rok, test) %>%
    reframe(percentil = p, body = as.numeric(quantile(cjma, p / 100, type = 1)))
}

#' Test "střídání" (dvouletého cyklu) v řadě poptávky.
#' Pro každou školu × skupinu spočte lag-1 autokorelaci reziduí log(přihlášek) po odečtení průměru školy a
#' společného vývoje skupiny v daném roce (jen z dvojic po sobě jdoucích let, mezery v řadě nevadí).
#' Střídání nahoru-dolů = výrazně záporná hodnota. Protože krátké řady dávají zápornou autokorelaci i u čistého
#' šumu, porovnává se s permutační nulou (náhodné přeházení hodnot mezi roky uvnitř školy).
#' @return list(skoly, pozorovano = průměr přes školy, nula = průměry z permutací, p = podíl permutací <= pozorováno, n_skol)
test_stridani <- function(rada, min_let = 5, min_prihlasek = 30, n_perm = 500, seed = 1) {
  d <- rada %>% filter(!is.na(prihlasky), prihlasky > 0) %>% group_by(redizo, skupina_oboru) %>%
    filter(n() >= min_let, min(prihlasky) >= min_prihlasek) %>% ungroup() %>%
    mutate(y = log(prihlasky)) %>% group_by(skupina_oboru, rok) %>% mutate(y = y - mean(y)) %>%
    group_by(redizo, skupina_oboru) %>% mutate(y = y - mean(y)) %>% arrange(rok, .by_group = TRUE) %>% ungroup()
  ac1 <- function(y, rok) { n <- length(y); ok <- diff(rok) == 1; if (!any(ok) || sum(y^2) == 0) return(NA_real_)
    (sum((y[-1] * y[-n])[ok]) / sum(ok)) / (sum(y^2) / n) }
  sk <- d %>% group_by(redizo, skupina_oboru, kraj) %>% summarise(n = n(), ac1 = ac1(y, rok), sd_log = sd(y), .groups = "drop") %>% filter(!is.na(ac1))
  set.seed(seed)
  g <- split(d[c("y", "rok")], paste(d$redizo, d$skupina_oboru))
  nula <- replicate(n_perm, mean(vapply(g, function(z) ac1(sample(z$y), z$rok), 0), na.rm = TRUE))
  list(skoly = sk, pozorovano = mean(sk$ac1), nula = nula, p = mean(nula <= mean(sk$ac1)), n_skol = nrow(sk))
}

#' Přehled sloučený přes zaměření: 1 řádek = škola × obor (KKOV) v roce a kole, jen denní nezkrácené studium.
#' Názvy zaměření se mezi roky mění, proto je tato úroveň vhodná pro meziroční srovnání.
#' Průměrný percentil přijatých je vážen počtem přijatých s testem, minimum je minimum přes zaměření.
prehled_oboru <- function(skolobory) {
  skolobory %>% filter(forma_vzdelavani == "den", !zkracene_studium) %>%
    group_by(rok, kolo, redizo, kkov, kraj, kraj_nazev, typ_skoly, skupina_oboru, obor_nazev, technicky) %>%
    summarise(skola = first(skola), nazev_skoly = first(nazev_skoly), obec = first(obec), okres_nazev = first(okres_nazev),
              zrizovatel_nazev = first(zrizovatel_nazev), n_zamereni = n(),
              body_prumer_prijati = weighted.mean(cjma_body_prumer_prijati, coalesce(cjma_konali_prijati, 0L), na.rm = TRUE),
              percentil_prumer_vsichni = weighted.mean(cjma_percentil_prumer, coalesce(cjma_konali, 0L), na.rm = TRUE),
              kapacita = sum(kapacita, na.rm = TRUE), prihlasky = sum(prihlasky, na.rm = TRUE),
              prihlasky_p1 = sum(prihlasky_p1, na.rm = TRUE), prijati = sum(prijati, na.rm = TRUE),
              percentil_prumer_prijati = weighted.mean(cjma_percentil_prumer_prijati, coalesce(cjma_konali_prijati, 0L), na.rm = TRUE),
              percentil_min_prijati = suppressWarnings(min(cjma_percentil_min_prijati, na.rm = TRUE)),
              body_min_prijati = suppressWarnings(min(cjma_body_min_prijati, na.rm = TRUE)), .groups = "drop") %>%
    mutate(across(c(percentil_prumer_prijati, percentil_min_prijati, body_min_prijati, body_prumer_prijati, percentil_prumer_vsichni), ~ifelse(is.finite(.x), .x, NA_real_)),
           p1_na_misto = ifelse(kapacita > 0, prihlasky_p1 / kapacita, NA_real_),
           previs = ifelse(kapacita > 0, prihlasky / kapacita, NA_real_))
}
