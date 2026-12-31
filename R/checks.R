# Kontroly konzistence dat. Vrací tabulky / zprávy, nic neopravují.
suppressPackageStartupMessages(library(dplyr))

# Kontrolní součty ze zadání: Praha, 1. kolo (školy / místa / přihlášky / přijatí)
KONTROLNI_SOUCTY <- tibble::tribble(
  ~rok, ~typ_skoly, ~skoly, ~mista, ~prihlasky, ~prijati,
  2024L, "GY8", 40L, 1750L, 14148L, 1722L,  2024L, "GY4", 71L, 3879L, 10496L, 2954L,
  2025L, "GY8", 41L, 1823L, 13337L, 1792L,  2025L, "GY4", 88L, 4756L, 11079L, 3113L,
  2026L, "GY8", 40L, 1741L, 13382L, 1719L,  2026L, "GY4", 85L, 4689L, 11072L, 3256L)

#' Porovná součty za pražská gymnázia s očekávanými hodnotami. Sloupec `ok`.
check_kontrolni_soucty <- function(skolobory, ocekavane = KONTROLNI_SOUCTY) {
  skolobory %>% filter(kraj == "CZ010", kolo == 1, typ_skoly %in% c("GY8", "GY4")) %>% group_by(rok, typ_skoly) %>%
    summarise(skoly = n_distinct(redizo), mista = sum(kapacita, na.rm = TRUE), prihlasky = sum(prihlasky, na.rm = TRUE),
              prijati = sum(prijati, na.rm = TRUE), .groups = "drop") %>%
    full_join(ocekavane, by = c("rok", "typ_skoly"), suffix = c("", "_ocek")) %>%
    mutate(ok = skoly == skoly_ocek & mista == mista_ocek & prihlasky == prihlasky_ocek & prijati == prijati_ocek) %>% arrange(rok, typ_skoly)
}

#' Shoda agregace dat uchazečů s tabulkou školy × obory (po sloučení zaměření).
check_uchazeci_vs_skolobory <- function(uchazeci, skolobory) {
  a <- uchazeci %>% group_by(rok, kolo, redizo, kkov, forma_vzdelavani, zkracene_studium) %>%
    summarise(u_prihlasky = n(), u_prijati = sum(prijat, na.rm = TRUE), .groups = "drop")
  b <- skolobory %>% group_by(rok, kolo, redizo, kkov, forma_vzdelavani, zkracene_studium) %>%
    summarise(s_prihlasky = sum(prihlasky, na.rm = TRUE), s_prijati = sum(prijati, na.rm = TRUE), .groups = "drop")
  full_join(a, b, by = c("rok", "kolo", "redizo", "kkov", "forma_vzdelavani", "zkracene_studium")) %>%
    mutate(across(c(u_prihlasky, u_prijati, s_prihlasky, s_prijati), ~coalesce(.x, 0L))) %>% group_by(rok, kolo) %>%
    summarise(oboru = n(), prihlasky_uchazeci = sum(u_prihlasky), prihlasky_skolobory = sum(s_prihlasky),
              shoda_prihlasek = mean(u_prihlasky == s_prihlasky), prijati_uchazeci = sum(u_prijati), prijati_skolobory = sum(s_prijati),
              shoda_prijatych = mean(u_prijati == s_prijati), .groups = "drop")
}

#' Základní validace; vrací data.frame kontrola / ok / detail.
check_zaklad <- function(skolobory, uchazeci) {
  r <- function(k, ok, d = "") data.frame(kontrola = k, ok = isTRUE(ok), detail = as.character(d))
  u1 <- uchazeci %>% distinct(id_uchazec, cjma, cj, ma)
  rbind(
    r("skolobory: unikátní id_sof v roce a kole", !any(duplicated(skolobory[c("rok", "kolo", "id_sof")]))),
    r("skolobory: kapacita >= 0", all(skolobory$kapacita >= 0, na.rm = TRUE), sum(is.na(skolobory$kapacita))),
    r("skolobory: součet priorit = přihlášky celkem",
      with(skolobory, all(prihlasky_p1 + prihlasky_p2 + prihlasky_p3 + prihlasky_p4 + prihlasky_p5 == prihlasky, na.rm = TRUE))),
    r("skolobory: přijatí <= přihlášky", all(skolobory$prijati <= skolobory$prihlasky, na.rm = TRUE)),
    r("uchazeci: ČJ a MA v 0-50 bodech", all(u1$cj >= 0 & u1$cj <= 50, na.rm = TRUE) && all(u1$ma >= 0 & u1$ma <= 50, na.rm = TRUE)),
    r("uchazeci: ČJ+MA = ČJ + MA", mean(u1$cjma == u1$cj + u1$ma, na.rm = TRUE) > 0.999, mean(u1$cjma == u1$cj + u1$ma, na.rm = TRUE)),
    r("uchazeci: nejvýše 5 přihlášek", max(uchazeci$n_prihlasek) <= 5, max(uchazeci$n_prihlasek)),
    r("uchazeci: nejvýše 1 přijetí na uchazeče (podíl)",
      { np <- uchazeci %>% group_by(id_uchazec) %>% summarise(n = sum(prijat, na.rm = TRUE)); mean(np$n <= 1) > 0.999 },
      { np <- uchazeci %>% group_by(id_uchazec) %>% summarise(n = sum(prijat, na.rm = TRUE)); sum(np$n > 1) }),
    r("uchazeci: obor nalezen ve skolobory (podíl přihlášek)", mean(!is.na(uchazeci$typ_skoly)) > 0.99, round(mean(!is.na(uchazeci$typ_skoly)), 5)))
}
