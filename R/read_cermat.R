# Načítání zdrojových xlsx CERMAT do sjednocených tabulek.
suppressPackageStartupMessages({ library(dplyr); library(tidyr) })

.raw_path <- function(sada, rok, kolo = NA, typ = "vysledky") {
  s <- cermat_sources()
  i <- s$sada == sada & s$rok == rok & s$typ == typ & (is.na(kolo) | s$kolo %in% kolo)
  if (sum(i) != 1) stop("Soubor nenalezen v katalogu: ", sada, " ", rok, " kolo ", kolo, " ", typ)
  p <- data_dir("raw", s$cesta[i])
  if (!file.exists(p)) stop("Soubor není stažen: ", p, " (spusťte scripts/01_download.R)")
  p
}

.num <- function(x) suppressWarnings(as.numeric(x))

#' Školy × obory × zaměření v novém systému (2024+).
#' @param typ "vysledky" (vše: kapacita, přihlášky, přijatí, JPZ), "prihlasky" nebo "kapacity" (podmnožiny sloupců).
#' Výsledky testů: CERMAT uvádí procentní skór (0-100 % za předmět, 0-200 za ČJ+MA); zde se převádí na
#' skutečné body testu (`*_body_*`: 0-50 za předmět, 0-100 za ČJ+MA; 1 bod = 2 %).
#' @return tibble, 1 řádek = škola (IZO) × obor × zaměření × forma; klíč `id_sof` (unikátní v rámci roku a kola).
read_skolobory <- function(rok, kolo = 1, typ = c("vysledky", "prihlasky", "kapacity")) {
  typ <- match.arg(typ)
  x <- readxl::read_excel(.raw_path("skolobory", rok, kolo, typ), sheet = 1, col_types = "text")
  names(x) <- clean_names_cermat(names(x))
  txt <- c("id_sof", "id_so", "izo", "redizo", "nazev_skoly", "ulice", "obec", "psc", "kraj", "kraj_nazev",
           "okres", "okres_nazev", "orp", "orp_nazev", "zrizovatel_nazev", "maturitni_status", "typ_skoly",
           "typ_skoly_nazev", "skupina_oboru", "kkov", "obor_nazev", "zamereni_oboru", "forma_vzdelavani",
           "zkracene_studium", "jazyk_studia")
  x <- x %>%
    mutate(across(-any_of(txt), .num)) %>%
    mutate(across(matches("_body_"), ~.x / 2)) %>%
    mutate(across(any_of(c("rok", "kolo", "rocnik", "zrizovatel", "povinnost_jpz", "delka_studia", "kapacita")), as.integer),
           across(matches("^(prihlasky|prijati|nepr_)|_konali"), as.integer),
           maturitni = maturitni_status == "maturitní",
           jpz = povinnost_jpz == 1L,
           zkracene_studium = zkracene_studium == "ano",
           zamereni_oboru = ifelse(is.na(zamereni_oboru), "", zamereni_oboru)) %>%
    select(-maturitni_status, -povinnost_jpz)
  x
}

#' Uchazeči a jejich přihlášky (2024+), anonymizovaná individuální data.
#' @param format "long": 1 řádek = uchazeč × přihláška (priorita); "wide": 1 řádek = uchazeč, jak je ve zdroji.
#' @return tibble. `id_uchazec` je umělé ID (rok-kolo-pořadí řádku), mezi koly ani roky nelze uchazeče propojit.
#'   `vysledek`: "prijat", "vyssi_priorita" (přijat na vyšší prioritě - není neúspěch), "kapacita",
#'   "podminky", "vzdal_se". Body lepšího pokusu (převedeno z % skóru, 1 bod = 2 %): `cj`, `ma` 0-50, `cjma` 0-100.
read_uchazeci <- function(rok, kolo = 1, format = c("long", "wide")) {
  format <- match.arg(format)
  x <- readxl::read_excel(.raw_path("uchazeci", rok, kolo, "uchazeci"), sheet = 1, col_types = "text")
  x <- x %>%
    mutate(id_uchazec = sprintf("%d-%d-%06d", as.integer(rok), as.integer(kolo), row_number()),
           rok = as.integer(rok), kolo = as.integer(kolo),
           cjma = .num(c_m_procentni_skor) / 2, cj = .num(c_procentni_skor) / 2, ma = .num(m_procentni_skor) / 2) %>%
    select(-c_m_procentni_skor, -c_procentni_skor, -m_procentni_skor)
  if (!"rocnik" %in% names(x)) x$rocnik <- NA_character_
  x$rocnik <- as.integer(x$rocnik)
  if (format == "wide") return(relocate(x, id_uchazec, rok, kolo, rocnik, cjma, cj, ma))
  x %>%
    pivot_longer(matches("^ss[1-5]_"), names_to = c("priorita", ".value"), names_pattern = "^ss([1-5])_(.*)$") %>%
    filter(!is.na(redizo)) %>%
    group_by(id_uchazec) %>% mutate(n_prihlasek = n()) %>% ungroup() %>%
    transmute(id_uchazec, rok, kolo, rocnik, cjma, cj, ma, n_prihlasek,
              priorita = as.integer(priorita), redizo, zrizovatel = as.integer(zrizovatel), kkov,
              forma_vzdelavani = forma, zkracene_studium = zkraceno == "1",
              prijat = prijat == "1",
              vysledek = case_when(prijat ~ "prijat",
                                   duvod_neprijeti == "prijat_na_vyssi_prioritu" ~ "vyssi_priorita",
                                   duvod_neprijeti == "pro_nedostacujici_kapacitu" ~ "kapacita",
                                   duvod_neprijeti == "pro_nesplneni_podminek" ~ "podminky",
                                   duvod_neprijeti == "vzdal_se_prijeti" ~ "vzdal_se",
                                   TRUE ~ duvod_neprijeti))
}

#' Legenda (popis sloupců) k datům uchazečů.
read_legenda <- function(rok, kolo = 1) {
  x <- readxl::read_excel(.raw_path("uchazeci", rok, kolo, "uchazeci"), sheet = "legenda", col_names = FALSE, .name_repair = "minimal")
  x <- as.data.frame(x); if (ncol(x) == 1) x[[2]] <- NA_character_
  names(x) <- c("sloupec", "vysvetlivka"); x
}

#' Starší výsledky JPZ (2017-2023): škola × skupina oborů, bez údajů o přijetí a kapacitě.
#' Ponechány jen řádky škol (REDIZO); souhrny za kraje/ČR se zahazují.
#' Řádky se skupinou "4LETÉ OBORY" jsou součet školy přes všechny 4leté skupiny -> `souhrn_4lete = TRUE`.
#' `prihlaseni_*` = počet přihlášek s testem na daný obor (do 2023 měl uchazeč max. 2 přihlášky).
#' Malé počty jsou ve zdroji skryté ("." / "–") -> NA.
read_legacy <- function(rok) {
  x <- readxl::read_excel(.raw_path("legacy", rok), sheet = 1, col_names = FALSE, col_types = "text", .name_repair = "minimal")
  x <- as.data.frame(x, stringsAsFactors = FALSE)
  hdr <- as.character(unlist(x[2, ]))
  stopifnot(grepl("^REDIZO", hdr[1]), hdr[9] == "PŘIHLÁŠENI")
  ma0 <- which(hdr == "PŘIHLÁŠENI")[2]                    # první sloupec bloku matematiky
  blk <- function(from, to) {
    h <- hdr[from:to]; b <- x[, from:to, drop = FALSE]
    g <- function(pat) { j <- grep(pat, h); if (length(j)) .num(b[[j[1]]]) else NA_real_ }
    data.frame(prihlaseni = g("^PŘIHLÁŠENI"), konali = g("^KONALI"), percentil_prumer = g("^PRŮMĚRNÉ PERCENTIL"),
               percentil_sd = g("^SMĚRODATNÁ"))
  }
  cj <- blk(9, ma0 - 1); ma <- blk(ma0, max(which(!is.na(hdr))))
  out <- tibble(rok = as.integer(rok), redizo = x[[1]], skupina_oboru = x[[2]], rocnik = suppressWarnings(as.integer(x[[3]])),
                nazev_skoly = x[[4]], adresa = x[[5]], kraj = x[[6]], kraj_nazev = x[[7]], zrizovatel = suppressWarnings(as.integer(x[[8]])),
                prihlaseni_cj = as.integer(cj$prihlaseni), konali_cj = as.integer(cj$konali),
                cj_percentil_prumer = cj$percentil_prumer, cj_percentil_sd = cj$percentil_sd,
                prihlaseni_ma = as.integer(ma$prihlaseni), konali_ma = as.integer(ma$konali),
                ma_percentil_prumer = ma$percentil_prumer, ma_percentil_sd = ma$percentil_sd)
  out %>% filter(grepl("^[0-9]{9}$", redizo)) %>%
    mutate(souhrn_4lete = skupina_oboru == "4LETÉ OBORY",
           prihlaseni = pmax(prihlaseni_cj, prihlaseni_ma, na.rm = TRUE))
}
