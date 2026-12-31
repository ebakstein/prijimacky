# Předpočítané tabulky pro Shiny aplikaci (data/app/*.rds). Aplikace nečte individuální data uchazečů.
suppressPackageStartupMessages({ library(dplyr); library(tidyr) })

#' Model šance na přijetí pro jeden obor: logistická křivka přijetí podle percentilu ČJ+MA.
#' Vstup: přihlášky, o kterých se rozhodovalo (bez "přijat na vyšší prioritu"), všechny roky dohromady
#' (percentil je mezi roky srovnatelný). Dvě slabá pseudopozorování "proti směru" zajišťují konečný odhad i tam,
#' kde je hranice ostrá. Vrací a, b (logit = a + b * percentil) a počty.
.fit_sance <- function(pct, y) {
  n <- length(y); n1 <- sum(y)
  if (n < 15 || n1 == 0 || n1 == n) return(c(a = NA_real_, b = NA_real_))
  x <- cbind(1, c(pct, 0, 100)); yy <- c(y, 1, 0); w <- c(rep(1, n), 0.25, 0.25)
  f <- tryCatch(suppressWarnings(stats::glm.fit(x, yy, weights = w, family = stats::binomial())), error = function(e) NULL)
  if (is.null(f) || any(!is.finite(f$coefficients))) return(c(a = NA_real_, b = NA_real_))
  c(a = unname(f$coefficients[1]), b = unname(f$coefficients[2]))
}

RE_CIZI_JAZYK <- "anglick|angličtin|\\bAJ\\b|cizí(ho|m)? jazy|němčin|německ|\\bNJ\\b|francouz|španěl|jazykov(ý|é|ého|á) (test|zkoušk|certifik)"

#' Postaví všechny tabulky pro aplikaci.
build_app_data <- function(skolobory = load_data("skolobory"), uchazeci = load_data("uchazeci"), kriteria = load_data("kriteria"),
                           rada = load_data("rada_poptavky"), demografie = load_data("demografie")) {
  so <- skolobory %>% filter(kolo == 1, jpz)
  # Klíč školy v aplikaci = REDIZO + kraj (jedno REDIZO může mít pracoviště ve více krajích, např. PORG).
  obory <- prehled_oboru(so) %>% mutate(skid = paste(redizo, kraj), klic = paste(skid, kkov), test = test_z_kkov(kkov))
  kraj_redizo <- obory %>% distinct(redizo, kraj) %>% group_by(redizo) %>% filter(n() == 1) %>% ungroup()   # jen jednoznačné
  kriteria <- kriteria %>% left_join(so %>% distinct(rok, id_sof, kraj), by = c("rok", "id_sof")) %>% mutate(skid = paste(redizo, kraj))

  # kritéria na úrovni škola × obor (sloučení zaměření); platí pro rok, ze kterého jsou
  kr <- kriteria %>% group_by(skid, kkov) %>%
    summarise(kriteria_rok = max(rok), vaha_jpz = median(jpz_vaha_pct, na.rm = TRUE),
              ma_skolni_zkousku = any(skolni_zkouska %in% TRUE), ma_prospech = any(prospech_max_body > 0, na.rm = TRUE),
              ma_souteze = any(souteze_max_body > 0, na.rm = TRUE) | any(is.na(souteze_max_body) & !is.na(souteze_popis)),
              ma_jine = any(jine_max_body > 0, na.rm = TRUE),
              # body ve škále školy (medián přes zaměření) pro přepočet bonusů na body testu v záložce Moje šance
              k_max = median(max_body_celkem, na.rm = TRUE), k_jpz = median(jpz_max_body, na.rm = TRUE),
              k_prospech = median(prospech_max_body, na.rm = TRUE), k_souteze = median(souteze_max_body, na.rm = TRUE),
              souteze_bez_stropu = any(is.na(souteze_max_body) & !is.na(souteze_popis)),
              # cizí jazyk ve školní zkoušce nebo jako bodované kritérium (certifikáty); odhad z textu popisu
              ma_jazykovy_test = any(grepl(RE_CIZI_JAZYK, paste(skolni_zkouska_popis, jine_popis), ignore.case = TRUE)), ruzne_vahy_cj_ma = any(jpz_cj_max != jpz_ma_max, na.rm = TRUE), .groups = "drop") %>%
    mutate(jen_jpz = !is.na(vaha_jpz) & vaha_jpz >= 99.5, across(c(vaha_jpz, k_max, k_jpz, k_prospech, k_souteze), ~ifelse(is.finite(.x), .x, NA_real_)))
  obory <- obory %>% left_join(kr, by = c("skid", "kkov")) %>% mutate(ma_kriteria = !is.na(kriteria_rok))

  zamereni <- prehled_skol(so) %>% mutate(klic = paste(redizo, kraj, kkov))

  u <- uchazeci %>% filter(kolo == 1, !is.na(cjma), !is.na(vysledek), forma_vzdelavani == "den", !zkracene_studium) %>%
    select(-any_of("kraj")) %>% inner_join(kraj_redizo, by = "redizo") %>%   # data uchazečů neznají pracoviště: vícekrajová REDIZO vynechána
    mutate(klic = paste(redizo, kraj, kkov),
           vysl = case_when(vysledek == "prijat" | grepl("^vzdal_se", vysledek) ~ "prijat", vysledek == "vyssi_priorita" ~ "vyssi_priorita",
                            vysledek == "kapacita" ~ "kapacita", TRUE ~ "podminky"))
  rozdeleni <- u %>% count(rok, klic, body = round(cjma), vysl, name = "n")

  d <- u %>% filter(vysl != "vyssi_priorita") %>% mutate(y = as.integer(vysl == "prijat"))
  sance <- d %>% group_by(klic) %>%
    summarise(n_rozhod = n(), n_prijat = sum(y), n_kapacita = sum(vysl == "kapacita"), roky = n_distinct(rok),
              fit = list(.fit_sance(percentil_cjma, y)), .groups = "drop") %>%
    mutate(a = vapply(fit, function(f) f[["a"]], 0), b = vapply(fit, function(f) f[["b"]], 0)) %>% select(-fit) %>%
    mutate(stav = case_when(n_rozhod < 15 ~ "malo_dat", n_prijat == n_rozhod ~ "bez_previsu", n_prijat == 0 ~ "nikdo",
                            is.na(b) ~ "malo_dat", b <= 0.005 ~ "body_nerozhoduji", TRUE ~ "ok"),
           hranice50 = ifelse(stav == "ok", pmin(pmax(-a / b, 0), 100), NA_real_))

  # převod bodů na percentil: pro každý rok, test a počet bodů 0-100
  prevod <- uchazeci %>% filter(kolo == 1, !is.na(cjma)) %>% distinct(id_uchazec, rok, test, cjma, percentil_cjma) %>%
    group_by(rok, test, body = cjma) %>% summarise(percentil = mean(percentil_cjma), .groups = "drop") %>%
    group_by(rok, test) %>% reframe(percentil = stats::approx(body, percentil, xout = seq(0, 100, 0.5), rule = 2)$y, body = seq(0, 100, 0.5))

  list(obory = obory, zamereni = zamereni, kriteria = kriteria, rozdeleni = rozdeleni, sance = sance, prevod = prevod,
       rada = rada, demografie = demografie, geo = read_kraje_geo(),
       meta = list(postaveno = Sys.time(), roky = sort(unique(obory$rok))))
}
