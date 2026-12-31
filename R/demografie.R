# Demografie: velikost ročníků (kohort), ze kterých se uchazeči hlásí.
#  (a) MŠMT, Statistická ročenka školství - výkonové ukazatele, tabulka C1.4.1
#      "Základní vzdělávání - žáci v ročnících - podle území" (stav k 30. 9. školního roku)
#      https://statis.msmt.gov.cz/rocenka/rocenka.asp  (formulář; tabulka se vrací jako HTML)
#  (b) ČSÚ, otevřená data, sada 130181 "Obyvatelstvo podle jednotek věku a pohlaví" (stav k 31. 12.)
#      https://vdb.czso.cz/pll/eweb/package_show?id=130181r25  (r23..r25 = stav 2022..2024)
suppressPackageStartupMessages({ library(dplyr); library(tidyr) })

MSMT_URL <- "https://statis.msmt.gov.cz/rocenka/rocenka.asp"
MSMT_TAB <- "C1.4.1"
# kód školního roku ve formuláři ročenky -> rok začátku školního roku
MSMT_ROKY <- c(`10` = 2015, `11` = 2016, `12` = 2017, `13` = 2018, `14` = 2019, `15` = 2020,
               `16` = 2021, `17` = 2022, `18` = 2023, `19` = 2024, `20` = 2025)
CZSO_SADY <- setNames(sprintf("130181r%d", 23:25), 2022:2024)   # rok stavu k 31.12. -> id sady (starší sady r19-r22 jsou jen za SO ORP)

.msmt_file <- function(rok) file.path("demografie", sprintf("msmt_%s_%d-%02d.html", MSMT_TAB, rok, (rok + 1) %% 100))
.czso_file <- function(rok) file.path("demografie", sprintf("czso_obyv_vek_%d.csv", rok))

.manifest_add <- function(cesta, url) {
  dest <- data_dir("raw", cesta); m <- read_manifest(); m <- m[m$cesta != cesta, ]
  m <- rbind(m, data.frame(cesta = cesta, url = url, stazeno = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                           velikost = file.size(dest), sha256 = digest::digest(dest, algo = "sha256", file = TRUE)))
  utils::write.csv(m[order(m$cesta), ], manifest_path(), row.names = FALSE)
}

#' Stáhne jednu tabulku ročenky MŠMT (formulář vyžaduje session: rok -> kapitola -> tabulka).
.msmt_download <- function(kod, cesta, pause = 1) {
  dest <- data_dir("raw", cesta)
  h <- curl::new_handle(useragent = "R-curl", timeout = 120); curl::handle_setopt(h, cookiefile = "")
  post <- function(body) { curl::handle_setopt(h, copypostfields = body); curl::curl_fetch_memory(MSMT_URL, handle = h) }
  curl::curl_fetch_memory(MSMT_URL, handle = h)
  post(paste0("rck=", kod)); post(paste0("kapit=", substr(MSMT_TAB, 1, 1)))
  r <- post(paste0("tab=", MSMT_TAB))
  html <- iconv(rawToChar(r$content), "CP1250", "UTF-8")
  if (r$status_code != 200 || !grepl('class="tbl"', html, fixed = TRUE) || !grepl("CZ010", html, fixed = TRUE))
    stop("MŠMT: tabulka ", MSMT_TAB, " pro kód roku ", kod, " se nevrátila")
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  writeLines(html, dest, useBytes = TRUE)
  .manifest_add(cesta, paste0(MSMT_URL, " [POST rck=", kod, "; kapit=C; tab=", MSMT_TAB, "]"))
  message("stazeno: ", cesta); Sys.sleep(pause)
}

#' Stáhne demografická data (MŠMT + ČSÚ). Idempotentní; chyby jednotlivých souborů jen hlásí.
download_demografie <- function(force = FALSE) {
  for (kod in names(MSMT_ROKY)) {
    cesta <- .msmt_file(MSMT_ROKY[[kod]])
    if (file.exists(data_dir("raw", cesta)) && !force) next
    tryCatch(.msmt_download(kod, cesta), error = function(e) message("CHYBA: ", cesta, " - ", conditionMessage(e)))
  }
  for (rok in names(CZSO_SADY)) {
    cesta <- .czso_file(as.integer(rok))
    if (file.exists(data_dir("raw", cesta)) && !force) next
    tryCatch({
      meta <- jsonlite::fromJSON(paste0("https://vdb.czso.cz/pll/eweb/package_show?id=", CZSO_SADY[[rok]]))
      url <- meta$result$resources$url[grepl("\\.csv$", meta$result$resources$url)][1]
      download_one(url, cesta, force = force)
    }, error = function(e) message("CHYBA: ", cesta, " - ", conditionMessage(e)))
  }
  invisible(TRUE)
}

.kraj_kod <- function(nazev) {
  n <- gsub("^Kraj | kraj$", "", trimws(nazev)); k <- gsub("^Kraj | kraj$", "", KRAJE)
  names(KRAJE)[match(n, k)]
}

#' MŠMT C1.4.1: žáci ZŠ podle ročníků a krajů (vč. speciálních tříd), stav k 30. 9.
#' @return tibble skolni_rok (rok začátku), kraj, rocnik (1-9), zaci
read_msmt_rocniky <- function(roky = unname(MSMT_ROKY)) {
  bind_rows(lapply(roky, function(rok) {
    p <- data_dir("raw", .msmt_file(rok)); if (!file.exists(p)) return(NULL)
    tb <- rvest::html_table(rvest::html_element(xml2::read_html(p, encoding = "UTF-8"), "table.tbl"), header = FALSE)
    tb <- as.data.frame(tb, stringsAsFactors = FALSE)
    h2 <- as.character(unlist(tb[2, ])); h3 <- as.character(unlist(tb[3, ]))   # 2. řádek hlavičky = ročník, 3. = celkem / z toho 10leté
    kodcol <- which(vapply(tb, function(col) any(col == "CZ010", na.rm = TRUE), TRUE))[1]
    rows <- which(grepl("^CZ0[0-9]{2}$", tb[[kodcol]]))
    rows <- rows[!duplicated(tb[[kodcol]][rows])]             # 1. blok = celkem; další bloky = běžné / speciální třídy
    out <- lapply(1:9, function(g) {
      j <- which(grepl(sprintf("^%d\\. ročník", g), h2) & !grepl("z toho", h3))[1]
      data.frame(skolni_rok = rok, kraj = tb[[kodcol]][rows], rocnik = g,
                 zaci = as.integer(gsub("[^0-9]", "", tb[[j]][rows])))
    })
    bind_rows(out)
  })) %>% as_tibble()
}

#' ČSÚ: obyvatelstvo podle jednotek věku v krajích (obě pohlaví dohromady), stav k 31. 12.
#' @return tibble rok_stavu, kraj, vek, obyvatel, rok_narozeni
read_czso_vek <- function(roky = as.integer(names(CZSO_SADY))) {
  bind_rows(lapply(roky, function(rok) {
    p <- data_dir("raw", .czso_file(rok)); if (!file.exists(p)) return(NULL)
    x <- data.table::fread(p, encoding = "UTF-8", colClasses = "character", showProgress = FALSE)
    x <- x[x$uzemi_cis == "100" & (is.na(x$pohlavi_kod) | x$pohlavi_kod == "") & grepl("^[0-9]+$", x$vek_txt), ]
    tibble(rok_stavu = as.integer(substr(x$obdobi, 1, 4)), kraj = .kraj_kod(x$uzemi_txt), vek = as.integer(x$vek_txt),
           obyvatel = as.integer(x$hodnota)) %>% mutate(rok_narozeni = rok_stavu - vek)
  })) %>% filter(!is.na(kraj)) %>% distinct()
}

#' Velikost ročníku ZŠ, ze kterého se hlásí uchazeči v roce `rok` (jaro), podle kraje ZŠ.
#' rocnik 5 -> osmiletá gymnázia, 7 -> šestiletá, 9 -> čtyřleté obory.
#' Skutečnost: žáci daného ročníku ve školním roce (rok-1)/rok.
#' Projekce (`zdroj = "projekce"`): pro roky, kde školní rok ještě není v ročence, se posune nižší ročník
#' z posledního dostupného školního roku a vynásobí průměrnou mírou přechodu mezi ročníky za poslední 3 roky
#' (zachytí odchody na víceletá gymnázia i migraci).
#' `kohorta_csu`: obyvatelé kraje v odpovídajícím věku podle posledního stavu ČSÚ
#'   (1/3 narozených v roce rok-rocnik-7 + 2/3 v roce rok-rocnik-6; školní ročník = narození září-srpen).
build_demografie <- function(msmt = read_msmt_rocniky(), czso = read_czso_vek(), roky_pz = 2017:2030) {
  last <- max(msmt$skolni_rok)
  prechod <- msmt %>% inner_join(msmt %>% transmute(skolni_rok = skolni_rok + 1L, kraj, rocnik = rocnik + 1L, predchozi = zaci),
                                 by = c("skolni_rok", "kraj", "rocnik")) %>%
    filter(skolni_rok > last - 3) %>% group_by(kraj, rocnik) %>% summarise(mira = sum(zaci) / sum(predchozi), .groups = "drop")
  grid <- expand.grid(rok = roky_pz, kraj = names(KRAJE), rocnik = c(5L, 7L, 9L), stringsAsFactors = FALSE) %>% as_tibble()
  skut <- msmt %>% transmute(rok = skolni_rok + 1L, kraj, rocnik, zaci)
  proj <- grid %>% filter(rok - 1L > last) %>% mutate(k = rok - 1L - last, r0 = rocnik - k) %>% filter(r0 >= 1) %>%
    rowwise() %>% mutate(zaci = {
      z <- msmt$zaci[msmt$skolni_rok == last & msmt$kraj == kraj & msmt$rocnik == r0]
      m <- prod(prechod$mira[prechod$kraj == kraj & prechod$rocnik > r0 & prechod$rocnik <= rocnik])
      as.integer(round(z * m)) }) %>% ungroup() %>% select(rok, kraj, rocnik, zaci_proj = zaci)
  cz <- czso %>% filter(rok_stavu == max(rok_stavu)) %>% select(kraj, rok_narozeni, obyvatel)
  grid %>% left_join(skut, by = c("rok", "kraj", "rocnik")) %>% left_join(proj, by = c("rok", "kraj", "rocnik")) %>%
    mutate(zdroj = ifelse(!is.na(zaci), "skutecnost", ifelse(!is.na(zaci_proj), "projekce", NA_character_)),
           zaci = coalesce(zaci, zaci_proj), nar_a = rok - rocnik - 7L, nar_b = rok - rocnik - 6L) %>%
    select(-zaci_proj) %>%
    left_join(cz %>% rename(nar_a = rok_narozeni, n_a = obyvatel), by = c("kraj", "nar_a")) %>%
    left_join(cz %>% rename(nar_b = rok_narozeni, n_b = obyvatel), by = c("kraj", "nar_b")) %>%
    mutate(kohorta_csu = round(n_a / 3 + 2 * n_b / 3), kraj_nazev = unname(KRAJE[kraj])) %>%
    select(rok, kraj, kraj_nazev, rocnik, zaci, zdroj, kohorta_csu) %>% arrange(rocnik, kraj, rok)
}
