# Kritéria přijímacího řízení jednotlivých škol.
# Zdroj: veřejné rozhraní portálu DiPSy (https://dipsy.gov.cz) - u každého oboru (id_sof z dat CERMAT) je
# dokument "podmínky pro přijetí", který škola nahrála, a údaj o školní části zkoušky.
#   GET  https://api.dipsy.gov.cz/v1/skol-oboro-forma/{id_sof}          -> detail oboru (JSON)
#   POST https://api.dipsy.gov.cz/v1/soubor/{fileId}?skolniRok={rok}    -> dočasný odkaz na soubor
# Dokumenty jdou stáhnout automaticky; jejich OBSAH (váhy, body za olympiády...) je volný text v PDF a do
# strukturované tabulky se přepisuje ručně: code/data_manual/kriteria_{rok}.csv (viz README).
suppressPackageStartupMessages(library(dplyr))

DIPSY_API <- "https://api.dipsy.gov.cz/v1"

#' Výchozí rozsah: Praha, 1. kolo, denní studium - gymnázia 8letá a 4letá a technické obory.
kriteria_rozsah <- function(skolobory, rok = max(skolobory$rok), kraje = "CZ010") {
  skolobory %>% filter(.data$rok == !!rok, kolo == 1, kraj %in% kraje, forma_vzdelavani == "den", !zkracene_studium,
                       typ_skoly %in% c("GY8", "GY4") | technicky)
}

.kriteria_dir <- function(rok, ...) data_dir("raw", "kriteria", rok, ...)

#' Stáhne detail oboru a dokument s kritérii pro zadané řádky `skolobory`. Idempotentní.
#' @return (neviditelně) index stažených dokumentů; ukládá se i do data/raw/kriteria/{rok}/index.csv
download_kriteria <- function(obory, pause = 0.3, force = FALSE) {
  stopifnot(length(unique(obory$rok)) == 1)
  rok <- obory$rok[1]
  dir.create(.kriteria_dir(rok, "detail"), recursive = TRUE, showWarnings = FALSE)
  dir.create(.kriteria_dir(rok, "dokumenty"), recursive = TRUE, showWarnings = FALSE)
  h <- function() curl::new_handle(useragent = "R-curl", timeout = 60)
  idx <- lapply(seq_len(nrow(obory)), function(i) {
    id <- obory$id_sof[i]; jf <- .kriteria_dir(rok, "detail", paste0(id, ".json"))
    tryCatch({
      if (!file.exists(jf) || force) { curl::curl_download(paste0(DIPSY_API, "/skol-oboro-forma/", id), jf, handle = h(), quiet = TRUE); Sys.sleep(pause) }
      d <- jsonlite::fromJSON(jf, simplifyVector = FALSE)$data
      f <- d$podminkyProPrijeti; soubor <- NA_character_
      if (!is.null(f$fileId)) {
        ext <- tolower(tools::file_ext(f$filename)); if (!nzchar(ext)) ext <- "pdf"
        soubor <- paste0(f$fileId, ".", ext); dest <- .kriteria_dir(rok, "dokumenty", soubor)
        if (!file.exists(dest) || force) {
          hh <- h(); curl::handle_setopt(hh, copypostfields = "", customrequest = "POST")
          r <- curl::curl_fetch_memory(paste0(DIPSY_API, "/soubor/", f$fileId, "?skolniRok=", rok), handle = hh)
          url <- jsonlite::fromJSON(rawToChar(r$content))$data$file$downloadUrl
          curl::curl_download(url, dest, handle = h(), quiet = TRUE); Sys.sleep(pause)
        }
      }
      data.frame(rok = rok, id_sof = id, redizo = obory$redizo[i], kkov = obory$kkov[i], zamereni = obory$zamereni_oboru[i],
                 skola = obory$skola[i], web = d$reditelstviSkoly$web %||% NA_character_, skolni_cast = d$skolniCast %||% NA_character_,
                 dokument = soubor, dokument_nazev = f$filename %||% NA_character_,
                 vysledky_file_id = d$vysledkyPrijeti$fileId %||% NA_character_, vysledky_nazev = d$vysledkyPrijeti$filename %||% NA_character_)
    }, error = function(e) { message("CHYBA: ", id, " - ", conditionMessage(e)); NULL })
  })
  idx <- bind_rows(idx)
  utils::write.csv(idx, .kriteria_dir(rok, "index.csv"), row.names = FALSE)
  message(sprintf("kriteria %d: %d oboru, %d s dokumentem, %d ruznych dokumentu", rok, nrow(idx), sum(!is.na(idx$dokument)), n_distinct(na.omit(idx$dokument))))
  invisible(idx)
}
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

#' Index stažených dokumentů s kritérii (obor -> soubor).
read_kriteria_index <- function(rok) utils::read.csv(.kriteria_dir(rok, "index.csv"), stringsAsFactors = FALSE, colClasses = "character") %>% mutate(rok = as.integer(rok))

#' Načte ručně udržované tabulky kritérií (code/data_manual/kriteria_{rok}.csv) a sjednotí typy.
#' 1 řádek = obor (id_sof). Body jsou ve škále, kterou používá škola (`max_body_celkem`); srovnatelná mezi školami
#' je `jpz_vaha_pct` a odvozené podíly `*_podil` (část / max_body_celkem).
read_kriteria <- function(soubory) {
  num <- c("max_body_celkem", "jpz_max_body", "jpz_cj_max", "jpz_ma_max", "jpz_vaha_pct", "skolni_zkouska_max_body",
           "prospech_max_body", "souteze_max_body", "jine_max_body", "pocet_prijimanych")
  bind_rows(lapply(soubory, function(f) utils::read.csv(f, stringsAsFactors = FALSE, na.strings = "", colClasses = "character", encoding = "UTF-8"))) %>%
    mutate(rok = as.integer(rok), across(all_of(num), as.numeric), skolni_zkouska = skolni_zkouska == "TRUE", overeno = overeno == "TRUE",
           across(c(skolni_zkouska_max_body, prospech_max_body, souteze_max_body, jine_max_body),
                  ~ifelse(!is.na(max_body_celkem) & max_body_celkem > 0, .x / max_body_celkem, NA_real_), .names = "{sub('_max_body', '', .col)}_podil")) %>%
    as_tibble()
}
