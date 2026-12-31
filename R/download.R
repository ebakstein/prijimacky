# Stahování zdrojových souborů do data/raw + evidence v MANIFEST.csv.

manifest_path <- function() data_dir("raw", "MANIFEST.csv")

read_manifest <- function() {
  p <- manifest_path()
  if (!file.exists(p)) {
    return(data.frame(cesta = character(), url = character(), stazeno = character(),
                      velikost = numeric(), sha256 = character()))
  }
  utils::read.csv(p, stringsAsFactors = FALSE, colClasses = c(velikost = "numeric"))
}

#' Stáhne jeden soubor (pokud ještě není) a zapíše ho do manifestu.
download_one <- function(url, cesta, force = FALSE, pause = 1) {
  dest <- data_dir("raw", cesta)
  if (file.exists(dest) && file.size(dest) > 0 && !force) return(invisible(FALSE))
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(dest, ".part")
  h <- curl::new_handle(useragent = "R-curl", timeout = 600, failonerror = TRUE)
  curl::curl_download(url, tmp, handle = h, quiet = TRUE)
  file.rename(tmp, dest)
  m <- read_manifest()
  m <- m[m$cesta != cesta, ]
  m <- rbind(m, data.frame(cesta = cesta, url = url, stazeno = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                           velikost = file.size(dest),
                           sha256 = digest::digest(dest, algo = "sha256", file = TRUE)))
  utils::write.csv(m[order(m$cesta), ], manifest_path(), row.names = FALSE)
  message("stazeno: ", cesta, " (", round(file.size(dest) / 1e6, 2), " MB)")
  Sys.sleep(pause)
  invisible(TRUE)
}

#' Stáhne všechny soubory z tabulky se sloupci url, cesta. Chybějící soubory jen nahlásí.
download_all <- function(src = cermat_sources(), force = FALSE) {
  ok <- vapply(seq_len(nrow(src)), function(i) {
    tryCatch({ download_one(src$url[i], src$cesta[i], force = force); TRUE },
             error = function(e) { message("CHYBA: ", src$url[i], " - ", conditionMessage(e)); FALSE })
  }, logical(1))
  invisible(ok)
}
