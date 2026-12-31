#!/usr/bin/env Rscript
# Stáhne všechna zdrojová data (CERMAT + demografie) do data/raw. Idempotentní.
# Spouštět z adresáře code/:  Rscript scripts/01_download.R
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f)
ok <- download_all(cermat_sources())
if (exists("download_demografie")) download_demografie()
tryCatch(download_one(GEO_URL, GEO_CESTA), error = function(e) message("CHYBA geo: ", conditionMessage(e)))
# Kritéria škol (DiPSy): potřebují už postavenou tabulku skolobory, proto až při druhém spuštění po 02_build.R
if (file.exists(data_dir("processed", "skolobory.rds"))) download_kriteria(kriteria_rozsah(load_data("skolobory")))
m <- read_manifest()
cat(sprintf("Manifest: %d souboru, %.1f MB; neuspesnych stazeni: %d\n", nrow(m), sum(m$velikost) / 1e6, sum(!ok)))
