#!/usr/bin/env Rscript
# Ze stažených souborů (data/raw) postaví sjednocené tabulky do data/processed a vypíše kontroly.
# Spouštět z adresáře code/:  Rscript scripts/02_build.R
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f)
options(width = 200)
out <- data_dir("processed"); dir.create(out, showWarnings = FALSE, recursive = TRUE)
save <- function(x, name) { saveRDS(x, file.path(out, paste0(name, ".rds"))); cat(sprintf("  %-18s %8d radku, %3d sloupcu\n", name, nrow(x), ncol(x))) }

cat("Nacitam CERMAT...\n")
skolobory <- bind_rows(lapply(ROKY_PZ, function(y) bind_rows(lapply(KOLA, function(k) read_skolobory(y, k))))) %>%
  mutate(technicky = je_technicky(skupina_oboru, kkov),
         skola = paste0(nazev_skoly, " (", ulice, ", ", obec, ")"))
legacy <- bind_rows(lapply(ROKY_LEGACY, read_legacy))
obory <- build_obory(skolobory)
uchazeci <- bind_rows(lapply(ROKY_PZ, function(y) bind_rows(lapply(KOLA, function(k) read_uchazeci(y, k))))) %>% enrich_uchazeci(obory)
cat("Nacitam demografii...\n")
msmt <- read_msmt_rocniky(); czso <- read_czso_vek()

cat("Ukladam do ", out, "\n")
save(skolobory, "skolobory"); save(uchazeci, "uchazeci"); save(obory, "obory"); save(legacy, "legacy")
save(build_skoly(skolobory, legacy), "skoly"); save(build_rada_poptavky(skolobory, legacy), "rada_poptavky")
save(build_demografie(msmt, czso), "demografie"); save(msmt, "msmt_rocniky"); save(czso, "obyvatelstvo_vek")

# Kritéria škol: ručně udržované soubory code/data_manual/kriteria_{rok}.csv
kf <- list.files("data_manual", pattern = "^kriteria_[0-9]{4}\\.csv$", full.names = TRUE)
if (length(kf)) save(read_kriteria(kf), "kriteria")

cat("\nKontrolni soucty (Praha, 1. kolo) proti zadani:\n"); ks <- check_kontrolni_soucty(skolobory); print(as.data.frame(ks))
cat("\nUchazeci vs. skolobory:\n"); print(as.data.frame(check_uchazeci_vs_skolobory(uchazeci, skolobory)))
cat("\nZakladni validace:\n"); zk <- check_zaklad(skolobory, uchazeci); print(zk, right = FALSE)
if (!all(ks$ok, na.rm = TRUE) || anyNA(ks$ok) || !all(zk$ok)) cat("\nPOZOR: nektere kontroly neprosly, viz vyse.\n") else cat("\nVsechny kontroly OK.\n")
