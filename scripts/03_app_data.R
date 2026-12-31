#!/usr/bin/env Rscript
# Připraví předpočítané tabulky pro Shiny aplikaci do data/app. Spouštět z code/ po 02_build.R.
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f)
out <- data_dir("app"); dir.create(out, showWarnings = FALSE, recursive = TRUE)
ad <- build_app_data()
for (n in names(ad)) { saveRDS(ad[[n]], file.path(out, paste0(n, ".rds"))); if (is.data.frame(ad[[n]])) cat(sprintf("  %-10s %8d radku\n", n, nrow(ad[[n]]))) }
cat("stav modelu sance:\n"); print(table(ad$sance$stav))
