# Export aplikace do statického webu (shinylive: R běží v prohlížeči, bez serveru).
# Spuštění z adresáře code/:  Rscript scripts/04_shinylive.R
# Výstup: code/site/ (není v gitu) - obsah se nahrává na GitHub Pages, viz README.
# Předpoklad: data/app/*.rds (scripts/03_app_data.R) a balíček shinylive (systémová knihovna libarchive).
# Balíčky, které aplikace načítá, musí být nainstalované i lokálně - shinylive podle nich vybírá verze pro prohlížeč.
source("R/sources.R")

stage <- file.path(tempdir(), "prijimacky_app")
unlink(stage, recursive = TRUE)
dir.create(file.path(stage, "R"), recursive = TRUE)
dir.create(file.path(stage, "data"))

# aplikace je soběstačná: app.R + potřebné R/*.R + data vedle sebe
invisible(file.copy("app/app.R", stage))
invisible(file.copy(file.path("R", c("sources.R", "harmonize.R", "plot.R", "geo.R")), file.path(stage, "R")))
rds <- list.files(data_dir("app"), pattern = "\\.rds$", full.names = TRUE)
stopifnot("chybí data/app/*.rds - spusťte scripts/03_app_data.R" = length(rds) > 0)
invisible(file.copy(rds, file.path(stage, "data")))

unlink("site", recursive = TRUE)
shinylive::export(stage, "site", template_params = list(title = "Přijímačky na střední školy"))
invisible(file.create(file.path("site", ".nojekyll")))  # GitHub Pages nemá soubory prohánět Jekyllem

vel <- sum(file.size(list.files("site", recursive = TRUE, full.names = TRUE))) / 1e6
message(sprintf("Hotovo: site/ (%.0f MB). Lokální náhled: Rscript -e 'httpuv::runStaticServer(\"site\")'", vel))
