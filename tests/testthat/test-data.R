# Spouštět z adresáře code/:  Rscript -e 'testthat::test_dir("tests/testthat")'
root <- normalizePath(file.path("..", ".."))
options(prijimacky.code_dir = root)
for (f in list.files(file.path(root, "R"), pattern = "\\.R$", full.names = TRUE)) source(f)
skip_if_not(file.exists(data_dir("processed", "skolobory.rds")), "chybí zpracovaná data")
so <- load_data("skolobory"); u <- load_data("uchazeci")

test_that("názvy sloupců se čistí podle očekávání", {
  expect_equal(clean_names_cermat(c("ČJ+MA - % SKÓR - PRŮMĚR (PŘIJATI)", "PŘIHLÁŠKY - PRIORITA 1", "IS_SO", "SKUPINA OBORŮ (16)", "INDEX POPTÁVKY (PŘIHLÁŠKY / KAPACITA)")),
               c("cjma_body_prumer_prijati", "prihlasky_p1", "id_so", "skupina_oboru", "index_poptavky"))
})
test_that("katalog zdrojů má 31 souborů a všechny jsou stažené", {
  s <- cermat_sources(); expect_equal(nrow(s), 31); expect_true(all(file.exists(data_dir("raw", s$cesta))))
})
test_that("kontrolní součty Praha GY8/GY4 sedí", {
  ks <- check_kontrolni_soucty(so); expect_equal(nrow(ks), 6); expect_true(all(ks$ok))
})
test_that("základní validace procházejí", { expect_true(all(check_zaklad(so, u)$ok)) })
test_that("uchazeči 2024-2025 přesně odpovídají agregované tabulce", {
  ch <- check_uchazeci_vs_skolobory(u, so); ch <- ch[ch$rok < 2026, ]
  expect_equal(ch$prihlasky_uchazeci, ch$prihlasky_skolobory); expect_true(all(ch$shoda_prijatych > 0.999))
})
test_that("percentil odpovídá definici CERMAT", {
  a <- u %>% filter(kolo == 1, rok == 2025, prijat, !is.na(percentil_cjma)) %>% group_by(redizo, kkov) %>% summarise(p = min(percentil_cjma), .groups = "drop")
  b <- so %>% filter(kolo == 1, rok == 2025, typ_skoly == "GY8") %>% group_by(redizo, kkov) %>% filter(n() == 1) %>% ungroup() %>% select(redizo, kkov, cjma_percentil_min_prijati)
  j <- inner_join(a, b, by = c("redizo", "kkov")); expect_gt(nrow(j), 200)
  expect_lt(median(abs(j$p - j$cjma_percentil_min_prijati), na.rm = TRUE), 0.05)
})
test_that("demografie pokrývá rok 2027 pro všechny kraje", {
  d <- load_data("demografie") %>% filter(rok == 2027, rocnik %in% c(5, 9))
  expect_equal(nrow(d), 28); expect_false(anyNA(d$zaci)); expect_true(all(d$zdroj == "projekce"))
})
test_that("kritéria pokrývají všechny obory v rozsahu a váha JPZ je v mezích", {
  k <- load_data("kriteria"); r <- kriteria_rozsah(so, rok = 2026)
  expect_setequal(k$id_sof, r$id_sof); expect_false(any(duplicated(k$id_sof)))
  expect_true(all(k$jpz_vaha_pct >= 40 & k$jpz_vaha_pct <= 100, na.rm = TRUE))
})
test_that("body jsou ve škále testu", { expect_lte(max(u$cjma, na.rm = TRUE), 100); expect_lte(max(so$cjma_body_max, na.rm = TRUE), 100) })
test_that("data pro aplikaci mají unikátní klíče a rozumné odhady šance", {
  skip_if_not(file.exists(data_dir("app", "obory.rds")))
  o <- readRDS(data_dir("app", "obory.rds")); s <- readRDS(data_dir("app", "sance.rds")); g <- readRDS(data_dir("app", "geo.rds"))
  expect_false(any(duplicated(o[c("rok", "klic")]))); expect_false(any(duplicated(s$klic)))
  expect_true(all(s$b[s$stav == "ok"] > 0)); expect_equal(length(unique(g$kraj)), 14)
  expect_equal(kraj_v_bode(g, 14.42, 50.08), "CZ010"); expect_equal(kraj_v_bode(g, 16.6, 49.2), "CZ064")
})
