# Sjednocení názvů sloupců a číselníky.

#' Název sloupce CERMAT -> snake_case bez diakritiky.
#' "ČJ+MA - % SKÓR - PRŮMĚR (PŘIJATI)" -> "cjma_body_prumer_prijati"
clean_names_cermat <- function(x) {
  x <- gsub("^IS_SO$", "ID_SO", x)                         # překlep v souborech kapacity/prihlasky 2024-2025
  x <- sub("INDEX POPTÁVKY.*", "index_poptavky", x)
  x <- gsub("ČJ\\+MA", "cjma", x)
  x <- gsub("% SKÓR", "body", x)                        # % skór se při čtení převádí na body (viz read_skolobory)
  x <- sub("^(PŘIHLÁŠKY|PŘIJATÍ) - PRIORITA ([1-5])$", "\\1_p\\2", x)
  x <- sub("^NEPŘIJATI - PŘIJAT NA VYŠŠÍ PRIORITU$", "nepr_vyssi_priorita", x)
  x <- sub("^NEPŘIJATI - NEDOSTATEČNÁ KAPACITA$", "nepr_kapacita", x)
  x <- sub("^NEPŘIJATI - NESPLNĚNÍ PODMÍNEK$", "nepr_podminky", x)
  x <- sub("^NEPŘIJATI - VZDAL SE PŘIJETÍ$", "nepr_vzdal_se", x)
  x <- sub("^SKUPINA OBORŮ \\(16\\)$", "skupina_oboru", x)
  x <- sub("^PŘIHLÁŠKY CELKEM$", "prihlasky", x)
  x <- sub("^KONALI$", "konali", x)
  x <- chartr("ÁÄČĎÉĚÍŇÓÖŘŠŤÚŮÜÝŽáäčďéěíňóöřšťúůüýž", "AACDEEINOORSTUUUYZaacdeeinoorstuuuyz", x)   # bez diakritiky; základní R, aby aplikace nepotřebovala stringi
  x <- tolower(x)
  x <- gsub("[^a-z0-9]+", "_", x)
  gsub("^_|_$", "", x)
}

KRAJE <- c(CZ010 = "Hlavní město Praha", CZ020 = "Středočeský", CZ031 = "Jihočeský", CZ032 = "Plzeňský",
           CZ041 = "Karlovarský", CZ042 = "Ústecký", CZ051 = "Liberecký", CZ052 = "Královéhradecký",
           CZ053 = "Pardubický", CZ063 = "Kraj Vysočina", CZ064 = "Jihomoravský", CZ071 = "Olomoucký",
           CZ072 = "Zlínský", CZ080 = "Moravskoslezský")

# Zřizovatel (kód ve všech souborech stejný)
ZRIZOVATEL <- c(`1` = "stát - MŠMT", `2` = "obec", `3` = "stát - jiný", `5` = "soukromník", `6` = "církev", `7` = "kraj")

# Skupiny oborů (16 + nové od 2024); stejné kódy v letech 2017-2023 i 2024+
SKUPINY_OBORU <- c(
  GY8 = "Gymnázium 8leté", GY6 = "Gymnázium 6leté", GY4 = "Gymnázium 4leté", LYC = "Lyceum",
  ST1 = "SOŠ technické 1", ST2 = "SOŠ technické 2", SEK = "SOŠ ekonomické", SHP = "SOŠ hotelové a podnikatelské",
  SHU = "SOŠ pedagogické a humanitní", SUM = "SOŠ umělecké", SZD = "SOŠ zdravotnické", SZE = "SOŠ zemědělské",
  UTE = "SOU technické (s maturitou)", UOS = "SOU ostatní (s maturitou)", NTE = "Nástavby technické", NOS = "Nástavby ostatní",
  KON = "Konzervatoře", UVL = "SOU s výučním listem", UBV = "SOU bez výučního listu")

#' Typ jednotného testu podle ročníku ZŠ, ze kterého se uchazeč hlásí (5 -> "8", 7 -> "6", 9 -> "4").
test_z_rocniku <- function(rocnik) unname(c(`5` = "8", `7` = "6", `9` = "4")[as.character(rocnik)])

#' Typ testu odvozený z KKOV (data uchazečů 2024-2025 nemají ročník).
test_z_kkov <- function(kkov) ifelse(grepl("/81$", kkov), "8", ifelse(grepl("/61$", kkov), "6", "4"))

#' Je obor "technický" (zájmová skupina: průmyslovky, technická lycea, IT)?
#' Skupiny ST1/ST2 a z lyceí jen technické (78-42-M/01); ostatní lycea zvlášť.
je_technicky <- function(skupina_oboru, kkov) skupina_oboru %in% c("ST1", "ST2") | kkov %in% "78-42-M/01"
