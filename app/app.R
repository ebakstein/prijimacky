# Prohlížeč přijímaček na střední školy.
# Spuštění z adresáře code/:  Rscript -e 'shiny::runApp("app", launch.browser = TRUE)'
# Data: data/app/*.rds (připraví scripts/03_app_data.R).
suppressPackageStartupMessages({ library(shiny); library(bslib); library(dplyr); library(ggplot2); library(DT) })

koren <- normalizePath(file.path(getwd(), ".."))
if (!file.exists(file.path(koren, "R", "sources.R"))) koren <- getwd()
options(prijimacky.code_dir = koren)
for (f in file.path(koren, "R", c("sources.R", "harmonize.R", "plot.R", "geo.R"))) source(f, local = TRUE)
# data: přibalená v adresáři aplikace (export pro shinylive), jinak z data/app projektu
A <- function(n) { f <- file.path("data", paste0(n, ".rds")); readRDS(if (file.exists(f)) f else data_dir("app", paste0(n, ".rds"))) }
obory <- A("obory"); zamereni <- A("zamereni"); kriteria <- A("kriteria"); rozdeleni <- A("rozdeleni"); sance <- A("sance")
prevod <- A("prevod"); rada <- A("rada"); demografie <- A("demografie"); geo <- A("geo"); meta <- A("meta")
theme_set(theme_pz(15))

ROKY <- meta$roky; ROK <- max(ROKY)
cz <- function(x, d = 0) ifelse(is.na(x), "–", format(round(x, d), big.mark = " ", decimal.mark = ",", nsmall = d, trim = TRUE))
TYPY <- c("Osmiletá gymnázia" = "GY8", "Šestiletá gymnázia" = "GY6", "Čtyřletá gymnázia" = "GY4", "Technické obory (SOŠ technické + technická lycea)" = "TECH",
          "Lycea" = "LYC", "SOŠ technické 1" = "ST1", "SOŠ technické 2" = "ST2", "SOŠ ekonomické" = "SEK", "SOŠ hotelové a podnikatelské" = "SHP",
          "SOŠ pedagogické a humanitní" = "SHU", "SOŠ umělecké" = "SUM", "SOŠ zdravotnické" = "SZD", "SOŠ zemědělské" = "SZE",
          "SOU s maturitou – technické" = "UTE", "SOU s maturitou – ostatní" = "UOS", "Nástavby technické" = "NTE", "Nástavby ostatní" = "NOS")
TYPY <- TYPY[TYPY %in% c("TECH", unique(obory$skupina_oboru))]
KRAJE_CH <- setNames(names(KRAJE), KRAJE)
skoly_ch <- obory %>% arrange(desc(rok)) %>% distinct(skid, .keep_all = TRUE) %>% arrange(skola) %>% { setNames(.$skid, .$skola) }
KRIT_FILTRY <- c("Nezohledňuje vysvědčení" = "bez_prospechu", "Bez školní zkoušky" = "bez_zkousky", "Bez cizího jazyka (test, certifikáty)" = "bez_jazyka",
                 "Jen jednotná zkouška" = "jen_jpz", "Boduje olympiády a soutěže" = "souteze", "Nebonifikuje soutěže" = "bez_soutezi")
VYSL <- c(prijat = "přijat", vyssi_priorita = "přijat jinde na vyšší prioritu", kapacita = "nepřijat – kapacita", podminky = "nepřijat – nesplnil podmínky")
PAL_VYSL <- c(prijat = "#257de0", vyssi_priorita = "#9dc8f7", kapacita = "#f47230", podminky = "#c2c2c2")
DT_CZ <- list(search = "Hledat:", lengthMenu = "Zobrazit _MENU_ řádků", info = "_START_–_END_ z _TOTAL_", infoEmpty = "nic", zeroRecords = "Nic nenalezeno", infoFiltered = "(z _MAX_)", paginate = list(previous = "‹", `next` = "›"))
hvezda <- function(klic, je) sprintf('<a href="#" class="hvezda%s" data-klic="%s" title="Přidat mezi moje školy / odebrat" onmousedown="event.stopPropagation()" onmouseup="event.stopPropagation()" onclick="return hvezdaKlik(event, this)">%s</a>',
                                     ifelse(je, " je", ""), klic, ifelse(je, "★", "☆"))
# víceřádkový zápis je nutný: DT::formatStyle do rowCallback vkládá vlastní řádky před poslední "}"
DT_MOJE <- JS("function(row, data, displayNum, displayIndex, dataIndex) {", "if (String(data[0]).indexOf('★') >= 0) $(row).addClass('moje');", "}")
JS_OBLIBENE <- "
function hvezdaKlik(e, el) { e.stopPropagation(); e.preventDefault();
  var je = el.classList.toggle('je'); el.textContent = je ? '★' : '☆';
  var tr = el.closest('tr'); if (tr) tr.classList.toggle('moje', je);
  Shiny.setInputValue('obl_toggle', {klic: el.dataset.klic, n: Math.random()}, {priority: 'event'}); return false; }
$(document).on('shiny:connected', function() {
  Shiny.addCustomMessageHandler('obl_uloz', function(v) { try { localStorage.setItem('moje_skoly', JSON.stringify(v)); } catch (e) {} });
  var v = '[]'; try { v = localStorage.getItem('moje_skoly') || '[]'; } catch (e) {}
  Shiny.setInputValue('obl_init', v);
});"
graf_bodu <- function(d, jednotka, moje = character(0)) {
  d <- d %>% mutate(lab = paste0(ifelse(klic %in% moje, "★ ", ""), lab)); lv <- levels(reorder(d$lab, d$ord)); je <- startsWith(lv, "★")
  zkrat <- function(x) ifelse(nchar(x) > 46, paste0(substr(x, 1, 45), "…"), x)
  ggplot(d, aes(y = reorder(lab, ord), colour = factor(rok))) + scale_y_discrete(labels = zkrat) +
    geom_linerange(aes(xmin = x_min, xmax = x_prum), position = position_dodge(width = 0.7), linewidth = 0.5, alpha = 0.6, na.rm = TRUE) +
    geom_point(aes(x = x_prum), position = position_dodge(width = 0.7), size = 2.6, na.rm = TRUE) +
    geom_point(aes(x = x_min), position = position_dodge(width = 0.7), size = 2, shape = 1, na.rm = TRUE) +
    scale_colour_manual(values = setNames(c("#84b9f3", "#338ced", "#0e3d7e")[seq_along(ROKY)], ROKY)) +
    scale_x_continuous(limits = c(0, 100), breaks = seq(0, 100, 10), position = "top") +
    labs(x = if (jednotka == "body") "body ČJ + MA" else "percentil", y = NULL, colour = "Rok") +
    suppressWarnings(theme(axis.text.y = element_text(face = ifelse(je, "bold", "plain"), colour = ifelse(je, "#b45309", INK2))))
}
popis_skoly <- function(d) paste0(d$nazev_skoly, " · ", sub(".*\\((.*)\\)$", "\\1", d$skola), ifelse(d$skupina_oboru %in% c("GY8", "GY4", "GY6"), "", paste0(" – ", d$obor_nazev)))
ano <- function(x) ifelse(is.na(x), "?", ifelse(x, "ano", "ne"))

filtr_typ <- function(d, typy) { if (!length(typy)) return(d[0, ])
  d %>% filter(skupina_oboru %in% typy | ("TECH" %in% typy & technicky)) }
filtr_kraj <- function(d, kraje) if (length(kraje)) d %>% filter(kraj %in% kraje) else d
# Náhrada tidyr::pivot_* (tidyr s sebou do shinylive táhne stringi, ~15 MB ke stažení navíc).
# na_dlouho: sloupce kromě `rok` do dvojic name/value; na_siroko: z hodnot `rok` udělá sloupce.
na_dlouho <- function(d) do.call(rbind, lapply(setdiff(names(d), "rok"), function(k) data.frame(rok = d$rok, name = k, value = d[[k]])))
na_siroko <- function(d, hodnota) {
  d <- as.data.frame(d); ids <- setdiff(names(d), c("rok", hodnota)); k <- do.call(paste, c(d[ids], sep = "\r"))
  out <- d[!duplicated(k), ids, drop = FALSE]
  for (r in unique(d$rok)) out[[as.character(r)]] <- d[[hodnota]][d$rok == r][match(k[!duplicated(k)], k[d$rok == r])]
  rownames(out) <- NULL; out }
na_percentil <- function(body, rok, test) { p <- prevod[prevod$rok == rok & prevod$test == test, ]
  if (!nrow(p)) return(NA_real_); stats::approx(p$body, p$percentil, xout = body, rule = 2)$y }
na_body <- function(pct, rok, test) { p <- prevod[prevod$rok == rok & prevod$test == test, ]; p <- p[!duplicated(p$percentil), ]
  if (nrow(p) < 2) return(NA_real_); stats::approx(p$percentil, p$body, xout = pct, rule = 2)$y }

ui <- page_navbar(
  title = "Přijímačky na střední školy", id = "nav", theme = bs_theme(version = 5, bootswatch = "flatly"), fillable = FALSE,
  header = tagList(tags$head(tags$script(HTML(JS_OBLIBENE)), tags$style(HTML("
    a.hvezda { text-decoration: none; font-size: 1.35em; color: #9aa5b1; padding: 0 4px; } a.hvezda.je, a.hvezda:hover { color: #f59e0b; }
    table.dataTable tbody tr.moje > td { background-color: #fff4dc !important; box-shadow: none !important; }
    table.dataTable thead th { cursor: pointer; }
    table.dataTable thead > tr > th.sorting:before, table.dataTable thead > tr > th.sorting:after { opacity: .45 !important; }
    table.dataTable thead > tr > th.sorting_asc:before, table.dataTable thead > tr > th.sorting_desc:after { opacity: 1 !important; color: #257de0; }
    .selectize-control.plugin-remove_button .item .remove { font-size: 1.15em; font-weight: bold; padding: 0 7px; }"))),
    # knihovna DataTables se načte hned se stránkou; jinak ji první tabulka (hlavně ve shinylive) nemusí stihnout
    div(style = "display: none;", datatable(data.frame(x = 1), style = "bootstrap5"))),
  sidebar = sidebar(width = 310, title = "Výběr", open = list(desktop = "open", mobile = "always-above"),
    div(strong("Kraj"), span(class = "text-muted small", " – klikněte do mapy nebo vyberte; nic = celá ČR")),
    plotOutput("mapa", height = 150, click = "mapa_click"),
    selectizeInput("kraje", NULL, choices = KRAJE_CH, selected = "CZ010", multiple = TRUE, options = list(placeholder = "celá ČR", plugins = list("remove_button"))),
    actionLink("cela_cr", "Celá ČR"),
    selectizeInput("typy", "Typ školy / oboru", choices = TYPY, selected = "GY4", multiple = TRUE, options = list(plugins = list("remove_button"), placeholder = "vyberte typ")),
    p(class = "text-muted small mt-n2", "Položku zrušíte křížkem u jejího názvu."),
    checkboxGroupInput("zriz", "Zřizovatel", choices = c("veřejné/státní", "soukromé", "církevní"), selected = c("veřejné/státní", "soukromé", "církevní")),
    p(class = "text-muted small", "Výběr platí pro záložky Přehled škol, Moje šance a Demografie. Hvězdičkou ☆ si školu uložíte mezi Moje školy.")),

  nav_panel("Přehled škol", value = "prehled",
    layout_columns(col_widths = c(3, 3, 3, 3),
      selectInput("rok", "Rok přijímaček", choices = rev(ROKY), selected = ROK),
      radioButtons("metrika", "Řadit podle", choices = c("průměru přijatých" = "prumer", "minima přijatých" = "min"), inline = TRUE),
      radioButtons("jednotka", "Zobrazit", choices = c("body (0–100)" = "body", "percentil" = "percentil"), inline = TRUE),
      sliderInput("topn", "Počet škol v grafu", min = 10, max = 80, value = 30, step = 5)),
    checkboxGroupInput("krit", "Kritéria školy (jen školy, u kterých kritéria známe)", choices = KRIT_FILTRY, inline = TRUE),
    uiOutput("prehled_info"),
    card(card_header("Kdo se dostal: průměr (plný bod) a minimum (prázdný bod) výsledku ČJ + MA mezi přijatými"), div(style = "overflow-x: auto", div(style = "min-width: 760px", uiOutput("prehled_graf_ui"))),
         p(class = "text-muted small d-sm-none mb-0", "Graf je širší než displej – posouvejte do strany.")),
    card(card_header("Tabulka – kliknutím na záhlaví sloupce seřadíte (druhé kliknutí obrátí pořadí), kliknutím na řádek otevřete detail školy"), div(DTOutput("prehled_tab")))),

  nav_panel("Detail školy", value = "detail",
    layout_columns(col_widths = c(6, 4, 2),
      selectizeInput("skola", "Škola", choices = NULL, width = "100%"),
      selectInput("obor", "Obor", choices = NULL, width = "100%"),
      radioButtons("d_jednotka", "Jednotka", choices = c("body" = "body", "percentil" = "percentil"))),
    uiOutput("detail_boxy"),
    layout_columns(col_widths = c(6, 6),
      card(card_header("Výsledek přijatých po letech (ČJ + MA)"), plotOutput("d_body", height = 280)),
      card(card_header("Zájem a kapacita po letech (1. kolo)"), plotOutput("d_zajem", height = 280))),
    layout_columns(col_widths = c(6, 6),
      card(card_header(div("Uchazeči podle bodů a výsledku ", div(style = "display:inline-block; width:110px; margin-left:8px", selectInput("d_rok", NULL, choices = rev(ROKY), selected = ROK)))),
           plotOutput("d_rozd", height = 300),
           p(class = "text-muted small", "Svislá čára = vaše body ze záložky Moje šance. „Přijat jinde na vyšší prioritu“ není neúspěch.")),
      card(card_header("Šance na přijetí podle percentilu (všechny roky dohromady)"), plotOutput("d_sance", height = 300),
           p(class = "text-muted small", "Body = skutečný podíl přijatých mezi přihláškami, o kterých se rozhodovalo; křivka = vyhlazený odhad použitý v záložce Moje šance."))),
    card(card_header("Dlouhá řada zájmu o školu 2017–2026 (skupina oborů)"), plotOutput("d_rada", height = 240),
         p(class = "text-muted small", "Do roku 2023 = přihlášení k testu (max. 2 přihlášky na uchazeče); od roku 2024 = přihlášky v novém systému (až 3 + 2). Počty před zlomem a po něm nejsou přímo srovnatelné.")),
    card(card_header("Kritéria přijímacího řízení a další nároky nebo bonusy"), uiOutput("d_kriteria")),
    card(card_header("Zaměření (školní vzdělávací programy)"), div(DTOutput("d_zamereni")))),

  nav_panel("Moje šance", value = "sance",
    layout_columns(col_widths = c(2, 2, 3, 5),
      numericInput("b_cj", "Body z češtiny (0–50)", value = 35, min = 0, max = 50, step = 1),
      numericInput("b_ma", "Body z matematiky (0–50)", value = 35, min = 0, max = 50, step = 1),
      selectInput("b_rok", "Obtížnost testu jako v roce", choices = rev(ROKY), selected = ROK),
      uiOutput("sance_prevod")),
    layout_columns(col_widths = c(4, 4, 4),
      checkboxInput("m_vyzn", "Mám vyznamenání (průměr zhruba do 1,5)", value = TRUE),
      selectInput("m_sout", "Olympiády a soutěže", choices = c("žádné umístění" = "0", "umístění v okresním/obvodním kole" = "0.5", "víc umístění nebo krajské kolo" = "1")),
      checkboxInput("m_aj", "Jsem dobrý v angličtině (nebo jiném cizím jazyce)", value = FALSE)),
    div(class = "alert alert-warning small",
        strong("Jak to číst: "), "šance je odhad z let ", paste(range(ROKY), collapse = "–"), ": jak dopadly přihlášky uchazečů s podobným percentilem na danou školu ",
        "(bez těch, které vzala škola s vyšší prioritou). ",
        "Sloupec „Šance jen z testu“ nezná vysvědčení, školní zkoušky ani soutěže. Sloupec „Šance s bonusy“ ji u škol se známými kritérii posouvá: ",
        "body školy za soutěže se přepočtou na body testu a přičtou (poloviční při okresním kole, plné při krajském); bez vyznamenání se odečte polovina bodů, ",
        "které škola dává za vysvědčení (předpoklad: většina soupeřů vyznamenání má, takže samo o sobě výhodu nedává). Angličtina se nepřepočítává, jen se vypíše, kde se hodí. ",
        "Je to hrubý odhad, ne výpočet podle pravidel školy; zájem o školy se navíc meziročně mění, takže ani vysoké číslo není jistota."),
    card(card_header("Školy podle šance na přijetí – kliknutím na záhlaví sloupce seřadíte (druhé kliknutí obrátí pořadí), kliknutím na řádek otevřete detail"), div(DTOutput("sance_tab")))),

  nav_panel("Moje školy", value = "moje",
    p("Školy, které jste si označili hvězdičkou (v tabulkách nebo tlačítkem v detailu školy). Seznam se ukládá v tomto prohlížeči, takže ho tu najdete i příště; ",
      "na jiném zařízení nebo po vymazání dat prohlížeče se neobjeví."),
    uiOutput("moje_prazdne"),
    conditionalPanel("output.moje_n > 0",
      radioButtons("mo_jednotka", NULL, choices = c("body (0–100)" = "body", "percentil" = "percentil"), inline = TRUE),
      card(card_header("Průměr (plný bod) a minimum (prázdný bod) výsledku ČJ + MA mezi přijatými"),
           div(style = "overflow-x: auto", div(style = "min-width: 760px", uiOutput("moje_graf_ui")))),
      card(card_header("Srovnání – šance podle bodů a voleb ze záložky Moje šance; kliknutím na řádek otevřete detail, hvězdičkou školu odeberete"), div(DTOutput("moje_tab"))),
      actionLink("moje_smazat", "Vyprázdnit seznam"))),

  nav_panel("Demografie", value = "demografie",
    p("Kolik dětí je v ročníku, ze kterého se jde na přijímačky: 5. třída → osmiletá gymnázia, 7. třída → šestiletá, 9. třída → čtyřleté obory. ",
      "Zdroj: MŠMT, žáci základních škol k 30. 9.; roky po posledním školním roce jsou projekce posunem nižších ročníků."),
    card(card_header(textOutput("dem_titul")), plotOutput("dem_graf", height = 360)),
    card(card_header("Počty žáků a meziroční změna"), div(DTOutput("dem_tab"))),
    p(class = "text-muted small", "Počty jsou podle kraje základní školy. Žáci nižších ročníků víceletých gymnázií v nich nejsou; do pražských škol se hlásí i děti ze Středočeského kraje.")),

  nav_panel("O datech", value = "odatech",
    div(style = "max-width: 820px",
      h4("Odkud data jsou"),
      tags$ul(
        tags$li(strong("CERMAT"), " – agregovaná data škol a oborů a anonymizovaná data uchazečů z přijímacího řízení ", paste(range(ROKY), collapse = "–"), " (1. kolo), starší výsledky jednotné zkoušky 2017–2023."),
        tags$li(strong("DiPSy"), " – dokumenty s kritérii, které školy nahrály do přihlašovacího systému. Tabulka kritérií je přepis těchto dokumentů jazykovým modelem, ",
                "zatím pro Prahu (gymnázia a technické obory) a rok 2026, a není plošně ručně ověřena. Vždy si kritéria ověřte na webu školy."),
        tags$li(strong("MŠMT a ČSÚ"), " – počty žáků podle ročníků a krajů."),
        tags$li(strong("Eurostat GISCO"), " – hranice krajů (NUTS 3, 2021); © EuroGeographics pro administrativní hranice.")),
      h4("Co znamenají čísla"),
      tags$ul(
        tags$li(strong("Body"), " – součet bodů z testu z češtiny a matematiky (každý 0–50, dohromady 0–100). Obtížnost testů se mezi roky liší, proto je vedle bodů i percentil."),
        tags$li(strong("Percentil"), " – kolik procent uchazečů se stejným testem dopadlo hůř."),
        tags$li(strong("Minimum přijatých"), " – nejnižší výsledek testu mezi přijatými. ", strong("Není to hranice a nic nezaručuje: "),
                "uchazeč s nejnižším výsledkem testu se mohl dostat díky bodům za olympiády, vysvědčení nebo školní zkoušku, a naopak lidé s lepším testem se dostat nemuseli. ",
                "Minimum navíc stojí na jediném člověku, takže mezi roky skáče; spolehlivější je průměr přijatých a křivka šance v detailu školy."),
        tags$li(strong("1. priority na místo"), " – kolik uchazečů dalo školu na první místo, v přepočtu na jedno místo. Lepší míra zájmu než počet přihlášek, protože každý uchazeč podává až tři."),
        tags$li(strong("Zaměření"), " jsou v přehledu sloučena do oboru; rozpis je v detailu školy.")),
      h4("Na co si dát pozor"),
      tags$ul(
        tags$li("Loňský výsledek není předpověď. Zájem o jednotlivé školy se meziročně mění typicky o 15–25 % prvních priorit a mění se i počet dětí v ročníku (záložka Demografie)."),
        tags$li("Body nejsou mezi roky srovnatelné, protože testy jsou různě těžké (70 bodů bylo u osmiletých gymnázií v roce 2024 na 72. percentilu, v roce 2025 na 87.). Pro srovnání let používejte percentil."),
        tags$li("Počet přihlášek není počet uchazečů: každý podává až tři přihlášky (pět s obory s talentovou zkouškou). „Přijat jinde na vyšší prioritu“ neznamená, že by ho škola nevzala."),
        tags$li("Odhad šance vychází jen z výsledku testu. U škol s vlastní zkouškou, body za vysvědčení nebo soutěže je méně přesný; posun „s bonusy“ je hrubý přepočet, ne pravidla školy."),
        tags$li("U malých oborů (desítky přihlášek) jsou všechna čísla nejistá; kde je dat málo, odhad šance chybí."),
        tags$li("Kritéria škol známe jen pro Prahu a rok 2026 a jde o strojový přepis dokumentů. Kritéria na rok 2027 školy zveřejňují do konce ledna 2027 a mohou se lišit."),
        tags$li("Kapacity jsou z roku ", ROK, "; počty míst pro další rok se mohou změnit."),
        tags$li("V datech uchazečů za rok 2026 jsou jako přijatí vedeni i ti, kdo se místa vzdali, takže se počty přijatých mírně liší od tabulek škol."),
        tags$li("Škola s pracovišti ve více krajích pod jedním identifikátorem (PORG) nemá rozdělení uchazečů ani odhad šance.")),
      h4("Licence"),
      tags$ul(
        tags$li(strong("Kód aplikace"), " – licence MIT."),
        tags$li(strong("Data připravená autorem"), " (přepis kritérií škol, odvozené tabulky, percentily a odhady šancí) – ",
                a(href = "https://creativecommons.org/licenses/by/4.0/deed.cs", target = "_blank", "CC BY 4.0"), ": můžete je dál používat a upravovat, když uvedete zdroj."),
        tags$li("Původní data patří uvedeným zdrojům (CERMAT, DiPSy, MŠMT, ČSÚ, Eurostat) a řídí se jejich podmínkami; při dalším použití je uveďte také."),
        tags$li("Vše je poskytováno bez záruky. Zdrojový kód a plné znění licencí: ", a(href = "https://github.com/ebakstein/prijimacky", target = "_blank", "github.com/ebakstein/prijimacky"), ".")),
      p(class = "text-muted", "Data připravena: ", format(meta$postaveno, "%d. %m. %Y"), "."))))

server <- function(input, output, session) {
  updateSelectizeInput(session, "skola", choices = skoly_ch, server = TRUE)

  # ---- moje školy (oblíbené; ukládá se v prohlížeči) ----
  obl <- reactiveVal(character(0)); nacteno <- reactiveVal(FALSE)
  obl_verze <- reactiveVal(0)          # zvyšuje se jen při změně mimo tabulky, aby kliknutí na hvězdičku tabulku nepřekreslilo
  prepni <- function(k) { v <- obl(); obl(if (k %in% v) setdiff(v, k) else c(v, k)) }
  observeEvent(input$obl_init, { v <- tryCatch(as.character(unlist(jsonlite::fromJSON(input$obl_init))), error = function(e) character(0))
    obl(intersect(v, obory$klic)); nacteno(TRUE); obl_verze(isolate(obl_verze()) + 1) })
  observeEvent(input$obl_toggle, prepni(input$obl_toggle$klic))
  observeEvent(input$obl_detail, { prepni(klic()); obl_verze(obl_verze() + 1) })
  observeEvent(input$moje_smazat, { obl(character(0)); obl_verze(obl_verze() + 1) })
  observe({ req(nacteno()); session$sendCustomMessage("obl_uloz", as.list(obl())) })
  obl_tab <- reactive({ obl_verze(); isolate(obl()) })
  # při přepnutí záložky tabulky převezmou hvězdičky naklikané jinde (jen pokud se seznam změnil)
  observeEvent(input$nav, if (!setequal(obl_tab(), obl())) obl_verze(obl_verze() + 1))

  # ---- mapa a výběr krajů ----
  output$mapa <- renderPlot({
    g <- geo %>% mutate(vybran = if (length(input$kraje)) kraj %in% input$kraje else TRUE)
    ggplot(g, aes(lon, lat, group = cast, fill = vybran)) + geom_polygon(data = g[g$kraj != "CZ010", ], colour = "white", linewidth = 0.4) +
      geom_polygon(data = g[g$kraj == "CZ010", ], colour = "white", linewidth = 0.4) +
      scale_fill_manual(values = c(`TRUE` = "#257de0", `FALSE` = "#d9e2ec"), guide = "none") + coord_quickmap() + theme_void()
  }, bg = "transparent")
  observeEvent(input$mapa_click, { k <- kraj_v_bode(geo, input$mapa_click$x, input$mapa_click$y); if (is.na(k)) return()
    s <- input$kraje; s <- if (k %in% s) setdiff(s, k) else c(s, k); updateSelectizeInput(session, "kraje", selected = if (length(s)) s else character(0)) })
  observeEvent(input$cela_cr, updateSelectizeInput(session, "kraje", selected = character(0)))
  uzemi <- reactive(if (!length(input$kraje)) "Česko" else if (length(input$kraje) <= 3) paste(KRAJE[input$kraje], collapse = ", ") else paste(length(input$kraje), "krajů"))

  vyber <- reactive({ obory %>% filtr_kraj(input$kraje) %>% filtr_typ(input$typy) %>% filter(zrizovatel_nazev %in% input$zriz) })

  # ---- přehled ----
  prehled <- reactive({
    d <- vyber(); k <- input$krit
    if (length(k)) { d <- d %>% filter(ma_kriteria)
      if ("bez_prospechu" %in% k) d <- d %>% filter(!ma_prospech)
      if ("bez_zkousky" %in% k) d <- d %>% filter(!ma_skolni_zkousku)
      if ("bez_jazyka" %in% k) d <- d %>% filter(!ma_jazykovy_test)
      if ("jen_jpz" %in% k) d <- d %>% filter(jen_jpz)
      if ("souteze" %in% k) d <- d %>% filter(ma_souteze)
      if ("bez_soutezi" %in% k) d <- d %>% filter(!ma_souteze) }
    d
  })
  sl <- reactive(list(prum = paste0(input$jednotka, "_prumer_prijati"), min = paste0(input$jednotka, "_min_prijati")))
  output$prehled_info <- renderUI({
    v <- vyber() %>% filter(rok == input$rok); d <- prehled() %>% filter(rok == input$rok)
    nez <- sum(!v$ma_kriteria)
    div(class = "small text-muted mb-2", sprintf("%s · %s oborů na %s školách, %s míst.", uzemi(), cz(nrow(d)), cz(n_distinct(d$redizo)), cz(sum(d$kapacita))),
        if (length(input$krit) && nez > 0) span(class = "text-danger", sprintf(" U %s oborů ve výběru kritéria neznáme, a proto ve filtru chybí.", cz(nez))))
  })
  graf_data <- reactive({
    d <- prehled(); s <- sl(); col <- if (input$metrika == "prumer") s$prum else s$min
    por <- d %>% filter(rok == input$rok, !is.na(.data[[col]])) %>% arrange(desc(.data[[col]])) %>% head(input$topn) %>%
      mutate(lab = popis_skoly(.)) %>% transmute(klic, ord = .data[[col]], lab)
    d %>% inner_join(por, by = "klic") %>% mutate(x_prum = .data[[s$prum]], x_min = .data[[s$min]])
  })
  output$prehled_graf_ui <- renderUI(plotOutput("prehled_graf", height = max(260, 110 + 24 * n_distinct(graf_data()$klic))))
  output$prehled_graf <- renderPlot({
    d <- graf_data(); validate(need(nrow(d) > 0, "Pro tento výběr nejsou žádná data."))
    graf_bodu(d, input$jednotka, obl())
  })
  prehled_tab_data <- reactive(prehled() %>% filter(rok == input$rok) %>%
    arrange(desc(.data[[if (input$metrika == "prumer") sl()$prum else sl()$min]])))
  output$prehled_tab <- renderDT({
    d <- prehled_tab_data() %>% transmute(` ` = hvezda(klic, klic %in% obl_tab()), Škola = skola, Obor = paste(kkov, obor_nazev), Zřizovatel = zrizovatel_nazev, Míst = kapacita, `1. priorit` = prihlasky_p1,
      `1. priorit na místo` = round(p1_na_misto, 2), `Min. body` = body_min_prijati, `Prům. body` = round(body_prumer_prijati, 1),
      `Min. percentil` = round(percentil_min_prijati), `Prům. percentil` = round(percentil_prumer_prijati),
      `Váha JPZ (%)` = round(vaha_jpz), Vysvědčení = ano(ma_prospech), `Školní zkouška` = ano(ma_skolni_zkousku), Soutěže = ano(ma_souteze))
    datatable(d, rownames = FALSE, escape = -1, selection = "single", options = list(pageLength = 25, scrollX = TRUE, language = DT_CZ, rowCallback = DT_MOJE, order = list()))
  })
  otevri <- function(klic) { p <- strsplit(klic, " ")[[1]]; cil$kkov <- p[3]
    updateSelectizeInput(session, "skola", choices = skoly_ch, selected = paste(p[1], p[2]), server = TRUE); nav_select("nav", "detail") }
  cil <- reactiveValues(kkov = NULL)
  observeEvent(input$prehled_tab_rows_selected, otevri(prehled_tab_data()$klic[input$prehled_tab_rows_selected]))

  # ---- detail ----
  observeEvent(input$skola, { req(input$skola)
    o <- obory %>% filter(skid == input$skola) %>% arrange(desc(rok)) %>% distinct(kkov, .keep_all = TRUE) %>% arrange(desc(kapacita))
    ch <- setNames(o$kkov, paste0(o$kkov, " ", o$obor_nazev, " (", o$typ_skoly, ")"))
    updateSelectInput(session, "obor", choices = ch, selected = if (!is.null(cil$kkov) && cil$kkov %in% o$kkov) cil$kkov else o$kkov[1]); cil$kkov <- NULL })
  klic <- reactive({ req(input$skola, input$obor); paste(input$skola, input$obor) })
  d_obor <- reactive(obory %>% filter(klic == klic()) %>% arrange(rok))
  output$detail_boxy <- renderUI({
    d <- d_obor(); req(nrow(d) > 0); x <- d[nrow(d), ]; s <- sance[sance$klic == klic(), ]
    h50 <- if (nrow(s) && s$stav == "ok") sprintf("%s. percentilu", cz(s$hranice50)) else "–"
    h50b <- if (nrow(s) && s$stav == "ok") sprintf("≈ %s b. v testu %s; odhad ze všech let", cz(na_body(s$hranice50, x$rok, x$test)), x$rok) else "odhad nelze spočítat"
    box <- function(t, v, s = NULL) div(class = "border rounded p-2 bg-light h-100", div(class = "small text-muted", t), div(class = "fs-4 fw-bold", v), if (!is.null(s)) div(class = "small text-muted", s))
    tagList(div(class = "d-flex flex-wrap align-items-center gap-3 mb-1", h5(class = "mb-0", x$skola),
        actionButton("obl_detail", if (klic() %in% obl()) "★ Odebrat z mých škol" else "☆ Přidat mezi moje školy", class = if (klic() %in% obl()) "btn-sm btn-warning" else "btn-sm btn-outline-warning")),
      p(class = "text-muted", paste0(x$kkov, " ", x$obor_nazev, " · ", x$zrizovatel_nazev, " · ", x$kraj_nazev, " · údaje za rok ", x$rok)),
      layout_columns(col_widths = c(2, 2, 2, 3, 3),
        box("Míst", cz(x$kapacita)), box("1. priorit na místo", cz(x$p1_na_misto, 2), paste(cz(x$prihlasky_p1), "prvních priorit")),
        box("Přijatí: průměr", paste(cz(x$body_prumer_prijati, 1), "b."), paste0(cz(x$percentil_prumer_prijati), ". percentil")),
        box("Přijatí: minimum", paste(cz(x$body_min_prijati), "b."), paste0(cz(x$percentil_min_prijati), ". percentil; není to hranice")),
        box("Šance 50 : 50 zhruba od", h50, h50b)))
  })
  output$d_body <- renderPlot({
    d <- d_obor(); j <- input$d_jednotka; validate(need(any(!is.na(d[[paste0(j, "_prumer_prijati")]])), "Výsledky testů nejsou k dispozici."))
    l <- d %>% transmute(rok, `průměr přijatých` = .data[[paste0(j, "_prumer_prijati")]], `minimum přijatých` = .data[[paste0(j, "_min_prijati")]]) %>% na_dlouho()
    ggplot(l, aes(rok, value, colour = name)) + geom_line(linewidth = 1, na.rm = TRUE) + geom_point(size = 3, na.rm = TRUE) +
      geom_text(aes(label = cz(value, if (j == "body") 1 else 0), vjust = ifelse(name == "průměr přijatých", -1, 1.9)), size = 4, colour = INK, na.rm = TRUE) +
      scale_colour_manual(values = c(`průměr přijatých` = "#257de0", `minimum přijatých` = "#f47230")) + scale_x_continuous(breaks = ROKY, limits = range(ROKY) + c(-0.3, 0.3)) +
      scale_y_continuous(limits = c(0, 105)) + labs(x = NULL, y = if (j == "body") "body ČJ + MA" else "percentil", colour = NULL)
  })
  output$d_zajem <- renderPlot({
    d <- d_obor(); l <- d %>% transmute(rok, `přihlášky celkem` = prihlasky, `1. priority` = prihlasky_p1, `přijatí` = prijati) %>% na_dlouho()
    ggplot(d, aes(rok)) + geom_col(aes(y = kapacita, fill = "kapacita"), width = 0.5) + geom_line(data = l, aes(y = value, colour = name), linewidth = 1) +
      geom_point(data = l, aes(y = value, colour = name), size = 3) + geom_text(data = l %>% filter(name != "přijatí"), aes(y = value, label = value), vjust = -1, size = 4, colour = INK) +
      scale_fill_manual(values = c(kapacita = "#d9e2ec")) + scale_colour_manual(values = c(`přihlášky celkem` = "#f47230", `1. priority` = "#257de0", `přijatí` = "#008a17")) +
      scale_x_continuous(breaks = ROKY, limits = range(ROKY) + c(-0.4, 0.4)) + expand_limits(y = 0) + scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
      labs(x = NULL, y = "počet", colour = NULL, fill = NULL)
  })
  output$d_rozd <- renderPlot({
    r <- rozdeleni %>% filter(klic == klic(), rok == input$d_rok); validate(need(nrow(r) > 0, "Pro tento rok nejsou data uchazečů."))
    r <- r %>% mutate(bin = pmin(floor(body / 4), 24) * 4 + 2, vysl = factor(vysl, names(VYSL))) %>% count(bin, vysl, wt = n)
    mb <- input$b_cj + input$b_ma
    ggplot(r, aes(bin, n, fill = vysl)) + geom_col(width = 3.6) + scale_fill_manual(values = PAL_VYSL, labels = VYSL, drop = FALSE) +
      { if (isTruthy(mb)) geom_vline(xintercept = mb, linetype = 2, colour = INK) } + scale_x_continuous(limits = c(0, 100), breaks = seq(0, 100, 10)) +
      guides(fill = guide_legend(nrow = 2)) + labs(x = "body ČJ + MA", y = "přihlášek", fill = NULL)
  })
  output$d_sance <- renderPlot({
    s <- sance[sance$klic == klic(), ]; x <- d_obor(); req(nrow(x) > 0)
    validate(need(nrow(s) == 1, "Pro tento obor odhad chybí (málo dat, nebo má škola pod jedním identifikátorem pracoviště ve více krajích a data uchazečů je neumí rozlišit)."))
    zpr <- c(malo_dat = "Příliš málo rozhodovaných přihlášek na odhad.", bez_previsu = "Ve sledovaných letech byli přijati všichni, o kterých se rozhodovalo (bez převisu).",
             nikdo = "Žádný přijatý ve sledovaných letech.", body_nerozhoduji = "Výsledek testu tu o přijetí zjevně nerozhoduje (např. talentová zkouška nebo volná místa).")
    validate(need(s$stav == "ok", unname(zpr[s$stav])))
    test <- x$test[1]
    e <- rozdeleni %>% filter(klic == klic(), vysl != "vyssi_priorita") %>% rowwise() %>% mutate(pct = na_percentil(body, rok, test)) %>% ungroup() %>%
      mutate(pasmo = pmin(floor(pct / 10) * 10, 90) + 5) %>% group_by(pasmo) %>% summarise(n_c = sum(n), podil = sum(n[vysl == "prijat"]) / sum(n), .groups = "drop") %>% filter(n_c >= 5)
    k <- data.frame(pct = seq(0, 100, 0.5)); k$p <- plogis(s$a + s$b * k$pct); mp <- na_percentil(input$b_cj + input$b_ma, as.integer(input$b_rok), test)
    ggplot(k, aes(pct, p)) + geom_line(colour = "#257de0", linewidth = 1.1) + geom_point(data = e, aes(pasmo, podil, size = n_c), colour = "#0e3d7e", alpha = 0.7) +
      { if (isTruthy(mp)) geom_vline(xintercept = mp, linetype = 2, colour = INK) } + scale_size_area(max_size = 7, guide = "none") +
      scale_y_continuous(labels = function(v) paste0(round(100 * v), " %"), limits = c(0, 1)) + scale_x_continuous(breaks = seq(0, 100, 10)) +
      labs(x = "percentil uchazeče (ČJ + MA)", y = "přijato")
  })
  output$d_rada <- renderPlot({
    x <- d_obor(); req(nrow(x) > 0); r <- rada %>% filter(paste(redizo, kraj) == input$skola, skupina_oboru == x$skupina_oboru[1], !is.na(prihlasky))
    validate(need(nrow(r) > 1, "Dlouhá řada není k dispozici."))
    ggplot(r, aes(rok, prihlasky, colour = rezim, group = rezim)) + geom_vline(xintercept = 2023.5, linetype = 2, colour = INK2) + geom_line(linewidth = 1) + geom_point(size = 3) +
      geom_text(aes(label = prihlasky), vjust = -1, size = 3.8, colour = INK) +
      scale_colour_manual(values = c(do2023 = "#6a4ce2", od2024 = "#f47230"), labels = c(do2023 = "přihlášení k testu (do 2023)", od2024 = "přihlášky (od 2024)")) +
      scale_x_continuous(breaks = 2017:max(ROKY)) + expand_limits(y = 0) + scale_y_continuous(expand = expansion(mult = c(0, 0.15))) + labs(x = NULL, y = "počet", colour = NULL)
  })
  output$d_kriteria <- renderUI({
    k <- kriteria %>% filter(skid == input$skola, kkov == input$obor)
    if (!nrow(k)) return(p(class = "text-muted", "Kritéria této školy v datech nemáme (zatím jen Praha: gymnázia a technické obory, rok 2026). Hledejte je na webu školy."))
    sk <- k %>% group_by(across(-c(id_sof, zamereni, skola, dokument, dokument_nazev, pocet_prijimanych, poznamka))) %>% summarise(zam = paste(zamereni[!is.na(zamereni) & zamereni != ""], collapse = "; "), poznamka = first(poznamka), .groups = "drop")
    radek <- function(n, body, popis) if (isTRUE(body > 0) || (is.na(body) && !is.na(popis))) tags$tr(tags$th(style = "width:190px", n), tags$td(style = "width:110px", if (is.na(body)) "bez stropu / neuvedeno" else paste("max.", cz(body), "b.")), tags$td(popis %||% "")) else NULL
    tagList(lapply(seq_len(nrow(sk)), function(i) { r <- sk[i, ]
      tagList(if (nzchar(r$zam)) h6(r$zam) else if (nrow(sk) > 1 && !is.na(r$plati_pro)) h6(r$plati_pro),
        tags$table(class = "table table-sm",
          tags$tr(tags$th("Celkem lze získat"), tags$td(if (is.na(r$max_body_celkem)) "neuvedeno" else paste(cz(r$max_body_celkem), "b.")), tags$td(if (!is.na(r$jpz_vaha_pct)) paste0("jednotná zkouška tvoří ", cz(r$jpz_vaha_pct), " %"))),
          tags$tr(tags$th("Jednotná zkouška"), tags$td(if (is.na(r$jpz_max_body)) "–" else paste("max.", cz(r$jpz_max_body), "b.")),
                  tags$td(if (!is.na(r$jpz_cj_max) && !is.na(r$jpz_ma_max)) paste0("čeština max. ", cz(r$jpz_cj_max), ", matematika max. ", cz(r$jpz_ma_max), if (r$jpz_cj_max != r$jpz_ma_max) " – škola váží předměty různě"))),
          radek("Školní zkouška", r$skolni_zkouska_max_body, r$skolni_zkouska_popis), radek("Vysvědčení", r$prospech_max_body, r$prospech_popis),
          radek("Olympiády a soutěže", r$souteze_max_body, r$souteze_popis), radek("Další kritéria", r$jine_max_body, r$jine_popis),
          if (!is.na(r$min_hranice)) tags$tr(tags$th("Minimální hranice"), tags$td(colspan = 2, r$min_hranice)),
          if (!is.na(r$rovnost_bodu)) tags$tr(tags$th("Při rovnosti bodů"), tags$td(colspan = 2, r$rovnost_bodu)),
          if (!is.na(r$poznamka)) tags$tr(tags$th("Poznámka"), tags$td(colspan = 2, r$poznamka)))) }),
      p(class = "text-muted small", sprintf("Kritéria pro přijímací řízení %s, přepis dokumentu školy z DiPSy jazykovým modelem (jistota přepisu: %s). Body jsou ve škále školy. Ověřte na webu školy%s.",
        k$rok[1], paste(unique(k$jistota), collapse = "/"), if (!is.na(k$web[1])) paste0(": ", k$web[1]) else "")))
  })
  output$d_zamereni <- renderDT({
    z <- zamereni %>% filter(klic == klic()) %>% arrange(desc(rok), zamereni) %>%
      transmute(Rok = rok, Zaměření = ifelse(zamereni == "", "(bez zaměření)", zamereni), Míst = kapacita, Přihlášek = prihlasky, `1. priorit` = prihlasky_p1, Přijato = prijati,
                `Min. body` = body_min_prijati, `Prům. body` = round(body_prumer_prijati, 1), `Min. percentil` = round(percentil_min_prijati), `Prům. percentil` = round(percentil_prumer_prijati),
                `Nepřijato pro kapacitu` = nepr_kapacita, `Nesplnilo podmínky` = nepr_podminky)
    datatable(z, rownames = FALSE, selection = "none", options = list(dom = "t", pageLength = 100, scrollX = TRUE))
  })

  # ---- moje šance ----
  moje <- reactive({ req(is.numeric(input$b_cj), is.numeric(input$b_ma)); min(max(input$b_cj, 0), 50) + min(max(input$b_ma, 0), 50) })
  output$sance_prevod <- renderUI({
    b <- moje(); t <- c(`8` = "osmiletá G", `6` = "šestiletá G", `4` = "čtyřleté obory")
    tb <- expand.grid(rok = ROKY, test = names(t), stringsAsFactors = FALSE); tb$p <- mapply(na_percentil, b, tb$rok, tb$test)
    w <- tb %>% mutate(test = t[test], p = paste0(cz(p), ".")) %>% na_siroko("p")
    div(class = "small", strong(paste0(cz(b), " bodů odpovídá percentilu:")),
        tags$table(class = "table table-sm mb-0", tags$tr(tags$th("test"), lapply(ROKY, tags$th)), lapply(seq_len(nrow(w)), function(i) tags$tr(tags$td(w$test[i]), lapply(as.character(ROKY), function(r) tags$td(w[[r]][i]))))))
  })
  sance_data <- reactive(spocti_sance(vyber() %>% filter(rok == max(rok))))
  spocti_sance <- function(d) {
    b <- moje(); rr <- as.integer(input$b_rok)
    d <- d %>% left_join(sance, by = "klic")
    pc <- sapply(c("8", "6", "4"), function(t) na_percentil(b, rr, t))
    vyzn <- isTRUE(input$m_vyzn); sout <- as.numeric(input$m_sout); aj <- isTRUE(input$m_aj); body <- b
    d %>% mutate(pct = unname(pc[test]), sance = ifelse(stav %in% "ok", plogis(a + .data$b * pct), ifelse(stav %in% "bez_previsu", 1, NA_real_)),
                 lze = ma_kriteria & !is.na(k_jpz) & k_jpz > 0, kurz = ifelse(lze, 100 / k_jpz, NA_real_),      # 1 bod školy = kurz bodů testu
                 posun_s = ifelse(lze & sout > 0 & !is.na(k_souteze), sout * k_souteze * kurz, 0),
                 posun_p = ifelse(lze & !vyzn & !is.na(k_prospech), -0.5 * k_prospech * kurz, 0), posun = posun_s + posun_p,
                 pct2 = mapply(function(bb, tt) na_percentil(bb, rr, tt), pmin(pmax(body + posun, 0), 100), test),
                 sance2 = ifelse(!lze, NA_real_, ifelse(stav %in% "ok", plogis(a + .data$b * pct2), ifelse(stav %in% "bez_previsu", 1, NA_real_))),
                 bonus = mapply(function(lze, ps, pp, kp, bez, jaz, zk) { if (!isTRUE(lze)) return("")
                   x <- c(if (ps > 0) sprintf("soutěže +%s b.", cz(ps, 1)), if (sout > 0 && isTRUE(bez)) "soutěže: body bez stropu, nezapočteno",
                          if (sout > 0 && ps == 0 && !isTRUE(bez)) "soutěže škola neboduje", if (pp < 0) sprintf("bez vyznamenání %s b.", cz(pp, 1)),
                          if (vyzn && isTRUE(kp > 0)) "vysvědčení se počítá", if (aj && isTRUE(jaz)) "angličtina se hodí",
                          if (isTRUE(zk)) "rozhoduje i školní zkouška")
                   paste(x, collapse = "; ") }, lze, posun_s, posun_p, k_prospech, souteze_bez_stropu, ma_jazykovy_test, ma_skolni_zkousku),
                 pozn = case_when(is.na(stav) | stav == "malo_dat" ~ "málo dat na odhad", stav == "bez_previsu" ~ "bez převisu – brali všechny", stav == "body_nerozhoduji" ~ "test tu nerozhoduje",
                                  stav == "nikdo" ~ "nikdo nepřijat", TRUE ~ ""),
                 krit = case_when(!ma_kriteria ~ "kritéria neznáme", jen_jpz ~ "jen jednotná zkouška",
                                  TRUE ~ paste0("počítá i: ", mapply(function(z, p, so, ji) paste(c(if (isTRUE(z)) "školní zkoušku", if (isTRUE(p)) "vysvědčení", if (isTRUE(so)) "soutěže", if (isTRUE(ji)) "další"), collapse = ", "), ma_skolni_zkousku, ma_prospech, ma_souteze, ma_jine),
                                                ifelse(ruzne_vahy_cj_ma, "; různé váhy ČJ a MA", "")))) %>%
      arrange(desc(coalesce(sance2, sance)), desc(percentil_prumer_prijati))
  }
  # oblíbené školy nahoře, uvnitř obou skupin podle šance (order() je stabilní)
  sance_razena <- reactive({ d <- sance_data(); d[order(!(d$klic %in% obl_tab())), , drop = FALSE] })
  output$sance_tab <- renderDT({
    d <- sance_razena(); validate(need(nrow(d) > 0, "Pro tento výběr nejsou žádné školy."))
    t <- d %>% transmute(` ` = hvezda(klic, klic %in% obl_tab()), Škola = skola, Obor = paste(kkov, obor_nazev), `Šance jen z testu (%)` = round(100 * sance), `Šance s bonusy (%)` = round(100 * sance2),
                         `Vaše bonusy a nároky školy` = bonus, Poznámka = pozn, `Váš percentil` = round(pct),
                         `Prům. percentil přijatých` = round(percentil_prumer_prijati), `Min. percentil přijatých` = round(percentil_min_prijati),
                         `1. priorit na místo` = round(p1_na_misto, 2), Míst = kapacita, Kritéria = krit)
    datatable(t, rownames = FALSE, escape = -1, selection = "single", options = list(pageLength = 50, scrollX = TRUE, language = DT_CZ, rowCallback = DT_MOJE, order = list())) %>%
      formatStyle(c("Šance jen z testu (%)", "Šance s bonusy (%)"), background = styleColorBar(c(0, 100), "#9dc8f7"), backgroundSize = "98% 70%", backgroundRepeat = "no-repeat", backgroundPosition = "center", fontWeight = "bold")
  })
  observeEvent(input$sance_tab_rows_selected, otevri(sance_razena()$klic[input$sance_tab_rows_selected]))

  # ---- záložka Moje školy ----
  moje_data <- reactive({ req(length(obl()) > 0)
    spocti_sance(obory %>% filter(klic %in% obl()) %>% group_by(klic) %>% slice_max(rok, n = 1) %>% ungroup()) })
  output$moje_n <- reactive(length(obl())); outputOptions(output, "moje_n", suspendWhenHidden = FALSE)
  output$moje_prazdne <- renderUI(if (!length(obl())) div(class = "alert alert-info", "Zatím tu nic není. Školu přidáte hvězdičkou ☆ na začátku řádku v tabulkách (Přehled škol, Moje šance) nebo tlačítkem v detailu školy."))
  moje_graf_data <- reactive({ j <- input$mo_jednotka
    d <- obory %>% filter(klic %in% obl()) %>% mutate(lab = popis_skoly(.), x_prum = .data[[paste0(j, "_prumer_prijati")]], x_min = .data[[paste0(j, "_min_prijati")]])
    d %>% group_by(klic) %>% mutate(ord = { o <- x_prum[rok == max(rok)][1]; if (is.na(o)) -1 else o }) %>% ungroup() })
  output$moje_graf_ui <- renderUI(plotOutput("moje_graf", height = max(220, 110 + 26 * length(obl()))))
  output$moje_graf <- renderPlot({ req(length(obl()) > 0); graf_bodu(moje_graf_data(), input$mo_jednotka) })
  output$moje_tab <- renderDT({
    d <- moje_data()
    t <- d %>% transmute(` ` = hvezda(klic, TRUE), Škola = skola, Obor = paste(kkov, obor_nazev), Kraj = kraj_nazev, Míst = kapacita, `1. priorit na místo` = round(p1_na_misto, 2),
                         `Min. body` = body_min_prijati, `Prům. body` = round(body_prumer_prijati, 1), `Prům. percentil` = round(percentil_prumer_prijati), `Váš percentil` = round(pct),
                         `Šance jen z testu (%)` = round(100 * sance), `Šance s bonusy (%)` = round(100 * sance2), `Vaše bonusy a nároky školy` = bonus, Poznámka = pozn, Kritéria = krit)
    datatable(t, rownames = FALSE, escape = -1, selection = "single", options = list(dom = "t", pageLength = 200, scrollX = TRUE, language = DT_CZ, order = list())) %>%
      formatStyle(c("Šance jen z testu (%)", "Šance s bonusy (%)"), background = styleColorBar(c(0, 100), "#9dc8f7"), backgroundSize = "98% 70%", backgroundRepeat = "no-repeat", backgroundPosition = "center", fontWeight = "bold")
  })
  observeEvent(input$moje_tab_rows_selected, otevri(moje_data()$klic[input$moje_tab_rows_selected]))

  # ---- demografie ----
  dem <- reactive({ k <- if (length(input$kraje)) input$kraje else names(KRAJE)
    demografie %>% filter(kraj %in% k, !is.na(zaci)) %>% group_by(rok, rocnik) %>% summarise(zaci = sum(zaci), zdroj = if (all(zdroj == "skutecnost")) "skutečnost" else "projekce", .groups = "drop") })
  output$dem_titul <- renderText(paste("Žáci v ročníku v roce přijímaček –", uzemi()))
  output$dem_graf <- renderPlot({
    d <- dem() %>% mutate(roc = factor(paste0(rocnik, ". třída")))
    ggplot(d, aes(rok, zaci, colour = roc)) + geom_vline(xintercept = ROK + 1, linetype = 2, colour = INK2) + geom_line(linewidth = 1) +
      geom_point(aes(shape = zdroj), size = 3, fill = "white") + scale_shape_manual(values = c(`skutečnost` = 16, projekce = 21)) +
      geom_text(data = d %>% filter(rok %in% c(ROK, ROK + 1)), aes(label = cz(zaci)), vjust = -1.1, size = 3.8, colour = INK) +
      scale_colour_manual(values = c(`5. třída` = "#257de0", `7. třída` = "#00b894", `9. třída` = "#f47230")) + scale_x_continuous(breaks = seq(min(d$rok), max(d$rok), 1)) +
      scale_y_continuous(labels = function(v) format(v, big.mark = " "), expand = expansion(mult = c(0, 0.1))) + expand_limits(y = 0) +
      labs(x = "rok přijímaček (svislá čára = příští rok)", y = "žáků", colour = NULL, shape = NULL)
  })
  output$dem_tab <- renderDT({
    w <- dem() %>% group_by(rocnik) %>% arrange(rok, .by_group = TRUE) %>% mutate(zmena = 100 * (zaci / lag(zaci) - 1)) %>% ungroup() %>% filter(rok >= ROK - 2, rok <= ROK + 3) %>%
      transmute(Ročník = paste0(rocnik, ". třída"), rok = paste0(rok, ifelse(zdroj == "projekce", " (proj.)", "")), h = paste0(cz(zaci), ifelse(is.na(zmena), "", sprintf(" (%+.1f %%)", zmena)))) %>%
      na_siroko("h")
    datatable(w, rownames = FALSE, selection = "none", options = list(dom = "t", ordering = FALSE))
  })
}
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || (length(a) == 1 && is.na(a))) b else a

shinyApp(ui, server)
