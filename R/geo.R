# Hranice krajů bez závislosti na balíčku sf: GeoJSON (Eurostat GISCO NUTS 3) -> prostý data.frame polygonů.

#' Polygony krajů ČR: kraj, cast (id polygonu), lon, lat. Jen vnější obrysy.
read_kraje_geo <- function() {
  g <- jsonlite::fromJSON(data_dir("raw", GEO_CESTA), simplifyVector = FALSE)
  out <- list()
  for (f in g$features) {
    if (!identical(f$properties$CNTR_CODE, "CZ")) next
    polys <- if (f$geometry$type == "Polygon") list(f$geometry$coordinates) else f$geometry$coordinates
    for (i in seq_along(polys)) {
      ring <- polys[[i]][[1]]
      out[[length(out) + 1]] <- data.frame(kraj = f$properties$NUTS_ID, cast = paste(f$properties$NUTS_ID, i, sep = "_"),
                                           lon = vapply(ring, function(p) p[[1]], 0), lat = vapply(ring, function(p) p[[2]], 0))
    }
  }
  do.call(rbind, out)
}

#' Ve kterém kraji leží bod? (ray casting; Praha se testuje první, protože leží uvnitř obrysu Středočeského kraje)
kraj_v_bode <- function(geo, lon, lat) {
  uvnitr <- function(px, py) { n <- length(px); j <- c(n, seq_len(n - 1))
    sum(((py > lat) != (py[j] > lat)) & (lon < (px[j] - px) * (lat - py) / (py[j] - py) + px)) %% 2 == 1 }
  casti <- split(geo, geo$cast); casti <- casti[order(!grepl("^CZ010", names(casti)))]
  for (p in casti) if (uvnitr(p$lon, p$lat)) return(p$kraj[1])
  NA_character_
}
