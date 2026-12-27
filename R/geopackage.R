geopackage_layer <- function(conn, layer) {
    tables <- c("gpkg_geometry_columns", "gpkg_spatial_ref_sys")
    if (.dbi_backend(conn) != "sqlite" ||
        !all(tables %in% DBI::dbListTables(conn))) {
        stop("Named layers require an RSQLite GeoPackage connection. ",
            "Use 'query' for SQL that returns standard WKB.", call. = FALSE)
    }

    definition <- "s.definition"
    if ("definition_12_063" %in% DBI::dbListFields(conn, tables[2L])) {
        definition <- paste(
            "COALESCE(NULLIF(NULLIF(s.definition_12_063, 'undefined'), ''),",
            "s.definition)")
    }
    metadata <- DBI::dbGetQuery(conn, paste(
        "SELECT g.column_name AS geom,", definition, "AS crs",
        "FROM gpkg_geometry_columns g",
        "LEFT JOIN gpkg_spatial_ref_sys s ON g.srs_id = s.srs_id",
        "WHERE g.table_name = ?"), params = list(layer))
    if (nrow(metadata) != 1L) {
        stop("Expected one registered GeoPackage feature layer named '", layer,
            "'; found ", nrow(metadata), ". Check the exact layer name.",
            call. = FALSE)
    }
    if (is.na(metadata$crs) || metadata$crs == "undefined") {
        metadata$crs <- ""
    }
    list(geom = metadata$geom, crs = metadata$crs, query = NULL)
}

strip_geopackage_header <- function(value, location) {
    if (length(value) < 8L || !identical(value[1:2], charToRaw("GP"))) {
        stop(location, "invalid or truncated GeoPackage header (expected GP).",
            call. = FALSE)
    }
    if (as.integer(value[3L]) != 0L) {
        stop(location, "unsupported GeoPackage header version.", call. = FALSE)
    }
    flags <- as.integer(value[4L])
    if (bitwAnd(flags, 224L) != 0L) {
        stop(location, "unsupported GeoPackage header flags (reserved or extended).",
            call. = FALSE)
    }
    envelope <- bitwAnd(bitwShiftR(flags, 1L), 7L)
    envelope_bytes <- c(0L, 32L, 48L, 48L, 64L)
    if (envelope >= length(envelope_bytes)) {
        stop(location, "invalid GeoPackage envelope code.", call. = FALSE)
    }
    offset <- 8L + envelope_bytes[envelope + 1L]
    if (length(value) < offset + 5L) {
        stop(location, "truncated GeoPackage envelope or WKB payload.",
            call. = FALSE)
    }
    value[seq.int(offset + 1L, length(value))]
}
