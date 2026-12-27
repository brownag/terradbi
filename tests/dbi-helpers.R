library(terradbi)

expect_error_match <- function(expr, pattern) {
    err <- tryCatch(
        {
            force(expr)
            NULL
        },
        error = identity
    )
    stopifnot(inherits(err, "error"))
    msg <- conditionMessage(err)
    if (!grepl(pattern, msg)) {
        stop("Expected error matching '", pattern, "', got: ", msg,
            call. = FALSE)
    }
    invisible(msg)
}

# .dbi_backend() classification
local({
    postgis_pq <- structure(list(), class = "PqConnection")
    postgis_pg <- structure(list(), class = "PostgreSQLConnection")
    sqlite <- structure(list(), class = "SQLiteConnection")
    duckdb <- structure(list(), class = "duckdb_connection")
    generic <- structure(list(), class = "DBIConnection")

    stopifnot(
        identical(terradbi:::.dbi_backend(postgis_pq), "postgis"),
        identical(terradbi:::.dbi_backend(postgis_pg), "postgis"),
        identical(terradbi:::.dbi_backend(sqlite), "sqlite"),
        identical(terradbi:::.dbi_backend(duckdb), "duckdb"),
        identical(terradbi:::.dbi_backend(generic), "generic"),
        identical(terradbi:::.dbi_backend(NULL), "generic")
    )
})

# .layer_id() for unqualified and schema-qualified layer names
local({
    unqualified <- terradbi:::.parse_layer_name("pts")
    qualified <- terradbi:::.parse_layer_name("analytics.pts")

    id_unqualified <- terradbi:::.layer_id(unqualified)
    id_qualified <- terradbi:::.layer_id(qualified)

    stopifnot(
        identical(id_unqualified, "pts"),
        methods::is(id_qualified, "Id"),
        identical(id_qualified@name,
            c(schema = "analytics", table = "pts"))
    )
})

# .crs_to_srid() for strings and terra objects
local({
    stopifnot(
        identical(terradbi:::.crs_to_srid("EPSG:4326"), 4326L),
        identical(terradbi:::.crs_to_srid("EPSG:3857"), 3857L),
        identical(terradbi:::.crs_to_srid("epsg:3857"), 3857L),
        identical(terradbi:::.crs_to_srid(" EPSG:4326 "), 4326L),
        identical(terradbi:::.crs_to_srid(""), 0L),
        identical(terradbi:::.crs_to_srid(NA_character_), 0L),
        identical(terradbi:::.crs_to_srid(NULL), 0L)
    )

    # Non-EPSG authorities must not be treated as EPSG codes.
    stopifnot(
        identical(terradbi:::.crs_to_srid(
            'GEOGCRS["Custom",ID["OGC",4326]]'), 0L),
        identical(terradbi:::.crs_to_srid(
            'GEOGCRS["Custom",ID["ESRI",4326]]'), 0L),
        identical(terradbi:::.crs_to_srid(
            'GEOGCRS["Custom",ID["FOO",4326]]'), 0L)
    )

    # Only a top-level WKT2 ID is authoritative; nested component IDs are ignored.
    wkt_nested_only <- paste0(
        'PROJCRS["Custom projected CRS",',
        'BASEGEOGCRS["WGS 84",ID["EPSG",4326]],',
        'CONVERSION["Mercator",METHOD["Mercator",ID["EPSG",9804]]],',
        'CS[Cartesian,2]]'
    )
    wkt_top_level <- paste0(
        'PROJCRS["WGS 84 / Pseudo-Mercator",',
        'BASEGEOGCRS["WGS 84",ID["EPSG",4326]],',
        'ID["EPSG",3857]]'
    )
    stopifnot(
        identical(terradbi:::.crs_to_srid(wkt_nested_only), 0L),
        identical(terradbi:::.crs_to_srid(wkt_top_level), 3857L)
    )

    # SpatVector and SpatRaster CRS extraction.
    v4326 <- terra::vect("POINT (0 0)", crs = "EPSG:4326")
    v3857 <- terra::vect("POINT (0 0)", crs = "EPSG:3857")
    v_empty <- terra::vect("POINT (0 0)")
    r4326 <- terra::rast(nrows = 1L, ncols = 1L, crs = "EPSG:4326")
    custom <- terra::vect("POINT (0 0)",
        crs = "+proj=aea +lat_1=29.5 +lat_2=45.5 +lat_0=23 +lon_0=-96 +x_0=0 +y_0=0 +datum=NAD83 +units=m +no_defs")

    stopifnot(
        identical(terradbi:::.crs_to_srid(v4326), 4326L),
        identical(terradbi:::.crs_to_srid(v3857), 3857L),
        identical(terradbi:::.crs_to_srid(v_empty), 0L),
        identical(terradbi:::.crs_to_srid(r4326), 4326L),
        identical(terradbi:::.crs_to_srid(custom), 0L)
    )
})

# .serialize_raster_blob() round-trip and cleanup
local({
    r <- terra::rast(nrows = 2L, ncols = 2L, xmin = 0, xmax = 2,
        ymin = 0, ymax = 2, crs = "EPSG:4326", vals = 1:4)
    before <- list.files(tempdir(), pattern = "^terradbi_blob_",
        full.names = TRUE)
    blob <- terradbi:::.serialize_raster_blob(r)
    after <- list.files(tempdir(), pattern = "^terradbi_blob_",
        full.names = TRUE)

    stopifnot(
        is.raw(blob),
        length(blob) > 0L,
        identical(blob[1:2], charToRaw("II")),
        !length(setdiff(after, before))
    )

    path <- tempfile(fileext = ".tif")
    on.exit(unlink(path), add = TRUE)
    writeBin(blob, path)
    restored <- terra::rast(path)
    stopifnot(
        identical(terra::nlyr(restored), terra::nlyr(r)),
        identical(as.vector(terra::values(restored)),
            as.vector(terra::values(r))),
        terra::same.crs(restored, r)
    )

    expect_error_match(
        terradbi:::.serialize_raster_blob(NULL),
        "SpatRaster"
    )
})
