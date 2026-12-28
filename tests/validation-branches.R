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
        stop("Expected error matching '", pattern, "', got: ", msg, call. = FALSE)
    }
    invisible(msg)
}

local({
    methods::setClass("TerradbiMockConnection", contains = "DBIConnection")
    on.exit(methods::removeClass("TerradbiMockConnection"), add = TRUE)
    mock_conn <- methods::new("TerradbiMockConnection")
    sample_rast <- terra::rast(nrows = 2L, ncols = 2L, xmin = 0, xmax = 2,
        ymin = 0, ymax = 2, crs = "EPSG:4326", vals = 1:4)
    sample_vec <- terra::vect("POINT (1 2)", crs = "EPSG:4326")

    # vect() early argument and connection validation (no RSQLite required)
    expect_error_match(terra::vect(mock_conn),
        "Supply exactly one of 'query' or 'layer'")
    expect_error_match(terra::vect(mock_conn, query = "SELECT 1", layer = "pts"),
        "Supply exactly one of 'query' or 'layer'")

    for (bad_query in list("", NA_character_, c("SELECT 1", "SELECT 2"), 1L, NULL)) {
        expect_error_match(
            terra::vect(mock_conn, query = bad_query, crs = "EPSG:4326"),
            "Supply a single SQL statement in 'query'")
    }

    for (bad_geom in list("", NA_character_, c("a", "b"), 1L)) {
        expect_error_match(
            terra::vect(mock_conn, query = "SELECT 1", geom = bad_geom,
                crs = "EPSG:4326"),
            "Supply the name of the WKB column in 'geom'")
        expect_error_match(
            terra::vect(mock_conn, layer = "pts", geom = bad_geom),
            "Supply the name of the WKB column in 'geom'")
    }

    expect_error_match(terra::vect(mock_conn, query = "SELECT 1"),
        "Supply a coordinate reference system in 'crs'")
    for (bad_crs in list(NA_character_, c("EPSG:4326", "EPSG:3857"), 4326L, NULL)) {
        expect_error_match(
            terra::vect(mock_conn, query = "SELECT 1", crs = bad_crs),
            "Supply a coordinate reference system in 'crs'")
        expect_error_match(
            terra::vect(mock_conn, layer = "pts", crs = bad_crs),
            "Supply a coordinate reference system in 'crs'")
    }

    for (bad_layer in list("", NA_character_, c("a", "b"), 1L, NULL)) {
        expect_error_match(terra::vect(mock_conn, layer = bad_layer),
            "Supply a single feature layer name in 'layer'")
    }

    expect_error_match(terra::vect(mock_conn, layer = "pts"),
        "Unsupported connection class 'TerradbiMockConnection' for named layers")

    # rast() early argument and connection validation
    for (bad_layer in list("", NA_character_, c("a", "b"), 1L, NULL)) {
        expect_error_match(terra::rast(mock_conn, layer = bad_layer),
            "Supply a single GeoPackage raster table name in 'layer'")
    }
    expect_error_match(terra::rast(mock_conn),
        "Supply a single GeoPackage raster table name in 'layer'")
    expect_error_match(terra::rast(mock_conn, layer = "r"),
        "Use an open RSQLite connection to a file-backed GeoPackage")

    # PostGIS raster mode/where argument validation
    for (bad_mode in list("2", 3L, 0L, 1.5, TRUE)) {
        expect_error_match(terra::rast(mock_conn, layer = "r",
            mode = bad_mode), "Supply 1L or 2L in 'mode'")
    }
    expect_error_match(terra::rast(mock_conn, layer = "r", mode = 1L),
        "Use mode = 2L for non-PostGIS raster layers")
    expect_error_match(terra::rast(mock_conn, layer = "r", where = "x = 1"),
        "where.*PostGIS")
    expect_error_match(terra::rast(mock_conn, query = "SELECT 1", mode = 1L),
        "Use mode = 2L and where = NULL with 'query'")
    expect_error_match(terra::rast(mock_conn, query = "SELECT 1",
        where = "x = 1"),
        "Use mode = 2L and where = NULL with 'query'")
    expect_error_match(terra::rast(mock_conn, query = "SELECT 1", mode = "2"),
        "Supply 1L or 2L in 'mode'")

    # writeVector() append/spatial_index argument validation
    for (arg in c("overwrite", "append", "spatial_index")) {
        for (bad in list(NA, c(TRUE, FALSE), "TRUE", 1L, NULL)) {
            args <- list(x = sample_vec, filename = mock_conn, layer = "pts")
            args[arg] <- list(bad)
            expect_error_match(do.call(terra::writeVector, args),
                paste0("Supply TRUE or FALSE for '", arg, "'"))
        }
    }
    expect_error_match(
        terra::writeVector(sample_vec, mock_conn, layer = "pts",
            overwrite = TRUE, append = TRUE),
        "Cannot set both 'overwrite = TRUE' and 'append = TRUE'")
    expect_error_match(
        terra::writeVector(sample_vec, mock_conn, layer = "pts",
            append = TRUE),
        "append = TRUE is only supported for PostGIS connections")
    expect_error_match(
        terra::writeVector(sample_vec, mock_conn, layer = "pts",
            append = TRUE, spatial_index = FALSE),
        "append = TRUE is only supported for PostGIS connections")

    # writeRaster() early argument and connection validation
    for (bad_layer in list("", NA_character_, c("a", "b"), 1L, NULL,
        "_leading", "2leading", "sqlite_tbl", "SQLITE_tbl", "bad-name")) {
        expect_error_match(
            terra::writeRaster(sample_rast, mock_conn, layer = bad_layer),
            "Supply a new table name in 'layer'")
    }
    for (bad_dt in list("FLT8S", NA_character_, c("FLT4S", "INT1U"), 1L, NULL)) {
        expect_error_match(
            terra::writeRaster(sample_rast, mock_conn, layer = "r",
                datatype = bad_dt),
            "Use one of 'FLT4S', 'INT1U', 'INT2S' or 'INT2U' for 'datatype'")
    }
    expect_error_match(
        terra::writeRaster(sample_rast, mock_conn, layer = "r"),
        "Use an open RSQLite connection to an existing file-backed GeoPackage")
})

if (requireNamespace("RSQLite", quietly = TRUE)) {
    local({
        dir_path <- tempfile("validation_branches_")
        dir.create(dir_path)
        on.exit(unlink(dir_path, recursive = TRUE), add = TRUE)

        # 1. GeoPackage vector layer, header, and query column errors
        gpkg_vec <- file.path(dir_path, "vec.gpkg")
        pts <- terra::vect(c("POINT (1 2)", "POINT (3 4)"), crs = "EPSG:4326")
        pts$label <- c("a", "b")
        terra::writeVector(pts, gpkg_vec, filetype = "GPKG", layer = "pts",
            options = "SPATIAL_INDEX=NO")

        vconn <- DBI::dbConnect(RSQLite::SQLite(), gpkg_vec)
        on.exit(DBI::dbDisconnect(vconn), add = TRUE, after = FALSE)

        expect_error_match(
            terra::vect(vconn, layer = "pts", geom = "wrong_geom"),
            "'geom' must match the registered geometry column 'geom'")
        expect_error_match(
            terra::vect(vconn, query = "SELECT label FROM pts",
                geom = "missing_col", crs = "EPSG:4326"),
            "The query must return exactly one column named 'missing_col'")

        point_wkb <- c(as.raw(c(1, 1, 0, 0, 0)),
            writeBin(c(10, 20), raw(), size = 8L, endian = "little"))

        check_bad_gpkg_blob <- function(blob, expected_pattern) {
            DBI::dbBegin(vconn)
            on.exit(DBI::dbRollback(vconn), add = TRUE)
            DBI::dbExecute(vconn,
                "UPDATE pts SET geom = ? WHERE fid = 1",
                params = list(list(blob)))
            expect_error_match(terra::vect(vconn, layer = "pts"),
                expected_pattern)
        }

        # strip_geopackage_header() branches
        check_bad_gpkg_blob(as.raw(c(0x47, 0x50, 0x00, 0x00)),
            "invalid or truncated GeoPackage header \\(expected GP\\)")
        check_bad_gpkg_blob(c(charToRaw("XX"), rep(as.raw(0), 6L), point_wkb),
            "invalid or truncated GeoPackage header \\(expected GP\\)")
        check_bad_gpkg_blob(c(as.raw(c(0x47, 0x50, 0x01, 0x00, 0, 0, 0, 0)),
            point_wkb), "unsupported GeoPackage header version")
        check_bad_gpkg_blob(c(as.raw(c(0x47, 0x50, 0x00, 0x20, 0, 0, 0, 0)),
            point_wkb), "unsupported GeoPackage header flags")
        check_bad_gpkg_blob(c(as.raw(c(0x47, 0x50, 0x00, 0x80, 0, 0, 0, 0)),
            point_wkb), "unsupported GeoPackage header flags")
        check_bad_gpkg_blob(c(as.raw(c(0x47, 0x50, 0x00, 0x0A, 0, 0, 0, 0)),
            point_wkb), "invalid GeoPackage envelope code")
        # Envelope code 0 (8-byte header) with < 5 bytes WKB
        check_bad_gpkg_blob(as.raw(c(0x47, 0x50, 0x00, 0x00, 0, 0, 0, 0,
            0x01, 0x01, 0x00, 0x00)),
            "truncated GeoPackage envelope or WKB payload")
        # Envelope code 1 (8 + 32 = 40-byte header) with < 5 bytes WKB
        check_bad_gpkg_blob(as.raw(c(0x47, 0x50, 0x00, 0x02, 0, 0, 0, 0,
            rep(0, 32L), 0x01, 0x01, 0x00, 0x00)),
            "truncated GeoPackage envelope or WKB payload")

        # Named-layer decode_query_geometry() branches
        check_bad_gpkg_blob(NULL, "SQL NULL geometry")
        check_bad_gpkg_blob(raw(), "expected a nonempty raw blob")
        check_bad_gpkg_blob(as.raw(c(0x47, 0x50, 0x00, 0x00, 0, 0, 0, 0,
            0x01, 0x63, 0x00, 0x00, 0x00)), "return standard WKB")

        # geopackage_layer() partial catalog and duplicate-row branches
        partial_vec <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
        on.exit(DBI::dbDisconnect(partial_vec), add = TRUE, after = FALSE)
        DBI::dbExecute(partial_vec, paste(
            "CREATE TABLE gpkg_geometry_columns",
            "(table_name TEXT, column_name TEXT, srs_id INTEGER)"))
        expect_error_match(terra::vect(partial_vec, layer = "pts"),
            "Named layers require an RSQLite GeoPackage connection")

        DBI::dbExecute(partial_vec,
            "CREATE TABLE gpkg_spatial_ref_sys (srs_id INTEGER, definition TEXT)")
        DBI::dbExecute(partial_vec,
            "INSERT INTO gpkg_geometry_columns VALUES ('dup', 'geom', 4326)")
        DBI::dbExecute(partial_vec,
            "INSERT INTO gpkg_geometry_columns VALUES ('dup', 'geom', 4326)")
        expect_error_match(terra::vect(partial_vec, layer = "dup"),
            "Expected one registered GeoPackage feature layer named 'dup'; found 2")

        # 2. GeoPackage raster path, catalog, and GDAL open errors
        gpkg_rast <- file.path(dir_path, "rast.gpkg")
        r1 <- terra::rast(nrows = 2L, ncols = 2L, xmin = 0, xmax = 2,
            ymin = 0, ymax = 2, crs = "EPSG:4326", vals = 1:4)
        terra::writeRaster(r1, gpkg_rast, filetype = "GPKG", datatype = "FLT4S",
            gdal = "RASTER_TABLE=elev")

        # Closed connection for rast()
        closed_conn <- DBI::dbConnect(RSQLite::SQLite(), gpkg_rast)
        DBI::dbDisconnect(closed_conn)
        expect_error_match(terra::rast(closed_conn, layer = "elev"),
            "Use an open RSQLite connection to a file-backed GeoPackage")

        # Deleted backing file while connection remains open
        deleted_path <- file.path(dir_path, "deleted.gpkg")
        stopifnot(file.copy(gpkg_rast, deleted_path))
        deleted_conn <- DBI::dbConnect(RSQLite::SQLite(), deleted_path)
        on.exit(DBI::dbDisconnect(deleted_conn), add = TRUE, after = FALSE)
        stopifnot(unlink(deleted_path) == 0L)
        expect_error_match(terra::rast(deleted_conn, layer = "elev"),
            "Use an open RSQLite connection to a file-backed GeoPackage")
        expect_error_match(terra::writeRaster(r1, deleted_conn, layer = "r2"),
            "Use an open RSQLite connection to an existing file-backed GeoPackage")

        # Partial catalog for rast(): missing gpkg_spatial_ref_sys
        partial_rast_path <- file.path(dir_path, "partial_rast.gpkg")
        partial_rast <- DBI::dbConnect(RSQLite::SQLite(), partial_rast_path)
        on.exit(DBI::dbDisconnect(partial_rast), add = TRUE, after = FALSE)
        DBI::dbExecute(partial_rast,
            "CREATE TABLE gpkg_contents (table_name TEXT, data_type TEXT)")
        expect_error_match(terra::rast(partial_rast, layer = "elev"),
            "Use an open RSQLite connection to a file-backed GeoPackage")

        # Missing gpkg_tile_matrix_set table
        DBI::dbExecute(partial_rast,
            "CREATE TABLE gpkg_spatial_ref_sys (srs_id INTEGER, definition TEXT)")
        DBI::dbExecute(partial_rast,
            "INSERT INTO gpkg_contents VALUES ('elev', 'tiles')")
        expect_error_match(terra::rast(partial_rast, layer = "elev"),
            "No registered GeoPackage raster table named 'elev'")

        # Unsupported data_type even with gpkg_tile_matrix_set present
        DBI::dbExecute(partial_rast,
            "CREATE TABLE gpkg_tile_matrix_set (table_name TEXT)")
        DBI::dbExecute(partial_rast,
            "INSERT INTO gpkg_tile_matrix_set VALUES ('attr_tbl')")
        DBI::dbExecute(partial_rast,
            "INSERT INTO gpkg_contents VALUES ('attr_tbl', 'attributes')")
        expect_error_match(terra::rast(partial_rast, layer = "attr_tbl"),
            "No registered GeoPackage raster table named 'attr_tbl'")

        # Valid gpkg_contents (data_type = 'tiles') missing from gpkg_tile_matrix_set
        expect_error_match(terra::rast(partial_rast, layer = "elev"),
            "No registered GeoPackage raster table named 'elev'")

        # Registered raster whose underlying tile table was dropped (GDAL error)
        broken_path <- file.path(dir_path, "broken_rast.gpkg")
        stopifnot(file.copy(gpkg_rast, broken_path))
        broken_conn <- DBI::dbConnect(RSQLite::SQLite(), broken_path)
        on.exit(DBI::dbDisconnect(broken_conn), add = TRUE, after = FALSE)
        DBI::dbExecute(broken_conn, "DROP TABLE elev")
        expect_error_match(terra::rast(broken_conn, layer = "elev"),
            "Cannot open GeoPackage raster table 'elev'")

        # 3. writeRaster() path whitespace, application_id, and catalog checks
        ws_path <- file.path(dir_path, "trailing_space.gpkg ")
        stopifnot(file.copy(gpkg_rast, ws_path))
        before_ws <- unname(tools::md5sum(ws_path))
        ws_conn <- DBI::dbConnect(RSQLite::SQLite(), ws_path)
        on.exit(DBI::dbDisconnect(ws_conn), add = TRUE, after = FALSE)
        expect_error_match(
            terra::writeRaster(r1, ws_conn, layer = "elev2"),
            "cannot contain a colon.*or end in whitespace")
        stopifnot(identical(unname(tools::md5sum(ws_path)), before_ws))

        # Valid GeoPackage tables but invalid application_id
        bad_appid_path <- file.path(dir_path, "bad_appid.gpkg")
        stopifnot(file.copy(gpkg_rast, bad_appid_path))
        bad_appid_conn <- DBI::dbConnect(RSQLite::SQLite(), bad_appid_path)
        on.exit(DBI::dbDisconnect(bad_appid_conn), add = TRUE, after = FALSE)
        DBI::dbExecute(bad_appid_conn, "PRAGMA main.application_id = 0")
        before_appid <- unname(tools::md5sum(bad_appid_path))
        expect_error_match(
            terra::writeRaster(r1, bad_appid_conn, layer = "elev2"),
            "Use an open RSQLite connection to an existing file-backed GeoPackage")
        stopifnot(identical(unname(tools::md5sum(bad_appid_path)), before_appid))

        # Valid GeoPackage application_id (0x47504B47) but missing catalog table
        missing_cat_path <- file.path(dir_path, "missing_cat.gpkg")
        missing_cat_conn <- DBI::dbConnect(RSQLite::SQLite(), missing_cat_path)
        on.exit(DBI::dbDisconnect(missing_cat_conn), add = TRUE, after = FALSE)
        DBI::dbExecute(missing_cat_conn, "PRAGMA main.application_id = 1196444487")
        DBI::dbExecute(missing_cat_conn,
            "CREATE TABLE gpkg_contents (table_name TEXT)")
        before_cat <- unname(tools::md5sum(missing_cat_path))
        expect_error_match(
            terra::writeRaster(r1, missing_cat_conn, layer = "elev2"),
            "Use an open RSQLite connection to an existing file-backed GeoPackage")
        stopifnot(identical(unname(tools::md5sum(missing_cat_path)), before_cat))
    })
} else {
    message("Skipping SQLite validation branch assertions: RSQLite is unavailable.")
}

message("All validation branch assertions passed.")
