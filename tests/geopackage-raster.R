library(terradbi)

if (requireNamespace("RSQLite", quietly = TRUE)) {
    local({
        read_error <- function(expr) {
            error <- tryCatch(expr, error = identity)
            stopifnot(inherits(error, "error"))
            conditionMessage(error)
        }

        read_row <- function(raster) {
            terra::readStart(raster)
            on.exit(terra::readStop(raster))
            terra::readValues(raster, row = 2L, nrows = 1L, col = 1L,
                ncols = 3L, mat = TRUE)[, 1L]
        }

        directory <- tempfile("geopackage raster ")
        dir.create(directory)
        on.exit(unlink(directory, recursive = TRUE))
        path <- file.path(directory, "two tables.gpkg")
        expected <- terra::rast(nrows = 4L, ncols = 3L, xmin = 0, xmax = 3,
            ymin = 0, ymax = 4, crs = "EPSG:4326")
        terra::values(expected) <- seq_len(12L)
        terra::writeRaster(expected, path, filetype = "GPKG", datatype = "INT1U",
            gdal = c("RASTER_TABLE=first", "TILE_FORMAT=PNG"))
        stopifnot(identical(as.numeric(read_row(terra::rast(path))), as.numeric(4:6)))

        terra::values(expected) <- seq_len(12L) + 20
        terra::writeRaster(expected, path, filetype = "GPKG", datatype = "INT1U",
            gdal = c("RASTER_TABLE=second", "TILE_FORMAT=PNG", "APPEND_SUBDATASET=YES"))
        if (.Platform$OS.type != "windows") {
            # terra reopens the plain filename after writing the second table.
            colon_path <- file.path(directory, "two:tables.gpkg")
            stopifnot(file.rename(path, colon_path))
            path <- colon_path
        }
        vector_path <- file.path(directory, "features.gpkg")
        terra::writeVector(terra::vect("POINT (1 1)", crs = "EPSG:4326"),
            vector_path, filetype = "GPKG", layer = "points",
            options = "SPATIAL_INDEX=NO")

        conn <- DBI::dbConnect(RSQLite::SQLite(), path)
        on.exit(DBI::dbDisconnect(conn), add = TRUE, after = FALSE)
        DBI::dbExecute(conn, "CREATE TEMP TABLE gpkg_contents (irrelevant INTEGER)")
        DBI::dbExecute(conn, "CREATE TEMP TABLE gpkg_tile_matrix_set (irrelevant INTEGER)")
        first <- terra::rast(conn, layer = "first")
        second <- terra::rast(conn, layer = "second")
        stopifnot(
            inherits(first, "SpatRaster"),
            inherits(second, "SpatRaster"),
            !any(terra::inMemory(first)),
            !any(terra::inMemory(second)),
            terra::same.crs(first, expected),
            terra::same.crs(second, expected),
            identical(as.numeric(read_row(first)), as.numeric(4:6)),
            identical(as.numeric(read_row(second)), as.numeric(24:26)),
            DBI::dbIsValid(conn),
            grepl("Supply a single", read_error(terra::rast(conn))),
            grepl("Supply a single", read_error(terra::rast(conn, layer = ""))),
            grepl("Supply a single", read_error(terra::rast(conn, layer = NA))),
            grepl("Supply a single", read_error(terra::rast(conn, layer = c("first", "second")))),
            grepl("No registered GeoPackage raster table", read_error(
                terra::rast(conn, layer = "absent ' layer")))
        )

        vectors <- DBI::dbConnect(RSQLite::SQLite(), vector_path)
        on.exit(DBI::dbDisconnect(vectors), add = TRUE, after = FALSE)
        stopifnot(grepl("vector layer.*terra::vect", read_error(
            terra::rast(vectors, layer = "points"))))

        sqlite <- DBI::dbConnect(RSQLite::SQLite(), file.path(directory, "plain.sqlite"))
        on.exit(DBI::dbDisconnect(sqlite), add = TRUE, after = FALSE)
        memory <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
        on.exit(DBI::dbDisconnect(memory), add = TRUE, after = FALSE)
        stopifnot(
            grepl("file-backed GeoPackage", read_error(terra::rast(sqlite, layer = "first"))),
            grepl("file-backed GeoPackage", read_error(terra::rast(memory, layer = "first")))
        )
        message("GeoPackage raster assertions passed.")
    })

    local({
        directory <- tempfile("geopackage int1u bands ")
        dir.create(directory)
        on.exit(unlink(directory, recursive = TRUE))
        path <- file.path(directory, "int1u_bands.gpkg")

        seed <- terra::rast(nrows = 2L, ncols = 3L, xmin = 0, xmax = 3,
            ymin = 0, ymax = 2, crs = "EPSG:4326", vals = seq_len(6L))
        terra::writeRaster(seed, path, filetype = "GPKG", datatype = "FLT4S",
            gdal = "RASTER_TABLE=seed")

        conn <- DBI::dbConnect(RSQLite::SQLite(), path)
        on.exit(DBI::dbDisconnect(conn), add = TRUE, after = FALSE)
        DBI::dbExecute(conn, "CREATE TEMP TABLE gpkg_contents (irrelevant INTEGER)")
        DBI::dbExecute(conn, "CREATE TEMP TABLE gpkg_tile_matrix_set (irrelevant INTEGER)")
        DBI::dbExecute(conn, "CREATE TEMP TABLE gpkg_metadata (irrelevant INTEGER)")
        DBI::dbExecute(conn,
            "CREATE TEMP TABLE gpkg_metadata_reference (irrelevant INTEGER)")

        for (bands in seq_len(4L)) {
            expected <- terra::rast(nrows = 3L, ncols = 4L, nlyr = bands,
                xmin = 10, xmax = 14, ymin = 20, ymax = 23, crs = "EPSG:3857")
            band_vals <- unlist(lapply(seq_len(bands), function(b) {
                as.numeric(b * 50L + seq_len(12L))
            }))
            terra::values(expected) <- band_vals
            layer <- paste0("int1u_b", bands)
            terra::writeRaster(expected, conn, layer = layer, datatype = "INT1U")

            readback <- terra::rast(conn, layer = layer)
            direct <- terra::rast(path, opts = paste0("TABLE=", layer))
            for (actual in list(readback, direct)) {
                stopifnot(
                    inherits(actual, "SpatRaster"),
                    !any(terra::inMemory(actual)),
                    identical(terra::nlyr(actual), as.numeric(bands)),
                    identical(terra::datatype(actual), rep("INT1U", bands)),
                    identical(as.numeric(terra::values(actual)),
                        as.numeric(terra::values(expected))),
                    identical(as.vector(terra::ext(actual)),
                        as.vector(terra::ext(expected))),
                    terra::same.crs(actual, expected)
                )
                for (b in seq_len(bands)) {
                    stopifnot(identical(
                        as.numeric(terra::values(actual[[b]])),
                        as.numeric(terra::values(expected[[b]]))
                    ))
                }
            }
        }
        seed_read <- terra::rast(conn, layer = "seed")
        stopifnot(
            identical(terra::nlyr(seed_read), 1),
            identical(as.numeric(terra::values(seed_read)),
                as.numeric(terra::values(seed))),
            DBI::dbIsValid(conn)
        )
        message("GeoPackage 1-4 band INT1U round-trip assertions passed.")
    })

    local({
        read_error <- function(expr) {
            error <- tryCatch(expr, error = identity)
            stopifnot(inherits(error, "error"))
            conditionMessage(error)
        }

        directory <- tempfile("geopackage empty tiles ")
        dir.create(directory)
        on.exit(unlink(directory, recursive = TRUE))
        path <- file.path(directory, "empty_tiles.gpkg")

        seed <- terra::rast(nrows = 2L, ncols = 3L, xmin = 0, xmax = 3,
            ymin = 0, ymax = 2, crs = "EPSG:4326", vals = seq_len(6L))
        terra::writeRaster(seed, path, filetype = "GPKG", datatype = "FLT4S",
            gdal = "RASTER_TABLE=seed")
        terra::writeRaster(seed, path, filetype = "GPKG", datatype = "FLT4S",
            gdal = c("RASTER_TABLE=empty_tiles", "APPEND_SUBDATASET=YES"))

        conn <- DBI::dbConnect(RSQLite::SQLite(), path)
        DBI::dbExecute(conn, "DELETE FROM main.empty_tiles")

        special_layer <- "empty; DROP TABLE seed; --"
        DBI::dbExecute(conn, paste(
            "INSERT INTO main.gpkg_contents",
            "(table_name, data_type, identifier, srs_id)",
            "VALUES (?, 'tiles', ?, 4326)"),
            params = list(special_layer, special_layer))
        DBI::dbExecute(conn, paste(
            "INSERT INTO main.gpkg_tile_matrix_set",
            "(table_name, srs_id, min_x, min_y, max_x, max_y)",
            "VALUES (?, 4326, 0, 0, 3, 2)"),
            params = list(special_layer))
        DBI::dbExecute(conn, paste0(
            "CREATE TABLE main.", DBI::dbQuoteIdentifier(conn, special_layer),
            " (id INTEGER PRIMARY KEY, zoom_level INTEGER, tile_column INTEGER,",
            " tile_row INTEGER, tile_data BLOB)"))
        DBI::dbDisconnect(conn)

        before <- unname(tools::md5sum(path))
        conn <- DBI::dbConnect(RSQLite::SQLite(), path)
        on.exit(DBI::dbDisconnect(conn), add = TRUE, after = FALSE)
        DBI::dbExecute(conn, "CREATE TEMP TABLE empty_tiles (id INTEGER)")
        DBI::dbExecute(conn, "INSERT INTO TEMP.empty_tiles VALUES (1)")

        stopifnot(
            grepl("contains no tiles|empty or incomplete",
                read_error(terra::rast(conn, layer = "empty_tiles"))),
            grepl("contains no tiles|empty or incomplete",
                read_error(terra::rast(conn, layer = special_layer))),
            identical(as.numeric(terra::values(terra::rast(conn, layer = "seed"))),
                as.numeric(terra::values(seed))),
            identical(unname(tools::md5sum(path)), before),
            DBI::dbIsValid(conn)
        )
        message("GeoPackage 0-tile raster rejection assertions passed.")
    })
} else {
    message("Skipping GeoPackage raster assertions: RSQLite is unavailable.")
}
