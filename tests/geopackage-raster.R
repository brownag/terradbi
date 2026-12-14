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
} else {
    message("Skipping GeoPackage raster assertions: RSQLite is unavailable.")
}
