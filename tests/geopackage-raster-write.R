library(terradbi)

if (requireNamespace("RSQLite", quietly = TRUE)) {
    local({
        write_error <- function(expr) {
            error <- tryCatch(expr, error = identity)
            stopifnot(inherits(error, "error"))
            conditionMessage(error)
        }

        directory <- tempfile("geopackage write ")
        dir.create(directory)
        on.exit(unlink(directory, recursive = TRUE))
        path <- file.path(directory, "raster tables.gpkg")
        original <- terra::rast(nrows = 4L, ncols = 3L, xmin = 0, xmax = 3,
            ymin = 0, ymax = 4, crs = "EPSG:4326", vals = seq_len(12L))
        terra::writeRaster(original, path, filetype = "GPKG", datatype = "FLT4S",
            gdal = "RASTER_TABLE=first")

        conn <- DBI::dbConnect(RSQLite::SQLite(), path)
        on.exit(DBI::dbDisconnect(conn), add = TRUE, after = FALSE)
        DBI::dbExecute(conn, "CREATE TABLE other (id INTEGER)")
        DBI::dbExecute(conn, "INSERT INTO other VALUES (12)")
        DBI::dbExecute(conn, "CREATE VIEW other_view AS SELECT id FROM other")
        DBI::dbExecute(conn, "CREATE TEMP TABLE gpkg_contents (irrelevant INTEGER)")

        expected <- terra::rast(original)
        terra::values(expected) <- (21:32) / 2
        layer <- "Mixed_Case2"
        written <- terra::writeRaster(expected, conn, layer = layer)
        stored_layers <- function() {
            DBI::dbGetQuery(conn, paste(
                "SELECT table_name FROM main.gpkg_contents",
                "ORDER BY table_name"))$table_name
        }
        check_raster <- function(actual, reference) {
            stopifnot(inherits(actual, "SpatRaster"), !any(terra::inMemory(actual)),
                identical(as.numeric(terra::values(actual)),
                    as.numeric(terra::values(reference))),
                identical(as.vector(terra::ext(actual)), as.vector(terra::ext(reference))),
                terra::same.crs(actual, reference))
        }
        check_raster(written, expected)
        check_raster(terra::rast(conn, layer = layer), expected)
        check_raster(terra::rast(conn, layer = "first"), original)
        stopifnot(identical(stored_layers(), c(layer, "first")), DBI::dbIsValid(conn))

        before <- tools::md5sum(path)
        for (collision in c("first", "FIRST", layer, "mixed_case2",
            "other", "OTHER", "Other_View")) {
            stopifnot(grepl("already exists",
                write_error(terra::writeRaster(expected, conn, layer = collision))))
        }
        for (invalid in list("", NA_character_, c("one", "two"), 1L, "with space",
            "with=equals", "with\"quote", "with-hyphen", "cafe\u0301", "\u00e9levation",
            "new\n", "_leading", "2leading", "SqLiTe_reserved")) {
            stopifnot(grepl("ASCII letter",
                write_error(terra::writeRaster(expected, conn, layer = invalid))))
        }
        stopifnot(
            grepl("ASCII letter", write_error(terra::writeRaster(expected, conn))),
            grepl("datatype", write_error(terra::writeRaster(expected, conn,
                layer = "third", datatype = "FLT8S"))),
            grepl("unused argument", write_error(terra::writeRaster(expected, conn,
                layer = "third", overwrite = TRUE))),
            grepl("unused argument", write_error(terra::writeRaster(expected, conn,
                layer = "third", gdal = "APPEND_SUBDATASET=NO"))),
            identical(tools::md5sum(path), before),
            identical(stored_layers(), c(layer, "first")),
            identical(DBI::dbGetQuery(conn, "SELECT id FROM other")$id, 12L),
            DBI::dbIsValid(conn))

        plain <- DBI::dbConnect(RSQLite::SQLite(), file.path(directory, "plain.sqlite"))
        on.exit(DBI::dbDisconnect(plain), add = TRUE, after = FALSE)
        memory <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
        on.exit(DBI::dbDisconnect(memory), add = TRUE, after = FALSE)
        closed <- DBI::dbConnect(RSQLite::SQLite(), path)
        DBI::dbDisconnect(closed)
        for (invalid in list(plain, memory, closed)) {
            stopifnot(grepl("file-backed GeoPackage",
                write_error(terra::writeRaster(expected, invalid, layer = "third"))))
        }

        if (.Platform$OS.type != "windows") {
            colon_path <- file.path(directory, "colon:path.gpkg")
            stopifnot(file.copy(path, colon_path))
            colon <- DBI::dbConnect(RSQLite::SQLite(), colon_path)
            on.exit(DBI::dbDisconnect(colon), add = TRUE, after = FALSE)
            stopifnot(grepl("cannot contain a colon",
                write_error(terra::writeRaster(expected, colon, layer = "third"))),
                identical(unname(tools::md5sum(colon_path)), unname(before)))
        }
        message("GeoPackage raster write assertions passed.")
    })
} else {
    message("Skipping GeoPackage raster write assertions: RSQLite is unavailable.")
}
