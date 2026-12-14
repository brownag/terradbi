library(terradbi)

if (requireNamespace("RSQLite", quietly = TRUE)) {
    local({
        read_error <- function(expr) {
            error <- tryCatch(expr, error = identity)
            stopifnot(inherits(error, "error"))
            conditionMessage(error)
        }

        path <- tempfile(fileext = ".gpkg")
        on.exit(unlink(path))
        layer <- "survey points"
        expected <- terra::vect(c("POINT (10 20)", "POINT (30 40)"),
            crs = "EPSG:4326")
        expected$label <- c("first", "second")
        terra::writeVector(expected, path, filetype = "GPKG", layer = layer,
            options = "SPATIAL_INDEX=NO")
        conn <- DBI::dbConnect(RSQLite::SQLite(), path)
        on.exit(DBI::dbDisconnect(conn), add = TRUE, after = FALSE)

        actual <- terra::vect(conn, layer = layer)
        order <- match(expected$label, actual$label)
        override <- terra::vect(conn, layer = layer, crs = "EPSG:3857")
        blank <- terra::vect(conn, layer = layer, crs = "")
        stopifnot(
            nrow(actual) == 2L,
            identical(terra::crds(actual)[order, ], terra::crds(expected)),
            identical(terra::values(actual)[order, ]$label, expected$label),
            identical(as.integer(terra::values(actual)[order, ]$fid), 1:2),
            terra::same.crs(actual, expected),
            terra::same.crs(override, "EPSG:3857"),
            identical(terra::crds(override), terra::crds(actual)),
            identical(terra::crs(blank), ""),
            grepl("registered GeoPackage feature layer", read_error(
                terra::vect(conn, layer = "absent ' layer"))),
            grepl("exactly one", read_error(
                terra::vect(conn, query = "SELECT 1", layer = layer)))
        )

        DBI::dbBegin(conn)
        DBI::dbExecute(conn,
            "UPDATE \"survey points\" SET label = 'uncommitted' WHERE fid = 1")
        stopifnot("uncommitted" %in% terra::vect(conn, layer = layer)$label)
        DBI::dbExecute(conn,
            "UPDATE \"survey points\" SET geom = X'4750000B000000000101000000' WHERE fid = 1")
        stopifnot(grepl("result row [0-9]+: invalid GeoPackage envelope code",
            read_error(terra::vect(conn, layer = layer))))
        DBI::dbRollback(conn)
        stopifnot(DBI::dbIsValid(conn))

        sqlite <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
        on.exit(DBI::dbDisconnect(sqlite), add = TRUE)
        stopifnot(grepl("RSQLite GeoPackage.*'query'",
            read_error(terra::vect(sqlite, layer = layer))))
    })
} else {
    message("Skipping GeoPackage layer assertions: RSQLite is unavailable.")
}
