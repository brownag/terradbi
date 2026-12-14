ordinary <- terra::vect("POINT (3 4)", crs = "EPSG:4326")
library(terradbi)
ordinary_after <- terra::vect("POINT (3 4)", crs = "EPSG:4326")
stopifnot(
    identical(terra::crds(ordinary_after), terra::crds(ordinary)),
    terra::same.crs(ordinary_after, ordinary)
)

if (requireNamespace("RSQLite", quietly = TRUE)) {
    local({
        point_wkb <- function(x, y) {
            header <- as.raw(c(1, 1, 0, 0, 0))
            c(header, writeBin(c(x, y), raw(), size = 8L, endian = "little"))
        }

        conn <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
        on.exit(DBI::dbDisconnect(conn))
        DBI::dbExecute(conn,
            "CREATE TEMP TABLE features (id INTEGER, label TEXT, shape BLOB)")
        DBI::dbExecute(conn, "INSERT INTO features VALUES (?, ?, ?)",
            params = list(1:2, c("first", "second"),
                list(point_wkb(10, 20), point_wkb(30, 40))))

        actual <- terra::vect(conn,
            query = "SELECT id, label, shape FROM features ORDER BY id DESC",
            geom = "shape", crs = "EPSG:4326")
        expected <- terra::vect(c("POINT (30 40)", "POINT (10 20)"),
            crs = "EPSG:4326")

        stopifnot(
            inherits(actual, "SpatVector"),
            identical(terra::crds(actual), terra::crds(expected)),
            terra::same.crs(actual, expected),
            identical(terra::values(actual),
                data.frame(id = 2:1, label = c("second", "first"))),
            DBI::dbIsValid(conn)
        )
    })
} else {
    message("Skipping SQLite query assertions: RSQLite is unavailable.")
}
