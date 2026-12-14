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

        read_query <- function(sql, geom = NULL) {
            terra::vect(conn, query = sql, geom = geom, crs = "EPSG:4326")
        }
        query_error <- function(sql, geom = NULL) {
            error <- tryCatch(read_query(sql, geom), error = identity)
            stopifnot(inherits(error, "error"))
            conditionMessage(error)
        }

        sql <- "SELECT id, label, shape FROM features ORDER BY id DESC"
        inferred <- terra::vect(conn, query = sql, crs = "EPSG:4326")
        empty <- read_query("SELECT id, label, shape FROM features WHERE 0")
        multiple <- "SELECT id, shape, shape AS other FROM features ORDER BY id DESC"
        chosen <- read_query(multiple, "shape")
        stopifnot(
            identical(terra::crds(inferred), terra::crds(actual)),
            identical(terra::values(inferred), terra::values(actual)),
            nrow(empty) == 0L,
            terra::same.crs(empty, actual),
            identical(terra::values(empty),
                data.frame(id = integer(), label = character())),
            grepl("found 2.*'geom'", query_error(multiple)),
            grepl("found 0.*'geom'", query_error("SELECT id FROM features")),
            identical(terra::crds(chosen), terra::crds(actual)),
            identical(terra::values(chosen)$id, 2:1),
            grepl("unique SQL alias",
                query_error("SELECT shape, shape FROM features", "shape"))
        )

        DBI::dbExecute(conn, "INSERT INTO features VALUES (?, ?, ?)",
            params = list(3:7, c("null", "zero-byte", "truncated", "empty point",
                "empty line"), list(NULL, raw(), as.raw(c(1, 1)),
                point_wkb(NaN, NaN), as.raw(c(1, 2, rep(0, 7))))))

        with_empty <- read_query(paste(
            "SELECT id, label, shape FROM features WHERE id IN (1, 2, 6)",
            "ORDER BY CASE id WHEN 6 THEN 2 WHEN 2 THEN 3 ELSE 1 END"
        ))
        wkt <- terra::geom(with_empty, wkt = TRUE)
        bad_sql <- "SELECT * FROM missing_table"
        dbi_error <- tryCatch(DBI::dbGetQuery(conn, bad_sql),
            error = conditionMessage)
        stopifnot(
            nrow(with_empty) == 3L,
            identical(wkt[c(1, 3)], c("POINT (10 20)", "POINT (30 40)")),
            grepl("EMPTY$", wkt[2]),
            identical(terra::values(with_empty), data.frame(
                id = c(1L, 6L, 2L), label = c("first", "empty point", "second"))),
            grepl("row 2: SQL NULL", query_error(paste(
                "SELECT shape FROM features WHERE id IN (1, 3) ORDER BY id"))),
            grepl("row 1: SQL NULL", query_error("SELECT NULL AS shape", "shape")),
            grepl("row 1: expected a nonempty raw blob",
                query_error("SELECT shape FROM features WHERE id = 4")),
            grepl("row 1: expected a nonempty raw blob",
                query_error("SELECT id AS shape FROM features", "shape")),
            grepl("row 1: return standard WKB",
                query_error("SELECT shape FROM features WHERE id = 5")),
            grepl("row 2 has a different geometry family", query_error(paste(
                "SELECT shape FROM features WHERE id IN (1, 7) ORDER BY id"))),
            grepl("row 2 has a different geometry family", query_error(paste(
                "SELECT shape FROM features WHERE id IN (1, 7) ORDER BY id DESC"))),
            identical(query_error(bad_sql), dbi_error),
            DBI::dbIsValid(conn),
            identical(DBI::dbGetQuery(conn, "SELECT COUNT(*) AS n FROM features")$n,
                7L)
        )
    })
} else {
    message("Skipping SQLite query assertions: RSQLite is unavailable.")
}
