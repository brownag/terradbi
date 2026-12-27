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

        point_wkb_be <- function(x, y) {
            c(as.raw(c(0, 0, 0, 0, 1)),
              writeBin(c(x, y), raw(), size = 8L, endian = "big"))
        }
        multipoint_wkb <- function(coords) {
            pts <- unlist(lapply(coords, function(xy) point_wkb(xy[1L], xy[2L])),
                use.names = FALSE)
            c(as.raw(c(1, 4, 0, 0, 0)),
              writeBin(length(coords), raw(), size = 4L, endian = "little"), pts)
        }
        truncated_point_wkb <- as.raw(c(1, 1, 0, 0, 0, 0, 0, 0))

        DBI::dbExecute(conn,
            "CREATE TEMP TABLE bulk_features (id INTEGER, label TEXT, shape BLOB)")
        DBI::dbExecute(conn, "INSERT INTO bulk_features VALUES (?, ?, ?)",
            params = list(1:5, c("le", "be", "mp", "empty", "bad_payload"),
                list(point_wkb(1, 2), point_wkb_be(3, 4),
                    multipoint_wkb(list(c(5, 6), c(7, 8))),
                    point_wkb(NaN, NaN), truncated_point_wkb)))

        mixed_pts <- read_query(
            "SELECT id, label, shape FROM bulk_features WHERE id <= 4 ORDER BY id")
        mixed_wkt <- terra::geom(mixed_pts, wkt = TRUE)
        stopifnot(
            nrow(mixed_pts) == 4L,
            identical(terra::geomtype(mixed_pts), "points"),
            identical(mixed_wkt[1:3], c("POINT (1 2)", "POINT (3 4)",
                "MULTIPOINT ((5 6), (7 8))")),
            grepl("EMPTY$", mixed_wkt[4L]),
            identical(mixed_pts$id, 1:4),
            grepl("row 2: return standard WKB", query_error(
                "SELECT shape FROM bulk_features WHERE id IN (1, 5) ORDER BY id")),
            grepl("row 3: return standard WKB", query_error(paste(
                "SELECT shape FROM features WHERE id IN (1, 7)",
                "UNION ALL SELECT shape FROM bulk_features WHERE id = 5")))
        )

        n_bulk <- 200L
        bulk_ids <- seq_len(n_bulk)
        DBI::dbExecute(conn,
            "CREATE TEMP TABLE many_points (id INTEGER, shape BLOB)")
        DBI::dbExecute(conn, "INSERT INTO many_points VALUES (?, ?)",
            params = list(bulk_ids, lapply(bulk_ids, function(i) {
                point_wkb(as.double(i), as.double(i) * 2.0)
            })))
        many <- read_query("SELECT id, shape FROM many_points ORDER BY id")
        stopifnot(
            nrow(many) == n_bulk,
            identical(many$id, bulk_ids),
            identical(unname(terra::crds(many)),
                cbind(as.double(bulk_ids), as.double(bulk_ids) * 2.0))
        )

        to_hex <- function(raw_vec) {
            paste(sprintf("%02x", as.integer(raw_vec)), collapse = "")
        }
        point_z_ewkb <- function(x, y, z) {
            c(as.raw(c(1, 1, 0, 0, 0x80)),
              writeBin(c(x, y, z), raw(), size = 8L, endian = "little"))
        }

        DBI::dbExecute(conn,
            "CREATE TEMP TABLE hex_features (id INTEGER, label TEXT, shape_hex TEXT)")
        DBI::dbExecute(conn, "INSERT INTO hex_features VALUES (?, ?, ?)",
            params = list(1:5, c("plain", "0x", "0X", "\\x", "ewkb"), c(
                toupper(to_hex(point_wkb(1, 2))),
                paste0("0x", to_hex(point_wkb(3, 4))),
                paste0("0X", to_hex(point_wkb(5, 6))),
                paste0("\\x", to_hex(point_wkb(7, 8))),
                to_hex(point_z_ewkb(9, 10, 11))
            )))

        hex_2d <- read_query(
            "SELECT id, label, shape_hex FROM hex_features WHERE id <= 4 ORDER BY id",
            geom = "shape_hex")
        hex_ewkb <- read_query(
            "SELECT id, shape_hex FROM hex_features WHERE id = 5",
            geom = "shape_hex")
        hex_empty <- read_query(
            "SELECT id, label, shape_hex FROM hex_features WHERE 0",
            geom = "shape_hex")
        stopifnot(
            nrow(hex_2d) == 4L,
            identical(terra::geom(hex_2d, wkt = TRUE), c(
                "POINT (1 2)", "POINT (3 4)", "POINT (5 6)", "POINT (7 8)"
            )),
            terra::same.crs(hex_2d, actual),
            identical(terra::values(hex_2d), data.frame(
                id = 1:4, label = c("plain", "0x", "0X", "\\x"))),
            identical(terra::geom(hex_ewkb, wkt = TRUE), "POINT Z (9 10 11)"),
            nrow(hex_empty) == 0L,
            terra::same.crs(hex_empty, actual),
            identical(terra::values(hex_empty),
                data.frame(id = integer(), label = character())),
            grepl("found 0.*'geom'",
                query_error("SELECT id, shape_hex FROM hex_features"))
        )

        prefixes <- c("", "0x", "0X", "\\x")
        DBI::dbExecute(conn,
            "CREATE TEMP TABLE many_hex_points (id INTEGER, shape_hex TEXT)")
        DBI::dbExecute(conn, "INSERT INTO many_hex_points VALUES (?, ?)",
            params = list(bulk_ids, vapply(bulk_ids, function(i) {
                prefix <- prefixes[((i - 1L) %% length(prefixes)) + 1L]
                paste0(prefix, to_hex(point_wkb(as.double(i), as.double(i) * 3.0)))
            }, character(1L))))
        many_hex <- read_query(
            "SELECT id, shape_hex FROM many_hex_points ORDER BY id",
            geom = "shape_hex")
        stopifnot(
            nrow(many_hex) == n_bulk,
            identical(many_hex$id, bulk_ids),
            terra::same.crs(many_hex, actual),
            identical(unname(terra::crds(many_hex)),
                cbind(as.double(bulk_ids), as.double(bulk_ids) * 3.0))
        )

        DBI::dbExecute(conn,
            "CREATE TEMP TABLE bad_hex_features (id INTEGER, shape_hex TEXT)")
        DBI::dbExecute(conn, "INSERT INTO bad_hex_features VALUES (?, ?)",
            params = list(1:7, c(
                NA_character_,
                "",
                "0x",
                "010",
                "0x123",
                "01zz",
                "0x01 02"
            )))

        valid_hex_row <- paste0("'", to_hex(point_wkb(1, 2)), "'")
        line_hex_row <- paste0("'", to_hex(as.raw(c(1, 2, rep(0, 7)))), "'")
        stopifnot(
            grepl("^WKB column 'shape_hex', result row 1: SQL NULL",
                query_error("SELECT shape_hex FROM bad_hex_features WHERE id = 1",
                    "shape_hex")),
            grepl("^WKB column 'shape_hex', result row 2: SQL NULL",
                query_error(paste(
                    "SELECT", valid_hex_row, "AS shape_hex",
                    "UNION ALL SELECT shape_hex FROM bad_hex_features WHERE id = 1"),
                    "shape_hex")),
            grepl("^WKB column 'shape_hex', result row 1: expected a nonempty hex WKB string",
                query_error("SELECT shape_hex FROM bad_hex_features WHERE id = 2",
                    "shape_hex")),
            grepl("^WKB column 'shape_hex', result row 2: expected a nonempty hex WKB string",
                query_error(paste(
                    "SELECT", valid_hex_row, "AS shape_hex",
                    "UNION ALL SELECT shape_hex FROM bad_hex_features WHERE id = 3"),
                    "shape_hex")),
            grepl("^WKB column 'shape_hex', result row 1: odd-length hex WKB string",
                query_error("SELECT shape_hex FROM bad_hex_features WHERE id = 4",
                    "shape_hex")),
            grepl("^WKB column 'shape_hex', result row 2: odd-length hex WKB string",
                query_error(paste(
                    "SELECT", valid_hex_row, "AS shape_hex",
                    "UNION ALL SELECT shape_hex FROM bad_hex_features WHERE id = 5"),
                    "shape_hex")),
            grepl("^WKB column 'shape_hex', result row 1: invalid hex character",
                query_error("SELECT shape_hex FROM bad_hex_features WHERE id = 6",
                    "shape_hex")),
            grepl("^WKB column 'shape_hex', result row 2: invalid hex character",
                query_error(paste(
                    "SELECT", valid_hex_row, "AS shape_hex",
                    "UNION ALL SELECT shape_hex FROM bad_hex_features WHERE id = 7"),
                    "shape_hex")),
            grepl("^WKB column 'shape_hex', result row 1: return standard WKB",
                query_error("SELECT '0101' AS shape_hex", "shape_hex")),
            grepl("^WKB column 'shape_hex', result row 2 has a different geometry family",
                query_error(paste(
                    "SELECT", valid_hex_row, "AS shape_hex",
                    "UNION ALL SELECT", line_hex_row, "AS shape_hex"),
                    "shape_hex"))
        )
    })
} else {
    message("Skipping SQLite query assertions: RSQLite is unavailable.")
}
