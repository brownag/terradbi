library(DBI)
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

local({
    if (!methods::isClass("PqConnection")) {
        methods::setClass("PqConnection",
            slots = c(state = "environment"),
            contains = "DBIConnection"
        )
        on.exit(methods::removeClass("PqConnection"), add = TRUE)
        mock_class <- "PqConnection"
    } else {
        methods::setClass("TerradbiMockPqRasterConnection",
            slots = c(state = "environment"),
            contains = "PqConnection"
        )
        on.exit(methods::removeClass("TerradbiMockPqRasterConnection"),
            add = TRUE)
        mock_class <- "TerradbiMockPqRasterConnection"
    }

    methods::setMethod("dbIsValid", mock_class,
        function(dbObj, ...) isTRUE(dbObj@state$valid)
    )
    methods::setMethod("dbGetInfo", mock_class,
        function(dbObj, ...) dbObj@state$info
    )
    methods::setMethod("dbGetQuery",
        methods::signature(conn = mock_class, statement = "character"),
        function(conn, statement, ...) {
            conn@state$queries <- c(conn@state$queries, statement)
            conn@state$query_handler(statement)
        }
    )

    make_pq <- function(info = list(dbname = "mydb"),
                          valid = TRUE,
                          query_handler = pg_handler) {
        st <- new.env(parent = emptyenv())
        st$valid <- valid
        st$info <- info
        st$queries <- character()
        st$query_handler <- query_handler
        methods::new(mock_class, state = st)
    }

    pg_handler <- function(sql) {
        if (!grepl("FROM raster_columns", sql, fixed = TRUE)) {
            stop("Unexpected SQL in mock PqConnection: ", sql, call. = FALSE)
        }
        if (grepl("r_table_schema = current_schema\\(\\)", sql) &&
            grepl("r_table_name = 'elev'", sql, fixed = TRUE)) {
            return(data.frame(
                r_table_schema = "public",
                r_table_name = "elev",
                stringsAsFactors = FALSE
            ))
        }
        if (grepl("r_table_schema = 'analytics'", sql, fixed = TRUE) &&
            grepl("r_table_name = 'dem'", sql, fixed = TRUE)) {
            return(data.frame(
                r_table_schema = "analytics",
                r_table_name = "dem",
                stringsAsFactors = FALSE
            ))
        }
        data.frame(
            r_table_schema = character(),
            r_table_name = character(),
            stringsAsFactors = FALSE
        )
    }

    # DSN construction, metadata extraction, and quoting
    local({
        info <- list(
            dbname = "mydb",
            host = "db.example",
            port = 5432L,
            user = "alice",
            username = "alice_user",
            password = "supersecret"
        )
        pq <- make_pq(info = info)

        dsn <- terradbi:::.postgis_raster_dsn(pq, "elev")
        stopifnot(identical(dsn,
            paste0("PG:dbname='mydb' host='db.example' port='5432' ",
                "user='alice_user' table='elev' mode='2'")))
        stopifnot(!grepl("supersecret", dsn, fixed = TRUE))
        stopifnot(!grepl("password", dsn, fixed = TRUE))
        stopifnot(length(pq@state$queries) == 1L)
        stopifnot(grepl("r_table_schema = current_schema\\(\\)", pq@state$queries))
        stopifnot(grepl("r_table_name = 'elev'", pq@state$queries, fixed = TRUE))

        dsn_schema <- terradbi:::.postgis_raster_dsn(pq, "analytics.dem")
        stopifnot(identical(dsn_schema,
            paste0("PG:dbname='mydb' host='db.example' port='5432' ",
                "user='alice_user' schema='analytics' table='dem' mode='2'")))

        dsn_mode1 <- terradbi:::.postgis_raster_dsn(pq, "elev", mode = 1L)
        stopifnot(grepl(" mode='1'", dsn_mode1, fixed = TRUE))
        dsn_mode_double <- terradbi:::.postgis_raster_dsn(pq, "elev", mode = 2)
        stopifnot(grepl(" mode='2'", dsn_mode_double, fixed = TRUE))

        dsn_where <- terradbi:::.postgis_raster_dsn(pq, "elev",
            where = "band = 1 AND label = 'O''Brien'")
        stopifnot(identical(dsn_where,
            paste0("PG:dbname='mydb' host='db.example' port='5432' ",
                "user='alice_user' table='elev' mode='2' ",
                "where='band = 1 AND label = \\'O\\'\\'Brien\\''")))
        stopifnot(!grepl("password", dsn_where, ignore.case = TRUE))

        # Username falls back to 'user' and empty optional metadata is omitted.
        fallback <- make_pq(info = list(
            dbname = "mydb",
            host = "",
            port = NA_integer_,
            username = NULL,
            user = "bob"
        ))
        dsn_fallback <- terradbi:::.postgis_raster_dsn(fallback, "elev")
        stopifnot(identical(dsn_fallback,
            "PG:dbname='mydb' user='bob' table='elev' mode='2'"))

        minimal <- make_pq(info = list(dbname = "onlydb"))
        stopifnot(identical(
            terradbi:::.postgis_raster_dsn(minimal, "elev"),
            "PG:dbname='onlydb' table='elev' mode='2'"))

        # Double-quoted SQL identifiers cannot be preserved in GDAL's where
        # parser (ReplaceQuotes maps every " to '), so reject them explicitly.
        expect_error_match(
            terradbi:::.postgis_raster_dsn(pq, "elev",
                where = 'label = "some value"'),
            "double quotes")
        expect_error_match(
            terradbi:::.postgis_raster_dsn(
                make_pq(info = list(dbname = "my'db")), "elev"),
            "single quote")
    })

    # Validation and error paths
    local({
        pq <- make_pq(info = list(dbname = "mydb"))

        for (bad_mode in list(0L, 3L, 1.5, "2", TRUE, NA_integer_,
            c(1L, 2L), NULL, NA_real_, Inf)) {
            expect_error_match(
                terradbi:::.postgis_raster_dsn(pq, "elev", mode = bad_mode),
                "Supply 1L or 2L in 'mode'")
        }
        for (bad_where in list("", NA_character_, c("a", "b"), 1L,
            character(0), TRUE)) {
            expect_error_match(
                terradbi:::.postgis_raster_dsn(pq, "elev", where = bad_where),
                "single non-empty character string in 'where'")
        }

        closed <- make_pq(info = list(dbname = "mydb"), valid = FALSE)
        expect_error_match(
            terradbi:::.postgis_raster_dsn(closed, "elev"),
            "open PostGIS DBI connection")
        expect_error_match(
            terradbi:::.postgis_raster_dsn("not a connection", "elev"),
            "open PostGIS DBI connection")

        expect_error_match(
            terradbi:::.postgis_raster_dsn(pq, "a.b.c"),
            "single layer name")
        expect_error_match(
            terradbi:::.postgis_raster_dsn(pq, ""),
            "single layer name")

        expect_error_match(
            terradbi:::.postgis_raster_dsn(pq, "absent"),
            "No registered PostGIS raster table named 'absent'")
        expect_error_match(
            terradbi:::.postgis_raster_dsn(pq, "analytics.absent"),
            "raster_columns")

        no_db <- make_pq(info = list(host = "db.example"))
        expect_error_match(
            terradbi:::.postgis_raster_dsn(no_db, "elev"),
            "non-empty 'dbname'")
    })

    # Query path and non-PostGIS rejection
    local({
        methods::setClass("TerradbiNonPostgisRasterConn",
            contains = "DBIConnection")
        on.exit(methods::removeClass("TerradbiNonPostgisRasterConn"),
            add = TRUE)
        non_pg <- methods::new("TerradbiNonPostgisRasterConn")

        expect_error_match(
            terra::rast(non_pg, layer = "elev", mode = 1L),
            "mode.*PostGIS")
        expect_error_match(
            terra::rast(non_pg, layer = "elev", where = "x = 1"),
            "where.*PostGIS")
        expect_error_match(
            terra::rast(non_pg, query = "SELECT 1", mode = 1L),
            "mode.*where.*PostGIS|PostGIS.*mode")
        expect_error_match(
            terra::rast(non_pg, query = "SELECT 1", where = "x = 1"),
            "mode.*where.*PostGIS|PostGIS.*mode")
        expect_error_match(
            terra::rast(non_pg, query = "SELECT 1", mode = "2"),
            "Supply 1L or 2L in 'mode'")
    })

    # GDAL error wrapping includes actionable credential and query hints
    local({
        pq <- make_pq(
            info = list(
                dbname = "terradbi_missing_db",
                host = "127.0.0.1",
                port = 1L,
                user = "terradbi"
            )
        )
        err <- tryCatch(
            terra::rast(pq, layer = "elev"),
            error = identity
        )
        stopifnot(inherits(err, "error"))
        msg <- conditionMessage(err)
        stopifnot(
            grepl("PGPASSWORD", msg, fixed = TRUE),
            grepl("~/.pgpass", msg, fixed = TRUE),
            grepl("pg_service.conf", msg, fixed = TRUE),
            grepl("query = ...", msg, fixed = TRUE),
            grepl("ST_AsGDALRaster()", msg, fixed = TRUE),
            grepl("GDAL error:", msg, fixed = TRUE)
        )
    })

    message("PostGIS raster assertions passed.")
})
