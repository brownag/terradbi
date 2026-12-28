.validate_postgis_raster_mode <- function(mode) {
    if (!is.numeric(mode) || is.complex(mode) || length(mode) != 1L ||
        is.na(mode) || !is.finite(mode) || mode != trunc(mode) ||
        !(mode %in% c(1, 2))) {
        stop("Supply 1L or 2L in 'mode'.", call. = FALSE)
    }
    as.integer(mode)
}

.validate_postgis_raster_where <- function(where) {
    if (is.null(where)) {
        return(NULL)
    }
    .assert_single_string(where, "where")
    where
}

.encode_postgis_dsn_value <- function(value, where = FALSE) {
    value <- as.character(value)
    if (length(value) != 1L || is.na(value)) {
        stop("Cannot encode a missing value in a GDAL PostGIS DSN.",
            call. = FALSE)
    }
    if (where) {
        if (grepl("\"", value, fixed = TRUE)) {
            stop("'where' cannot contain double quotes because GDAL's PG: ",
                "connection string parser converts them to single quotes; ",
                "use single-quoted SQL literals instead.", call. = FALSE)
        }
        value <- gsub("\\", "\\\\", value, fixed = TRUE)
        value <- gsub("'", "\\'", value, fixed = TRUE)
    } else {
        if (grepl("'", value, fixed = TRUE)) {
            stop("Cannot encode a single quote in a GDAL PostGIS DSN value.",
                call. = FALSE)
        }
        value <- gsub("\\", "\\\\", value, fixed = TRUE)
        value <- gsub("\"", "\\\"", value, fixed = TRUE)
    }
    paste0("'", value, "'")
}

.postgis_connection_info <- function(info, name) {
    if (!is.list(info) || !(name %in% names(info))) {
        return(NULL)
    }
    value <- info[[name]]
    if (is.null(value) || length(value) != 1L || is.na(value)) {
        return(NULL)
    }
    value <- as.character(value)
    if (!nzchar(value)) {
        return(NULL)
    }
    value
}

.postgis_raster_dsn <- function(conn, layer, mode = 2L, where = NULL) {
    .validate_open_dbi(conn, "PostGIS")
    parsed <- .parse_layer_name(layer)
    mode <- .validate_postgis_raster_mode(mode)
    where <- .validate_postgis_raster_where(where)

    schema_cond <- if (is.null(parsed$schema)) {
        "r_table_schema = current_schema()"
    } else {
        paste("r_table_schema =", DBI::dbQuoteString(conn, parsed$schema))
    }
    table_cond <- paste("r_table_name =", DBI::dbQuoteString(conn, parsed$table))
    registered <- DBI::dbGetQuery(conn, paste(
        "SELECT r_table_schema, r_table_name FROM raster_columns WHERE",
        schema_cond, "AND", table_cond))
    if (!is.data.frame(registered) || nrow(registered) < 1L) {
        stop("No registered PostGIS raster table named '", layer,
            "' was found in raster_columns. Check that the raster table ",
            "exists and is registered.", call. = FALSE)
    }

    info <- tryCatch(DBI::dbGetInfo(conn), error = function(e) list())
    dbname <- .postgis_connection_info(info, "dbname")
    if (is.null(dbname)) {
        stop("Connection metadata must include a non-empty 'dbname' to ",
            "build a GDAL PG: DSN.", call. = FALSE)
    }
    host <- .postgis_connection_info(info, "host")
    port <- .postgis_connection_info(info, "port")
    user <- .postgis_connection_info(info, "username")
    if (is.null(user)) {
        user <- .postgis_connection_info(info, "user")
    }
    schema <- parsed$schema

    parts <- paste0("dbname=", .encode_postgis_dsn_value(dbname))
    if (!is.null(host)) {
        parts <- c(parts, paste0("host=", .encode_postgis_dsn_value(host)))
    }
    if (!is.null(port)) {
        parts <- c(parts, paste0("port=", .encode_postgis_dsn_value(port)))
    }
    if (!is.null(user)) {
        parts <- c(parts, paste0("user=", .encode_postgis_dsn_value(user)))
    }
    if (!is.null(schema)) {
        parts <- c(parts, paste0("schema=", .encode_postgis_dsn_value(schema)))
    }
    parts <- c(parts,
        paste0("table=", .encode_postgis_dsn_value(parsed$table)),
        paste0("mode=", .encode_postgis_dsn_value(as.character(mode))))
    if (!is.null(where)) {
        parts <- c(parts,
            paste0("where=", .encode_postgis_dsn_value(where, where = TRUE)))
    }
    paste0("PG:", paste(parts, collapse = " "))
}

.rast_from_postgis <- function(conn, layer, mode = 2L, where = NULL) {
    dsn <- .postgis_raster_dsn(conn, layer, mode = mode, where = where)
    tryCatch(terra::rast(dsn), error = function(e) {
        stop("Cannot open PostGIS raster layer '", layer,
            "' via GDAL PG: handoff. GDAL reads credentials from PGPASSWORD, ",
            "~/.pgpass, or pg_service.conf; dbGetInfo() does not expose ",
            "passwords. Alternatively supply 'query = ...' with ",
            "ST_AsGDALRaster() to read raster bytes as a BLOB. GDAL error: ",
            conditionMessage(e), call. = FALSE)
    })
}
