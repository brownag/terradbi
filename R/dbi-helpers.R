.dbi_backend <- function(conn) {
    if (inherits(conn, "PqConnection") || inherits(conn, "PostgreSQLConnection")) {
        return("postgis")
    }
    if (inherits(conn, "SQLiteConnection")) {
        return("sqlite")
    }
    if (inherits(conn, "duckdb_connection")) {
        return("duckdb")
    }
    "generic"
}

.validate_open_dbi <- function(conn, driver_label) {
    if (!inherits(conn, "DBIConnection") || !DBI::dbIsValid(conn)) {
        stop("Supply an open ", driver_label, " DBI connection.", call. = FALSE)
    }
    invisible(TRUE)
}

.parse_layer_name <- function(layer) {
    if (!is.character(layer) || length(layer) != 1L || is.na(layer) ||
        !nzchar(layer) || startsWith(layer, ".") || endsWith(layer, ".")) {
        stop("Supply a single layer name as 'table' or 'schema.table'.",
            call. = FALSE)
    }
    parts <- strsplit(layer, ".", fixed = TRUE)[[1L]]
    if (length(parts) > 2L || any(!nzchar(trimws(parts)))) {
        stop("Supply a single layer name as 'table' or 'schema.table'.",
            call. = FALSE)
    }
    if (length(parts) == 2L) {
        list(schema = parts[1L], table = parts[2L])
    } else {
        list(schema = NULL, table = parts[1L])
    }
}

.layer_id <- function(parsed) {
    if (is.null(parsed$schema)) {
        parsed$table
    } else {
        DBI::Id(schema = parsed$schema, table = parsed$table)
    }
}

.quote_layer_ref <- function(conn, parsed) {
    if (is.null(parsed$schema)) {
        as.character(DBI::dbQuoteIdentifier(conn, parsed$table))
    } else {
        as.character(DBI::dbQuoteIdentifier(conn,
            DBI::Id(schema = parsed$schema, table = parsed$table)))
    }
}

.select_geometry_column <- function(geom_cols, geom, layer, driver_label) {
    if (is.null(geom)) {
        if (length(geom_cols) == 0L) {
            stop(driver_label, " layer '", layer, "' has no geometry column.",
                call. = FALSE)
        }
        if (length(geom_cols) > 1L) {
            stop(driver_label, " layer '", layer,
                "' has multiple geometry columns (",
                paste(geom_cols, collapse = ", "), "). Specify 'geom'.",
                call. = FALSE)
        }
        return(geom_cols[1L])
    }
    if (!(geom %in% geom_cols)) {
        stop("Column '", geom, "' is not a geometry column in ", driver_label,
            " layer '", layer, "'.", call. = FALSE)
    }
    geom
}

.build_layer_query <- function(conn, parsed, columns, geom_cols, selected_geom,
                               geom_expr_fn) {
    if (!(selected_geom %in% columns)) {
        stop("Geometry column '", selected_geom, "' was not found in table '",
            parsed$table, "'.", call. = FALSE)
    }
    keep <- !(columns %in% geom_cols) | (columns == selected_geom)
    kept_cols <- columns[keep]
    select_parts <- vapply(kept_cols, function(col) {
        qcol <- as.character(DBI::dbQuoteIdentifier(conn, col))
        if (col == selected_geom) {
            geom_expr_fn(qcol)
        } else {
            qcol
        }
    }, character(1L), USE.NAMES = FALSE)
    paste("SELECT", paste(select_parts, collapse = ", "), "FROM",
        .quote_layer_ref(conn, parsed))
}

.assert_single_string <- function(value, arg) {
    if (!is.character(value) || length(value) != 1L ||
        is.na(value) || !nzchar(value)) {
        stop("Supply a single non-empty character string in '", arg, "'.",
            call. = FALSE)
    }
}

.assert_single_logical <- function(value, arg) {
    if (!is.logical(value) || length(value) != 1L || is.na(value)) {
        stop("Supply TRUE or FALSE for '", arg, "'.", call. = FALSE)
    }
}

.wkt_top_level_epsg <- function(text) {
    chars <- strsplit(text, "", fixed = TRUE)[[1L]]
    n <- length(chars)
    if (n == 0L) {
        return(0L)
    }
    depth <- 0L
    in_quote <- FALSE
    i <- 1L
    while (i <= n) {
        ch <- chars[i]
        if (ch == "\"") {
            if (in_quote && i < n && chars[i + 1L] == "\"") {
                i <- i + 2L
                next
            }
            in_quote <- !in_quote
        } else if (!in_quote) {
            if (ch == "[") {
                depth <- depth + 1L
            } else if (ch == "]") {
                depth <- depth - 1L
            } else if (depth == 1L && ch == "I" && i + 2L <= n &&
                chars[i + 1L] == "D" && chars[i + 2L] == "[") {
                prev_ok <- i == 1L || !grepl("[A-Za-z0-9_]", chars[i - 1L])
                if (prev_ok) {
                    j <- i + 3L
                    inner_depth <- 1L
                    inner_quote <- FALSE
                    while (j <= n && inner_depth > 0L) {
                        cj <- chars[j]
                        if (cj == "\"") {
                            if (inner_quote && j < n &&
                                chars[j + 1L] == "\"") {
                                j <- j + 2L
                                next
                            }
                            inner_quote <- !inner_quote
                        } else if (!inner_quote) {
                            if (cj == "[") {
                                inner_depth <- inner_depth + 1L
                            } else if (cj == "]") {
                                inner_depth <- inner_depth - 1L
                                if (inner_depth == 0L) {
                                    break
                                }
                            }
                        }
                        j <- j + 1L
                    }
                    if (inner_depth == 0L && j > i + 3L) {
                        inside <- paste(chars[seq.int(i + 3L, j - 1L)],
                            collapse = "")
                        parts <- regmatches(inside, regexec(
                            "^[[:space:]]*\"([^\"]+)\"[[:space:]]*,[[:space:]]*\"?([0-9]+)\"?[[:space:]]*$",
                            inside, perl = TRUE))[[1L]]
                        if (length(parts) == 3L &&
                            toupper(parts[2L]) == "EPSG") {
                            code <- suppressWarnings(as.integer(parts[3L]))
                            if (!is.na(code) && code > 0L) {
                                return(code)
                            }
                        }
                    }
                }
            }
        }
        i <- i + 1L
    }
    0L
}

.crs_to_srid <- function(crs_val) {
    if (inherits(crs_val, "SpatVector") || inherits(crs_val, "SpatRaster")) {
        info <- tryCatch(terra::crs(crs_val, describe = TRUE),
            error = function(e) NULL)
        if (!is.data.frame(info) || nrow(info) < 1L ||
            !("authority" %in% names(info)) || !("code" %in% names(info))) {
            return(0L)
        }
        authority <- info$authority[1L]
        code <- info$code[1L]
        if (is.na(authority) || is.na(code) ||
            toupper(trimws(as.character(authority))) != "EPSG") {
            return(0L)
        }
        code_num <- suppressWarnings(as.numeric(code))
        if (!is.finite(code_num) || code_num <= 0 ||
            code_num != floor(code_num) || code_num > .Machine$integer.max) {
            return(0L)
        }
        return(as.integer(code_num))
    }
    if (!is.character(crs_val) || length(crs_val) != 1L || is.na(crs_val)) {
        return(0L)
    }
    value <- trimws(crs_val)
    if (!nzchar(value)) {
        return(0L)
    }
    if (grepl("^EPSG:[[:space:]]*[0-9]+$", value, ignore.case = TRUE)) {
        code <- suppressWarnings(as.integer(
            sub("^EPSG:[[:space:]]*", "", value, ignore.case = TRUE)))
        if (!is.na(code) && code > 0L) {
            return(code)
        }
        return(0L)
    }
    .wkt_top_level_epsg(value)
}

.serialize_raster_blob <- function(x, filetype = "GTiff") {
    if (missing(x) || !inherits(x, "SpatRaster")) {
        stop("Supply a 'SpatRaster' object in 'x'.", call. = FALSE)
    }
    tmp_dir <- tempfile("terradbi_blob_")
    dir.create(tmp_dir)
    on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
    tmp <- file.path(tmp_dir, "raster")
    terra::writeRaster(x, tmp, filetype = filetype, overwrite = TRUE)
    size <- file.info(tmp)$size
    if (is.na(size) || size <= 0) {
        stop("Failed to read serialized raster bytes from temporary file.",
            call. = FALSE)
    }
    readBin(tmp, what = "raw", n = size)
}
