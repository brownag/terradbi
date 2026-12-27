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

.validate_geom_arg <- function(geom) {
    if (!is.null(geom) && (!is.character(geom) || length(geom) != 1L ||
        is.na(geom) || !nzchar(geom))) {
        stop("Supply the name of the geometry column in 'geom'.", call. = FALSE)
    }
    invisible(TRUE)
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

.quote_layer_ref <- function(conn, parsed) {
    if (is.null(parsed$schema)) {
        as.character(DBI::dbQuoteIdentifier(conn, parsed$table))
    } else {
        as.character(DBI::dbQuoteIdentifier(conn,
            DBI::Id(schema = parsed$schema, table = parsed$table)))
    }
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

duckdb_ensure_spatial <- function(conn) {
    .validate_open_dbi(conn, "DuckDB")
    tryCatch(
        DBI::dbExecute(conn, "LOAD spatial"),
        error = function(e) {
            stop("Failed to load the DuckDB 'spatial' extension. ",
                "Install it first (for example, DBI::dbExecute(conn, ",
                "\"INSTALL spatial\")) before reading or writing DuckDB ",
                "spatial layers. Original error: ", conditionMessage(e),
                call. = FALSE)
        }
    )
    invisible(TRUE)
}

duckdb_layer <- function(conn, layer, geom = NULL) {
    .validate_open_dbi(conn, "DuckDB")
    parsed <- .parse_layer_name(layer)
    .validate_geom_arg(geom)
    duckdb_ensure_spatial(conn)

    schema_cond <- if (is.null(parsed$schema)) {
        "table_schema = current_schema()"
    } else {
        paste("table_schema =", DBI::dbQuoteString(conn, parsed$schema))
    }
    table_cond <- paste("table_name =", DBI::dbQuoteString(conn, parsed$table))
    sql <- paste(
        "SELECT column_name, data_type",
        "FROM information_schema.columns",
        "WHERE table_catalog = current_database()",
        "AND", schema_cond,
        "AND", table_cond,
        "ORDER BY ordinal_position"
    )
    cols <- DBI::dbGetQuery(conn, sql)
    if (nrow(cols) == 0L) {
        stop("DuckDB layer '", layer, "' was not found.", call. = FALSE)
    }

    geom_cols <- cols$column_name[toupper(cols$data_type) == "GEOMETRY"]
    selected_geom <- .select_geometry_column(geom_cols, geom, layer, "DuckDB")
    query <- .build_layer_query(conn, parsed, cols$column_name, geom_cols,
        selected_geom, function(qcol) paste0("ST_AsWKB(", qcol, ") AS ", qcol))

    list(geom = selected_geom, crs = "", query = query)
}
