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
