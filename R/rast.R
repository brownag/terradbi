.geopackage_require_tiles <- function(conn, layer, tables = NULL,
    allow_missing = FALSE) {
    if (is.null(tables)) {
        tables <- DBI::dbGetQuery(conn,
            "SELECT name FROM main.sqlite_master WHERE type = 'table'")$name
    }
    if (!(layer %in% tables)) {
        if (allow_missing) {
            return(invisible(NULL))
        }
        stop("GeoPackage raster table '", layer,
            "' is missing or incomplete (no tiles).", call. = FALSE)
    }
    quoted_layer <- DBI::dbQuoteIdentifier(conn, layer)
    tiles <- DBI::dbGetQuery(conn,
        paste0("SELECT 1 FROM main.", quoted_layer, " LIMIT 1"))
    if (nrow(tiles) == 0L) {
        stop("GeoPackage raster table '", layer,
            "' contains no tiles (empty or incomplete raster layer).",
            call. = FALSE)
    }
    invisible(NULL)
}

.rast_from_layer <- function(x, layer, mode = 2L, where = NULL) {
    if (.dbi_backend(x) == "postgis") {
        return(.rast_from_postgis(x, layer, mode = mode, where = where))
    }
    mode <- .validate_postgis_raster_mode(mode)
    if (!identical(mode, 2L)) {
        stop("Use mode = 2L for non-PostGIS raster layers; alternative ",
            "'mode' values are supported only for PostGIS raster layers.",
            call. = FALSE)
    }
    if (!is.null(where)) {
        stop("'where' is supported only for PostGIS raster layers.",
            call. = FALSE)
    }
    if (!is.character(layer) || length(layer) != 1L ||
        is.na(layer) || !nzchar(layer)) {
        stop("Supply a single GeoPackage raster table name in 'layer'.",
            call. = FALSE)
    }
    source_error <- "Use an open RSQLite connection to a file-backed GeoPackage."
    path <- .geopackage_main_path(x, source_error)
    tables <- DBI::dbGetQuery(x,
        "SELECT name FROM main.sqlite_master WHERE type = 'table'")$name
    if (!all(c("gpkg_contents", "gpkg_spatial_ref_sys") %in% tables)) {
        stop(source_error, call. = FALSE)
    }
    contents <- DBI::dbGetQuery(x,
        "SELECT data_type FROM main.gpkg_contents WHERE table_name = ?",
        params = list(layer))
    if (identical(contents$data_type, "features")) {
        stop("GeoPackage layer '", layer, "' is a vector layer. ",
            "Use terra::vect() to read it.", call. = FALSE)
    }
    if (!("gpkg_tile_matrix_set" %in% tables) ||
        !any(contents$data_type %in% c("tiles", "2d-gridded-coverage")) ||
        nrow(DBI::dbGetQuery(x, paste(
            "SELECT table_name FROM main.gpkg_tile_matrix_set",
            "WHERE table_name = ?"), params = list(layer))) != 1L) {
        stop("No registered GeoPackage raster table named '", layer,
            "'. Check the exact raster table name.", call. = FALSE)
    }
    .geopackage_require_tiles(x, layer, tables = tables, allow_missing = TRUE)

    tryCatch(terra::rast(path, opts = paste0("TABLE=", layer)),
        error = function(e) {
            stop("Cannot open GeoPackage raster table '", layer,
                "'. Check that the raster is committed and readable by GDAL: ",
                conditionMessage(e), call. = FALSE)
        })
}

.decode_query_raster <- function(value, column, row) {
    location <- paste0("Raster BLOB column '", column, "', result row ",
        row, ": ")
    if (is.null(value) ||
        (is.atomic(value) && length(value) == 1L && is.na(value))) {
        stop(location, "SQL NULL raster BLOB.", call. = FALSE)
    }
    if (!is.raw(value) || !length(value)) {
        stop(location, "expected a nonempty raw raster BLOB.", call. = FALSE)
    }
    tryCatch({
        raw_method <- methods::selectMethod(terra::rast, "raw",
            optional = TRUE, useInherited = FALSE)
        if (!is.null(raw_method)) {
            raster <- terra::rast(value)
            if (!all(terra::inMemory(raster))) {
                raster <- terra::toMemory(raster)
            }
            raster
        } else {
            tmp <- tempfile()
            on.exit(unlink(tmp), add = TRUE)
            writeBin(value, tmp)
            terra::toMemory(terra::rast(tmp))
        }
    }, error = function(e) {
        stop(location, "cannot decode raster BLOB: ",
            conditionMessage(e), call. = FALSE)
    })
}

.rast_from_query <- function(x, query) {
    if (!is.character(query) || length(query) != 1L ||
        is.na(query) || !nzchar(query)) {
        stop("Supply a single SQL statement in 'query'.", call. = FALSE)
    }
    result <- DBI::dbGetQuery(x, query)
    if (nrow(result) == 0L) {
        stop("Raster query returned 0 rows.", call. = FALSE)
    }
    candidates <- which(vapply(result, function(column) {
        inherits(column, "blob") || (is.list(column) &&
            any(vapply(column, is.raw, logical(1L))) &&
            all(vapply(column, function(value) {
                is.raw(value) || is.null(value)
            }, logical(1L))))
    }, logical(1L)))
    if (length(candidates) != 1L) {
        stop("Expected one candidate raster BLOB column; found ",
            length(candidates), ".", call. = FALSE)
    }
    col_name <- names(result)[candidates]
    blobs <- as.list(result[[candidates]])
    rasters <- lapply(seq_along(blobs), function(row) {
        .decode_query_raster(blobs[[row]], col_name, row)
    })
    if (length(rasters) == 1L) {
        return(rasters[[1L]])
    }
    terra::sprc(rasters)
}

#' Read a GeoPackage or PostGIS raster layer or raster BLOB query from a DBI
#' connection
#'
#' After loading terradbi, call [terra::rast()] with an open DBI connection and
#' exactly one of `layer` or `query`. With `layer`, `x` may be an open RSQLite
#' connection to a file-backed GeoPackage or an open PostGIS connection
#' (`PqConnection`). For GeoPackage, `layer` must be the exact name of a
#' registered raster table (`gpkg_contents` and `gpkg_tile_matrix_set`); if the
#' tile table exists in `main`, it must contain at least one tile (zero-tile
#' tables from empty or interrupted writes are rejected). GDAL opens the file
#' separately and reads committed raster data, so keep the GeoPackage file
#' available while using the returned raster.
#'
#' For PostGIS connections, `layer` is `"table"` or `"schema.table"` and must
#' be registered in `raster_columns`. `terradbi` builds a GDAL `PG:` DSN from
#' `DBI::dbGetInfo()` (`dbname`, and optional `host`, `port`, `username`/`user`,
#' and schema) and opens it with [terra::rast()]. `mode = 2L` (the default)
#' reads the raster using regular blocking; `mode = 1L` reads one raster per
#' row when the table was loaded with `raster2pgsql -t` style one-row rasters.
#' `where` optionally supplies a SQL filter expression. `mode` and `where` are
#' supported only for PostGIS layers; when `query` is supplied, `mode` must be
#' `2L` and `where` must be `NULL`.
#'
#' `DBI::dbGetInfo()` does not expose passwords, so GDAL obtains PostGIS
#' credentials from `PGPASSWORD`, `~/.pgpass`, or `pg_service.conf`; if those
#' are unavailable, use `query = ...` with `ST_AsGDALRaster()` to read raster
#' bytes as a BLOB instead. In the GDAL `PG:` DSN parser, double quotes in
#' `where` are converted to single quotes, so `where` expressions containing
#' `"` are rejected; use single-quoted SQL literals instead (single quotes,
#' including `''`, are escaped and preserved). Other DSN values cannot contain
#' a literal single quote and reject it with an actionable error.
#'
#' With `query`, the SQL statement must return at least one row with a single
#' candidate binary BLOB column (a `blob` column or a list column of `raw`
#' elements with optional `NULL`s) containing GDAL-readable raster bytes (such
#' as GeoTIFF). Zero-row results, SQL `NULL`/`NA` values, empty `raw(0)`
#' entries, and undecodable BLOBs are rejected. Each BLOB is decoded into memory,
#' so the returned object remains usable after `x` is closed. The DBI connection
#' remains open and is owned by the caller.
#'
#' @param x An open [DBI connection][DBI::DBIConnection-class].
#' @param layer The exact name of a registered GeoPackage raster table, or a
#'   PostGIS `"table"` or `"schema.table"` name registered in `raster_columns`.
#' @param query A single SQL query returning a binary raster BLOB column.
#' @param mode A scalar integer, either `2L` (default, regular blocking) or
#'   `1L` (one raster per row). Supported only for PostGIS layers.
#' @param where `NULL` (default) or a single non-empty character string giving
#'   a SQL filter expression for a PostGIS layer. Double quotes are not
#'   supported.
#'
#' @returns For `layer`, a `SpatRaster` (file-backed for GeoPackage, GDAL
#'   `PG:`-backed for PostGIS). For `query`, an in-memory `SpatRaster` (1 row)
#'   or `SpatRasterCollection` (multiple rows).
#' @name rast-dbi
#' @aliases rast,DBIConnection-method
#' @importFrom terra rast
#' @export
setMethod("rast", signature(x = "DBIConnection"),
    function(x, layer, query, mode = 2L, where = NULL) {
        if (missing(layer) && missing(query)) {
            stop("Supply a single GeoPackage raster table name in 'layer' ",
                "or a SQL statement in 'query'.", call. = FALSE)
        }
        if (!missing(layer) && !missing(query)) {
            stop("Supply exactly one of 'layer' or 'query'.", call. = FALSE)
        }
        if (!missing(query)) {
            mode <- .validate_postgis_raster_mode(mode)
            if (!identical(mode, 2L) || !is.null(where)) {
                stop("Use mode = 2L and where = NULL with 'query'; 'mode' ",
                    "and 'where' are supported only with a PostGIS raster ",
                    "'layer'.", call. = FALSE)
            }
            return(.rast_from_query(x, query))
        }
        .rast_from_layer(x, layer, mode = mode, where = where)
    }
)
