#' Read spatial vectors from a DBI query
#'
#' After loading terradbi, call [terra::vect()] with an open database
#' connection. The query must return a column of standard Well-Known Binary
#' (WKB) geometries as raw blobs. The remaining columns become attributes
#' in the order returned by the query. Use `ORDER BY` to specify row order.
#' The connection remains open.
#'
#' A zero-row query returns an empty vector with the requested CRS and the
#' attribute columns; its geometry type is unknown. Typed empty WKB is kept
#' as an empty feature when all rows have the same geometry family. SQL `NULL`,
#' incompatible geometry families, and WKB that terra cannot decode are
#' rejected. Validation uses terra's decoder, which may accept trailing bytes.
#'
#' @param x An open [DBI connection][DBI::DBIConnection-class].
#' @param query A single SQL query to execute on `x`.
#' @param geom The exact name of the query result column containing WKB.
#'   If omitted or `NULL`, the query must return exactly one candidate:
#'   a blob column or a list column containing raw values and optional `NULL`s.
#' @param crs The coordinate reference system of the input geometries, as
#'   accepted by [terra::vect()]. Use `""` for an unknown CRS.
#'
#' @returns A `SpatVector` with one feature per query row.
#' @name vect-dbi
#' @aliases vect,DBIConnection-method
#' @importClassesFrom DBI DBIConnection
#' @importFrom methods setMethod
#' @importFrom terra vect
#' @export
setMethod("vect", signature(x = "DBIConnection"),
    function(x, query, geom = NULL, crs) {
        if (missing(query) || !is.character(query) || length(query) != 1L ||
            is.na(query) || !nzchar(query)) {
            stop("Supply a single SQL statement in 'query'.", call. = FALSE)
        }
        if (!is.null(geom) && (!is.character(geom) || length(geom) != 1L ||
            is.na(geom) || !nzchar(geom))) {
            stop("Supply the name of the WKB column in 'geom'.", call. = FALSE)
        }
        if (missing(crs) || !is.character(crs) || length(crs) != 1L ||
            is.na(crs)) {
            stop("Supply a coordinate reference system in 'crs'.", call. = FALSE)
        }

        result <- DBI::dbGetQuery(x, query)
        if (is.null(geom)) {
            geometry <- which(vapply(result, function(column) {
                inherits(column, "blob") || (is.list(column) &&
                    any(vapply(column, is.raw, logical(1L))) &&
                    all(vapply(column, function(value) {
                        is.raw(value) || is.null(value)
                    }, logical(1L))))
            }, logical(1L)))
            if (length(geometry) != 1L) {
                stop("Expected one candidate WKB column; found ",
                    length(geometry), ". Specify the column in 'geom'.",
                    call. = FALSE)
            }
            geom <- names(result)[geometry]
        }
        geometry <- which(names(result) == geom)
        if (length(geometry) != 1L) {
            stop("The query must return exactly one column named '", geom,
                "'. Use a unique SQL alias and specify it in 'geom'.",
                call. = FALSE)
        }

        features <- terra::vect()
        if (nrow(result) > 0L) {
            wkb <- as.list(result[[geometry]])
            # The bulk decoder can silently change the family of later rows.
            rows <- lapply(seq_along(wkb), function(row) {
                decode_query_geometry(wkb[[row]], geom, row)
            })
            families <- vapply(rows, terra::geomtype, character(1L))
            mismatch <- match(TRUE, families != families[1L], nomatch = 0L)
            if (mismatch > 0L) {
                stop("WKB column '", geom, "', result row ", mismatch,
                    " has a different geometry family from row 1. ",
                    "Query one geometry family at a time.", call. = FALSE)
            }
            features <- do.call(rbind, rows)
        }
        if (nrow(features) != nrow(result)) {
            stop("WKB conversion did not produce one feature per query row.",
                call. = FALSE)
        }
        terra::crs(features) <- crs
        if (ncol(result) > 1L) {
            terra::values(features) <- result[-geometry]
        }
        features
    }
)

decode_query_geometry <- function(value, column, row) {
    location <- paste0("WKB column '", column, "', result row ", row, ": ")
    if (is.null(value) ||
        (is.atomic(value) && length(value) == 1L && is.na(value))) {
        stop(location, "SQL NULL geometry; filter it or return typed empty WKB.",
            call. = FALSE)
    }
    if (!is.raw(value) || !length(value)) {
        stop(location, "expected a nonempty raw blob containing standard WKB.",
            call. = FALSE)
    }
    feature <- tryCatch(terra::vect(list(value), crs = ""), error = function(e) {
        stop(location, "return standard WKB: ", conditionMessage(e), call. = FALSE)
    })
    if (nrow(feature) != 1L) {
        stop(location, "WKB must produce exactly one feature.", call. = FALSE)
    }
    feature
}
