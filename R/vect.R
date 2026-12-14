#' Read spatial vectors from a DBI query
#'
#' After loading terradbi, call [terra::vect()] with an open database
#' connection. The query must return a column of standard Well-Known Binary
#' (WKB) geometries as raw blobs. The remaining columns become attributes
#' in the order returned by the query. Use `ORDER BY` to specify row order.
#' The connection remains open.
#'
#' @param x An open [DBI connection][DBI::DBIConnection-class].
#' @param query A single SQL query to execute on `x`.
#' @param geom The name of the query result column containing WKB.
#' @param crs The coordinate reference system of the input geometries, as
#'   accepted by [terra::vect()]. Use `""` for an unknown CRS.
#'
#' @returns A `SpatVector` with one feature per query row.
#' @name vect-dbi
#' @aliases vect,DBIConnection-method
#' @importClassesFrom DBI DBIConnection
#' @importFrom terra vect
#' @export
methods::setMethod("vect", signature(x = "DBIConnection"),
    function(x, query, geom, crs) {
        if (missing(query) || !is.character(query) || length(query) != 1L ||
            is.na(query) || !nzchar(query)) {
            stop("Supply a single SQL statement in 'query'.", call. = FALSE)
        }
        if (missing(geom) || !is.character(geom) || length(geom) != 1L ||
            is.na(geom) || !nzchar(geom)) {
            stop("Supply the name of the WKB column in 'geom'.", call. = FALSE)
        }
        if (missing(crs) || !is.character(crs) || length(crs) != 1L ||
            is.na(crs)) {
            stop("Supply a coordinate reference system in 'crs'.", call. = FALSE)
        }

        result <- DBI::dbGetQuery(x, query)
        geometry <- which(names(result) == geom)
        if (length(geometry) != 1L) {
            stop("The query must return exactly one column named '", geom, "'.",
                call. = FALSE)
        }

        features <- terra::vect(as.list(result[[geometry]]), crs = crs)
        if (nrow(features) != nrow(result)) {
            stop("WKB conversion did not produce one feature per query row.",
                call. = FALSE)
        }
        if (ncol(result) > 1L) {
            terra::values(features) <- result[-geometry]
        }
        features
    }
)
