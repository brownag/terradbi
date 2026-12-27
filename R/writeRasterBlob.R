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

#' Write a raster BLOB to a DBI table
#'
#' Serializes a `SpatRaster` to a temporary file via [terra::writeRaster()] and
#' writes the resulting raw bytes as a single-row binary BLOB column into a
#' database table via [DBI::dbWriteTable()]. Stored rasters can be read back
#' through [terra::rast()] using `query = ...`.
#'
#' @param x A `SpatRaster` to serialize and store.
#' @param conn An open [DBI connection][DBI::DBIConnection-class].
#' @param table A single non-empty character string naming the target database
#'   table.
#' @param column A single non-empty character string naming the BLOB column
#'   (default `"rast"`).
#' @param filetype A single non-empty character string specifying the GDAL
#'   raster driver passed to [terra::writeRaster()] (default `"GTiff"`).
#' @param overwrite Logical flag (`FALSE` by default). When `TRUE`, replaces an
#'   existing table. Cannot be `TRUE` when `append` is `TRUE`.
#' @param append Logical flag (`FALSE` by default). When `TRUE`, appends a row
#'   to an existing table. Cannot be `TRUE` when `overwrite` is `TRUE`.
#'
#' @returns Invisibly, `table`.
#' @export
writeRasterBlob <- function(x, conn, table, column = "rast",
                            filetype = "GTiff", overwrite = FALSE,
                            append = FALSE) {
    if (missing(x) || !inherits(x, "SpatRaster")) {
        stop("Supply a 'SpatRaster' object in 'x'.", call. = FALSE)
    }
    if (missing(conn) || !inherits(conn, "DBIConnection") ||
        !DBI::dbIsValid(conn)) {
        stop("Supply an open DBI connection in 'conn'.", call. = FALSE)
    }
    if (missing(table)) {
        stop("Supply a single non-empty character string in 'table'.",
            call. = FALSE)
    }
    .assert_single_string(table, "table")
    .assert_single_string(column, "column")
    .assert_single_string(filetype, "filetype")
    .assert_single_logical(overwrite, "overwrite")
    .assert_single_logical(append, "append")
    if (overwrite && append) {
        stop("Cannot set both 'overwrite' and 'append' to TRUE.",
            call. = FALSE)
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
    blob <- readBin(tmp, what = "raw", n = size)

    df <- data.frame(blob = I(list(blob)), stringsAsFactors = FALSE)
    names(df) <- column
    DBI::dbWriteTable(conn, table, df, overwrite = overwrite, append = append)
    invisible(table)
}
