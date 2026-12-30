#' Read spatial vectors from a DBI connection
#'
#' After loading terradbi, call [terra::vect()] with an open database
#' connection and exactly one of `query` or `layer`. A query must return a
#' column of standard Well-Known Binary (WKB) geometries as raw blobs, or (when
#' named in `geom`) a character column of hex-encoded WKB or EWKB strings
#' (plain hexadecimal or prefixed with `0x`, `0X`, or `\x`). A named layer
#' reads a feature table or view from an open `RSQLite` (GeoPackage), `duckdb`
#' (with the `spatial` extension available), or `RPostgres` (PostGIS)
#' connection, converting backend geometries to WKB/EWKB as needed. The
#' remaining non-geometry columns (and any other non-selected columns in queries
#' or GeoPackage layers), including any feature ID, become attributes. Use
#' `ORDER BY` to specify query row order; named-layer order is unspecified. The
#' connection remains open.
#'
#' A zero-row result returns an empty vector with the input CRS and the
#' attribute columns; its geometry type is unknown. Typed empty WKB is kept
#' as an empty feature when all rows have the same geometry family. SQL `NULL`,
#' empty or invalid hex strings, incompatible geometry families, and WKB that
#' terra cannot decode are rejected. Validation uses terra's decoder, which may
#' accept trailing bytes.
#'
#' @param x An open [DBI connection][DBI::DBIConnection-class].
#' @param query A single SQL query to execute on `x`.
#' @param geom The exact name of the query result column containing WKB or
#'   hex-encoded WKB/EWKB. If omitted or `NULL`, the query must return exactly
#'   one candidate raw column: a blob column or a list column containing raw
#'   values and optional `NULL`s; hex-encoded character columns must be named
#'   explicitly. For a GeoPackage named layer, `geom` must be omitted, `NULL`,
#'   or the registered geometry column name. For a DuckDB or PostGIS named
#'   layer with multiple geometry/geography columns, `geom` selects which
#'   column to read (other geometry columns are excluded).
#' @param crs The coordinate reference system of the input geometries, as
#'   accepted by [terra::vect()]. Required for queries. For a GeoPackage
#'   named layer, defaults to the GeoPackage CRS definition (or `""` if
#'   undefined). For a PostGIS named layer, defaults to the catalog
#'   definition (`spatial_ref_sys.srtext`) for the selected geometry or
#'   geography column. If the catalog definition is unavailable or cannot be
#'   parsed, or row-level security applies to the catalog, a positive SRID
#'   defaults to `"EPSG:<srid>"`; a missing or nonpositive SRID defaults to
#'   `""`. For a DuckDB named layer, defaults to
#'   `""` (unknown CRS). An explicit value overrides metadata; use `""` for an
#'   unknown CRS.
#' @param layer The feature layer name for a named-layer read. For GeoPackage
#'   (`RSQLite`), the exact layer name. For DuckDB or PostGIS, `"table"` (in
#'   the current schema) or `"schema.table"`.
#'
#' @returns A `SpatVector` with one feature per result row.
#' @name vect-dbi
#' @aliases vect,DBIConnection-method
#' @importClassesFrom DBI DBIConnection
#' @importFrom methods setMethod
#' @importFrom terra vect
#' @export
setMethod("vect", signature(x = "DBIConnection"),
    function(x, query, geom = NULL, crs, layer) {
        if (missing(query) == missing(layer)) {
            stop("Supply exactly one of 'query' or 'layer'.", call. = FALSE)
        }
        named_layer <- !missing(layer)
        if (!named_layer && (!is.character(query) || length(query) != 1L ||
            is.na(query) || !nzchar(query))) {
            stop("Supply a single SQL statement in 'query'.", call. = FALSE)
        }
        if (!is.null(geom) && (!is.character(geom) || length(geom) != 1L ||
            is.na(geom) || !nzchar(geom))) {
            stop("Supply the name of the WKB column in 'geom'.", call. = FALSE)
        }
        if (missing(crs) && !named_layer ||
            !missing(crs) && (!is.character(crs) || length(crs) != 1L ||
                is.na(crs))) {
            stop("Supply a coordinate reference system in 'crs'.", call. = FALSE)
        }
        is_geopackage <- FALSE
        if (named_layer) {
            if (!is.character(layer) || length(layer) != 1L ||
                is.na(layer) || !nzchar(layer)) {
                stop("Supply a single feature layer name in 'layer'.",
                    call. = FALSE)
            }
            backend <- .dbi_backend(x)
            if (backend == "sqlite") {
                is_geopackage <- TRUE
                metadata <- geopackage_layer(x, layer)
                if (!is.null(geom) && geom != metadata$geom) {
                    stop("'geom' must match the registered geometry column '",
                        metadata$geom, "'.", call. = FALSE)
                }
            } else if (backend == "duckdb") {
                metadata <- duckdb_layer(x, layer, geom = geom)
            } else if (backend == "postgis") {
                metadata <- postgis_layer(x, layer, geom = geom,
                    infer_crs = missing(crs))
            } else {
                stop("Unsupported connection class '",
                    paste(class(x), collapse = "/"),
                    "' for named layers. Supported drivers are RSQLite ",
                    "(GeoPackage), DuckDB, and PostGIS; use 'query' for ",
                    "arbitrary DBI connections.", call. = FALSE)
            }
            geom <- metadata$geom
            if (missing(crs)) {
                crs <- metadata$crs
            }
            query <- if (!is.null(metadata$query)) {
                metadata$query
            } else {
                paste("SELECT * FROM", DBI::dbQuoteIdentifier(x, layer))
            }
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
            column_values <- result[[geometry]]
            wkb <- if (!is_geopackage && is.character(column_values)) {
                decode_hex_wkb(column_values, geom)
            } else {
                as.list(column_values)
            }
            features <- decode_query_geometries(wkb, geom, is_geopackage)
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

decode_query_geometries <- function(wkb, column, is_geopackage) {
    is_raw <- vapply(wkb, is.raw, logical(1L))
    lens <- lengths(wkb)
    if (all(is_raw & lens > 0L)) {
        payloads <- if (is_geopackage) {
            strip_geopackage_headers(wkb, lens)
        } else {
            strip_ewkb_srids(wkb, lens)
        }
        if (!is.null(payloads)) {
            families <- wkb_header_families(payloads)
            # Validate single geometry family up front because terra::vect(list)
            # silently coerces later rows of a different family to row 1's type.
            if (!is.null(families) && all(families == families[1L])) {
                features <- tryCatch(terra::vect(payloads, crs = ""),
                    error = function(e) NULL)
                if (!is.null(features) && nrow(features) == length(payloads)) {
                    return(features)
                }
            }
        }
    }

    rows <- lapply(seq_along(wkb), function(row) {
        decode_query_geometry(wkb[[row]], column, row, is_geopackage)
    })
    families <- vapply(rows, terra::geomtype, character(1L))
    mismatch <- match(TRUE, families != families[1L], nomatch = 0L)
    if (mismatch > 0L) {
        stop("WKB column '", column, "', result row ", mismatch,
            " has a different geometry family from row 1. ",
            "Query one geometry family at a time.", call. = FALSE)
    }
    do.call(rbind, rows)
}

strip_geopackage_headers <- function(wkb, lens) {
    if (any(lens < 8L)) {
        return(NULL)
    }
    hdr <- vapply(wkb, `[`, raw(8L), 1:8)
    flags <- as.integer(hdr[4L, ])
    envelope <- bitwAnd(bitwShiftR(flags, 1L), 7L)
    envelope_bytes <- c(0L, 32L, 48L, 48L, 64L)
    offsets <- 8L + envelope_bytes[pmin(envelope, 4L) + 1L]
    ok <- hdr[1L, ] == as.raw(0x47L) &
        hdr[2L, ] == as.raw(0x50L) &
        hdr[3L, ] == as.raw(0L) &
        bitwAnd(flags, 224L) == 0L &
        envelope < length(envelope_bytes) &
        lens >= offsets + 5L
    if (!all(ok)) {
        return(NULL)
    }
    lapply(seq_along(wkb), function(i) {
        wkb[[i]][seq.int(offsets[i] + 1L, lens[i])]
    })
}

wkb_header_families <- function(wkb) {
    lens <- lengths(wkb)
    if (any(lens < 5L)) {
        return(NULL)
    }
    hdr <- vapply(wkb, `[`, raw(5L), 1:5)
    m <- matrix(as.integer(hdr), nrow = 5L)
    bo <- m[1L, ]
    is_le <- bo == 1L
    is_be <- bo == 0L
    if (!all(is_le | is_be)) {
        return(NULL)
    }
    n <- length(wkb)
    b5 <- integer(n)
    lo <- integer(n)
    if (any(is_le)) {
        b5[is_le] <- m[5L, is_le]
        lo[is_le] <- m[2L, is_le] + 256L * m[3L, is_le] + 65536L * m[4L, is_le]
    }
    if (any(is_be)) {
        b5[is_be] <- m[2L, is_be]
        lo[is_be] <- m[5L, is_be] + 256L * m[4L, is_be] + 65536L * m[3L, is_be]
    }
    ewkb_zm <- b5 == 0x80L | b5 == 0x40L | b5 == 0xC0L
    iso_ok <- b5 == 0L & lo >= 1L & lo <= 3006L &
        (lo %% 1000L) >= 1L & (lo %% 1000L) <= 6L
    ewkb_ok <- ewkb_zm & lo >= 1L & lo <= 6L
    if (!all(iso_ok | ewkb_ok)) {
        return(NULL)
    }
    c(1L, 2L, 3L, 1L, 2L, 3L)[lo %% 1000L]
}

strip_ewkb_srids <- function(wkb, lens) {
    if (any(lens < 5L)) {
        return(wkb)
    }
    hdr <- vapply(wkb, `[`, raw(5L), 1:5)
    bo <- as.integer(hdr[1L, ])
    is_le <- bo == 1L
    is_be <- bo == 0L
    hi <- integer(length(wkb))
    if (any(is_le)) {
        hi[is_le] <- as.integer(hdr[5L, is_le])
    }
    if (any(is_be)) {
        hi[is_be] <- as.integer(hdr[2L, is_be])
    }
    has_srid <- bitwAnd(hi, 0x20L) != 0L & lens >= 9L
    if (!any(has_srid)) {
        return(wkb)
    }
    lapply(seq_along(wkb), function(i) {
        if (!has_srid[i]) {
            return(wkb[[i]])
        }
        strip_ewkb_srid(wkb[[i]])
    })
}

strip_ewkb_srid <- function(value) {
    if (length(value) < 9L) {
        return(value)
    }
    bo <- as.integer(value[1L])
    flag_idx <- if (bo == 1L) 5L else if (bo == 0L) 2L else 0L
    if (flag_idx == 0L) {
        return(value)
    }
    hi <- as.integer(value[flag_idx])
    if (bitwAnd(hi, 0x20L) == 0L) {
        return(value)
    }
    value[flag_idx] <- as.raw(bitwAnd(hi, 0xDFL))
    value[-c(6L, 7L, 8L, 9L)]
}

decode_query_geometry <- function(value, column, row, is_geopackage) {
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
    if (is_geopackage) {
        value <- strip_geopackage_header(value, location)
    } else {
        value <- strip_ewkb_srid(value)
    }
    feature <- tryCatch(terra::vect(list(value), crs = ""), error = function(e) {
        stop(location, "return standard WKB: ", conditionMessage(e), call. = FALSE)
    })
    if (nrow(feature) != 1L) {
        stop(location, "WKB must produce exactly one feature.", call. = FALSE)
    }
    feature
}

decode_hex_wkb <- function(hex, column) {
    stripped <- sub("^(0[xX]|\\\\x)", "", hex, useBytes = TRUE)
    is_na <- is.na(hex)
    is_empty <- !is_na & !nzchar(stripped)
    is_nonhex <- !is_na & !is_empty &
        grepl("[^0-9A-Fa-f]", stripped, useBytes = TRUE)
    is_odd <- !is_na & !is_empty & !is_nonhex &
        (nchar(stripped, type = "bytes") %% 2L != 0L)
    bad <- is_na | is_empty | is_nonhex | is_odd
    row <- match(TRUE, bad, nomatch = 0L)
    if (row > 0L) {
        location <- paste0("WKB column '", column, "', result row ", row, ": ")
        if (is_na[row]) {
            stop(location,
                "SQL NULL geometry; filter it or return typed empty WKB.",
                call. = FALSE)
        }
        if (is_empty[row]) {
            stop(location, "expected a nonempty hex WKB string.",
                call. = FALSE)
        }
        if (is_nonhex[row]) {
            stop(location, "invalid hex character(s) in WKB string.",
                call. = FALSE)
        }
        stop(location, "odd-length hex WKB string.", call. = FALSE)
    }

    lut <- rep.int(-1L, 256L)
    lut[49L:58L] <- 0L:9L
    lut[66L:71L] <- 10L:15L
    lut[98L:103L] <- 10L:15L

    lapply(stripped, function(value) {
        nibbles <- lut[as.integer(charToRaw(value)) + 1L]
        idx <- seq.int(1L, length(nibbles), by = 2L)
        as.raw(16L * nibbles[idx] + nibbles[idx + 1L])
    })
}
