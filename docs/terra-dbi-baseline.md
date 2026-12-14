# Terra DBI Integration: Design Baseline

> **Source:** Gemini conversation, <https://gemini.google.com/app/598b77004886a94d>  
> **Converted from:** `terra-dbi.pdf` (17 pages) on 2026-12-13.  
> **Purpose:** Baseline design material for planning a companion R package
> (`terradbi`) that exposes `SpatVector` and `SpatRaster` from DBI
> connections without adding DBI or database drivers to `terra`'s hard
> dependencies.

## Contents

1. [Session 1: Expose SpatVector and SpatRaster from DBI connections](#session-1-expose-spatvector-and-spatraster-from-dbi-connections)
2. [Session 2: The `.vect_dbi()` helper](#session-2-the-vect_dbi-helper)
3. [Session 3: C++ WKB ingestion](#session-3-c-wkb-ingestion)
4. [Session 4: The `.rast_dbi()` helper](#session-4-the-rast_dbi-helper)
5. [Session 5: Write helpers for vectors and rasters](#session-5-write-helpers-for-vectors-and-rasters)
6. [Session 6: External bridge package design](#session-6-external-bridge-package-design)
7. [Session 7: Arrow stream bridge](#session-7-arrow-stream-bridge)
8. [Architecture summary](#architecture-summary)

## Session 1: Expose SpatVector and SpatRaster from DBI connections

> **User prompt:** I am a coauthor on the terra package. I want to explore
> ways to expose `SpatRaster` and `SpatVector` from DBI connections in terra,
> similar to how sf/stars works, ideally without taking on too many
> dependencies.

**Response:** Supporting DBI connections in terra without bloating `Imports`
is very feasible because terra already owns the heavy C++ machinery (GDAL,
OGR, GEOS, WKB parsing, and `/vsimem/`). The main architectural tension is
that `SpatVector` maps naturally to in-session SQL queries, while
`SpatRaster` relies on lazy, out-of-memory chunking that DBI doesn't natively
stream.

### 1. Two Architectural Paths

You will likely want a hybrid of two strategies depending on whether the user
passes a table name or an arbitrary SQL query:

| Approach | How it works | Pros | Cons |
|---|---|---|---|
| **In-Session Transfer (DBI → R → C++)** | Run SQL via `DBI::dbGetQuery()`, pull WKB/raster blobs into R, pass to terra C++. | Sees uncommitted transactions, CTEs, and temp tables; works with any DBI backend (DuckDB, Postgres, SQLite, ODBC). | Pulls full result into memory; breaks terra's lazy/out-of-memory raster model. |
| **GDAL Handoff (DBI → GDAL DSN)** | Inspect conn metadata (`DBI::dbGetInfo()`), build a GDAL string (`PG:...`, `GPKG:...`), open directly in terra. | True out-of-memory `SpatRaster` and `SpatVectorProxy`; leverages GDAL pyramids and spatial filters. | Opens a second connection; misses temp tables/transactions; fragile with auth tokens, SSL, or custom DSNs. |

### 2. Exposing SpatVector

sf relies on DBI + backend-specific SQL dialects (RPostgres, RSQLite, odbc,
etc.) to discover geometry columns and CRS, then parses WKB in C++. You can
get 90% of this with far less code:

- **WKB Bridge (Lowest Dependency):**
  - Use `DBI::dbGetQuery(conn, query)` to fetch the result.
  - If the geometry column comes back as a list of raw (WKB/EWKB) or hex
    strings (standard for PostGIS/DuckDB/SpatiaLite), pass it directly into
    terra's existing C++ WKB/OGR geometry parser
    (`OGRGeometryFactory::createFromWkb`).
  - For layer (table name) inputs, query the backend's metadata table
    (`geometry_columns` in PostGIS/SpatiaLite, `gpkg_geometry_columns` in
    GPKG, or `DESCRIBE` in DuckDB) to auto-detect the geometry column and
    SRID, then fall back to user-supplied `geom` and `crs` arguments.
- **Arrow C Data Interface (High Throughput, Zero-Copy):**
  - DBI now supports `dbGetQueryArrow()`. Since GDAL 3.6+ natively supports
    the Arrow C Data Interface (`OGRLayer::GetArrowStream` / GeoArrow), you
    can pass an Arrow stream pointer from DBI straight into terra's C++ layer
    without allocating an R list of raw vectors.
  - If you want to support this without heavy dependencies, `nanoarrow` is a
    zero-dependency C-library package that can sit in `Suggests`.

### 3. Exposing SpatRaster

stars handles PostGIS rasters largely by relying on GDAL's PostGISRaster
driver (`PG:... mode=2`), because pulling rasters through DBI row-by-row is
slow and memory-heavy.

- **For Stored Tables/Layers (GDAL Handoff):**
  - Extract connection parameters from `conn` (e.g., `dbname`, `host`,
    `port`, `user` for `PqConnection`; `dbname` path for `SQLiteConnection`).
  - Construct the GDAL connection string
    (`PG:dbname=... table=... mode=2` or `GPKG:path:table`) and pass it
    straight to `rast()`. This preserves terra's out-of-memory block reading
    and overview support.
- **For Arbitrary SQL Queries (`/vsimem/` Bridge):**
  - If a user runs a PostGIS raster query (e.g.,
    `SELECT ST_AsGDALRaster(ST_Union(rast), 'GTiff') FROM ...`), DBI returns
    a raw vector (a GeoTIFF in memory).
  - In terra's C++ layer, write that raw buffer to a unique GDAL `/vsimem/`
    path (`VSIFileFromMemBuffer`) and open it as a standard `SpatRaster`
    (cleaning up the buffer on finalization or copying into a `SpatRaster`
    memory block).
  - This requires zero extra R dependencies and lets users leverage PostGIS
    server-side raster algebra directly into a `SpatRaster`.

### 4. Keeping DBI Strictly in Suggests (S4 Dispatch)

Because terra uses S4 generics (`vect()`, `rast()`), defining
`setMethod("vect", signature(x = "DBIConnection"), ...)` will trigger
`R CMD check` warnings if DBI is only in `Suggests` (since `DBIConnection`
is an S4 virtual class exported by DBI).

Two clean ways around this:

1. **Dispatch via `ANY` (simplest, zero `R CMD check` friction):** Keep DBI
   in `Suggests`. Inside a fallback method (or by checking
   `inherits(x, "DBIConnection")` in `vect`/`rast`), call
   `requireNamespace("DBI", quietly = TRUE)` and route to an internal
   `.vect_dbi(x, ...)` / `.rast_dbi(x, ...)` helper.
2. **`setOldClass` / dynamic registration:** Avoid
   `setOldClass("DBIConnection")` because `DBIConnection` is already a formal
   S4 class in DBI and redefining it can cause class-cache conflicts when DBI
   is loaded. If you want true S4 dispatch without `Imports`, the `ANY` +
   `inherits()` check is the safest pattern on CRAN.

## Session 2: The `.vect_dbi()` helper

> **User prompt:** Design an internal `.vect_dbi()` helper in R that handles
> geometry column detection, CRS lookup, and WKB extraction across PostGIS,
> SQLite/GPKG, and DuckDB.

**Response:** To keep DBI and all database drivers strictly in `Suggests`,
`.vect_dbi()` should inspect the connection class via `inherits()`, query
backend-specific catalog tables when a layer name is given, and normalize
geometry columns into a list of raw WKB vectors before handing them to
terra's C++ WKB parser.

### Backend metadata and WKB differences

| Backend | Connection Class | Metadata Table | WKB SQL Function | CRS Lookup |
|---|---|---|---|---|
| **PostGIS** | `PqConnection`, `PostgreSQLConnection` | `geometry_columns` / `geography_columns` | `ST_AsBinary(col)` | `srid` → `spatial_ref_sys` (`srtext` / `proj4text`) |
| **GeoPackage** | `SQLiteConnection` | `gpkg_geometry_columns` | Raw blob (contains GP header) | `srs_id` → `gpkg_spatial_ref_sys` (`definition`) |
| **SpatiaLite** | `SQLiteConnection` | `geometry_columns` | `ST_AsBinary(col)` (if loaded) | `srid` → `spatial_ref_sys` (`srtext`) |
| **DuckDB** | `duckdb_connection` | `DESCRIBE <table>` (`GEOMETRY` type) | `ST_AsWKB(col)` | Usually absent (user-supplied or `""`); newer spatial builds may carry CRS metadata |

### Core `.vect_dbi()` implementation

```r
.vect_dbi <- function(x, layer = NULL, query = NULL, geom = NULL, crs = NULL, ...) {
  if (!requireNamespace("DBI", quietly = TRUE)) {
    error("vect", "package 'DBI' is required to read from database connections")
  }
  if (is.null(layer) && is.null(query)) {
    error("vect", "provide either 'layer' (table name) or 'query' (SQL string)")
  }
  backend <- .dbi_backend(x)
  meta <- list(geom = geom, crs = crs, format = "wkb")
  # 1. Resolve geometry column and CRS for table-based reads
  if (!is.null(layer)) {
    detected <- .dbi_detect_meta(x, layer, backend)
    if (is.null(meta$geom)) meta$geom <- detected$geom
    if (is.null(meta$crs))  meta$crs  <- detected$crs
    meta$format <- detected$format
    sql <- .dbi_build_layer_query(x, layer, meta$geom, backend, meta$format)
  } else {
    sql <- query
  }
  # 2. Execute query
  df <- DBI::dbGetQuery(x, sql)
  if (nrow(df) == 0L) {
    return(vect(crs = if (is.null(meta$crs)) "" else meta$crs))
  }
  # 3. Fallback geometry column detection for arbitrary SQL queries
  if (is.null(meta$geom)) {
    meta$geom <- .dbi_guess_geom_col(df)
  }
  if (is.null(meta$geom) || !(meta$geom %in% names(df))) {
    error("vect", "could not identify a geometry column; specify 'geom' explicitly")
  }
  # 4. Extract & normalize WKB
  raw_geoms <- df[[meta$geom]]
  df[[meta$geom]] <- NULL
  wkb_list <- .dbi_normalize_wkb(raw_geoms, format = meta$format)
  # 5. Construct SpatVector via terra's C++ WKB reader and attach attributes
  v <- vect(wkb_list, crs = if (is.null(meta$crs)) "" else meta$crs)
  if (ncol(df) > 0L) {
    values(v) <- df
  }
  v
}
```

### Backend detection and metadata helpers

```r
.dbi_backend <- function(conn) {
  if (inherits(conn, c("PqConnection", "PostgreSQLConnection"))) return("postgis")
  if (inherits(conn, "SQLiteConnection")) return("sqlite")
  if (inherits(conn, "duckdb_connection")) return("duckdb")
  "generic"
}
.dbi_detect_meta <- function(conn, layer, backend) {
  switch(backend,
    postgis = .dbi_meta_postgis(conn, layer),
    sqlite  = .dbi_meta_sqlite(conn, layer),
    duckdb  = .dbi_meta_duckdb(conn, layer),
    list(geom = NULL, crs = NULL, format = "wkb")
  )
}
.dbi_meta_postgis <- function(conn, layer) {
  # Handle optional "schema.table" notation
  parts <- strsplit(layer, "\\.", fixed = FALSE)[[1L]]
  tbl <- parts[length(parts)]
  sch <- if (length(parts) > 1L) parts[1L] else NULL
  where <- sprintf("f_table_name = %s", DBI::dbQuoteString(conn, tbl))
  if (!is.null(sch)) {
    where <- paste(where, "AND f_table_schema =", DBI::dbQuoteString(conn, sch))
  }
  q <- paste(
    "SELECT g.f_geometry_column AS geom, s.srtext AS wkt, g.srid",
    "FROM geometry_columns g",
    "LEFT JOIN spatial_ref_sys s ON g.srid = s.srid",
    "WHERE", where, "LIMIT 1"
  )
  res <- tryCatch(DBI::dbGetQuery(conn, q), error = function(e) NULL)
  if (is.null(res) || nrow(res) == 0L) {
    return(list(geom = NULL, crs = NULL, format = "wkb"))
  }
  crs_val <- if (!is.na(res$wkt[1L]) && nzchar(res$wkt[1L])) {
    res$wkt[1L]
  } else if (!is.na(res$srid[1L]) && res$srid[1L] > 0L) {
    paste0("EPSG:", res$srid[1L])
  } else {
    ""
  }
  list(geom = res$geom[1L], crs = crs_val, format = "wkb")
}
.dbi_meta_sqlite <- function(conn, layer) {
  tbls <- DBI::dbListTables(conn)
  # GeoPackage
  if ("gpkg_geometry_columns" %in% tbls) {
    q <- sprintf(
      paste(
        "SELECT g.column_name AS geom, s.definition AS wkt, g.srs_id",
        "FROM gpkg_geometry_columns g",
        "LEFT JOIN gpkg_spatial_ref_sys s ON g.srs_id = s.srs_id",
        "WHERE g.table_name = %s LIMIT 1"
      ),
      DBI::dbQuoteString(conn, layer)
    )
    res <- tryCatch(DBI::dbGetQuery(conn, q), error = function(e) NULL)
    if (!is.null(res) && nrow(res) > 0L) {
      return(list(geom = res$geom[1L], crs = res$wkt[1L], format = "gpkg"))
    }
  }
  # SpatiaLite
  if ("geometry_columns" %in% tbls) {
    q <- sprintf(
      paste(
        "SELECT g.f_geometry_column AS geom, s.srtext AS wkt",
        "FROM geometry_columns g",
        "LEFT JOIN spatial_ref_sys s ON g.srid = s.srid",
        "WHERE g.f_table_name = %s LIMIT 1"
      ),
      DBI::dbQuoteString(conn, layer)
    )
    res <- tryCatch(DBI::dbGetQuery(conn, q), error = function(e) NULL)
    if (!is.null(res) && nrow(res) > 0L) {
      return(list(geom = res$geom[1L], crs = res$wkt[1L], format = "spatialite"))
    }
  }
  list(geom = NULL, crs = NULL, format = "wkb")
}
.dbi_meta_duckdb <- function(conn, layer) {
  q <- paste("DESCRIBE", DBI::dbQuoteIdentifier(conn, layer))
  res <- tryCatch(DBI::dbGetQuery(conn, q), error = function(e) NULL)
  if (is.null(res) || nrow(res) == 0L) {
    return(list(geom = NULL, crs = NULL, format = "wkb"))
  }
  idx <- which(toupper(res$column_type) == "GEOMETRY")
  geom_col <- if (length(idx) > 0L) res$column_name[idx[1L]] else NULL
  list(geom = geom_col, crs = NULL, format = "wkb")
}
```

### Query construction and WKB normalization

```r
.dbi_build_layer_query <- function(conn, layer, geom, backend, format) {
  tbl_id <- DBI::dbQuoteIdentifier(conn, layer)
  if (is.null(geom)) {
    return(paste("SELECT * FROM", tbl_id))
  }
  cols <- DBI::dbListFields(conn, layer)
  other_cols <- setdiff(cols, geom)
  q_others <- vapply(other_cols, function(c) as.character(DBI::dbQuoteIdentifier(conn, c)), character(1L))
  q_geom <- as.character(DBI::dbQuoteIdentifier(conn, geom))
  # Wrap geometry column in SQL WKB conversion where the backend supports it
  geom_expr <- switch(backend,
    postgis = sprintf("ST_AsBinary(%s) AS %s", q_geom, q_geom),
    duckdb  = sprintf("ST_AsWKB(%s) AS %s", q_geom, q_geom),
    q_geom # GeoPackage blobs are read raw and stripped in R/C++
  )
  select_list <- paste(c(q_others, geom_expr), collapse = ", ")
  paste("SELECT", select_list, "FROM", tbl_id)
}
.dbi_guess_geom_col <- function(df) {
  # Prefer blob / list-of-raw columns
  is_blob <- vapply(df, function(col) {
    inherits(col, "blob") || (is.list(col) && length(col) > 0L && is.raw(col[[1L]]))
  }, logical(1L))
  if (any(is_blob)) return(names(df)[which(is_blob)[1L]])
  # Fallback: common geometry column names (e.g., hex EWKB strings from PostGIS)
  common <- intersect(c("geom", "geometry", "wkb_geometry", "shape"), tolower(names(df)))
  if (length(common) > 0L) {
    return(names(df)[match(common[1L], tolower(names(df)))])
  }
  NULL
}
.dbi_normalize_wkb <- function(x, format = "wkb") {
  # Convert hex strings (e.g., raw PostGIS SELECT without ST_AsBinary) to raw vectors
  if (is.character(x)) {
    return(lapply(x, .hex_to_raw))
  }
  # Strip GeoPackage binary header (magic 'GP', version, flags, srs_id, optional envelope)
  if (identical(format, "gpkg")) {
    return(lapply(x, .strip_gpkg_header))
  }
  unclass(x) # Drops 'blob' class if present, leaving a plain list of raw
}
.strip_gpkg_header <- function(b) {
  if (is.null(b) || length(b) < 8L) return(raw(0L))
  # Check magic bytes 'G' (0x47), 'P' (0x50)
  if (b[1L] != as.raw(0x47) || b[2L] != as.raw(0x50)) return(b)
  flags <- as.integer(b[4L])
  env_type <- bitwAnd(bitwShiftR(flags, 1L), 7L)
  env_bytes <- switch(as.character(env_type),
    "0" = 0L, "1" = 32L, "2" = 48L, "3" = 48L, "4" = 64L, 0L
  )
  offset <- 8L + env_bytes
  if (length(b) <= offset) return(raw(0L))
  b[(offset + 1L):length(b)]
}
.hex_to_raw <- function(h) {
  if (is.na(h) || !nzchar(h)) return(raw(0L))
  if (startsWith(h, "0x") || startsWith(h, "0X")) h <- substring(h, 3L)
  n <- nchar(h)
  pairs <- substring(h, seq.int(1L, n, by = 2L), seq.int(2L, n, by = 2L))
  as.raw(strtoi(pairs, base = 16L))
}
```

### Key implementation notes

- **GeoPackage header stripping:** GeoPackage stores a binary header
  (GP magic bytes + flags + SRID + optional bounding box) ahead of standard
  WKB. `.strip_gpkg_header()` removes it in pure R so
  `OGRGeometryFactory::createFromWkb()` receives standard ISO WKB without
  needing libsqlite or GDAL's GPKG driver to reopen the file.
- **Schema-qualified tables:** `DBI::dbQuoteIdentifier()` quotes
  `"schema.table"` as a single identifier unless split into
  `DBI::Id(schema = ..., table = ...)`. For production use in terra, split
  `layer` on `.` (or accept `DBI::Id` directly) before quoting.
- **Performance:** For large tables (hundreds of thousands of rows),
  `.hex_to_raw()` and `.strip_gpkg_header()` in R will become a bottleneck;
  moving those two tiny loops into terra's existing C++ WKB ingestion
  function (`SpatVector::read_wkb`) eliminates the R-level `lapply()`
  overhead.

## Session 3: C++ WKB ingestion

> **User prompt:** Show how to handle hex-encoded EWKB and GeoPackage binary
> header stripping directly inside terra's C++ WKB ingestion layer.

**Response:** Handling hex-encoded EWKB and GeoPackage binary headers in C++
avoids per-row R `lapply()` overhead and lets you pass a zero-copy pointer
straight into `OGRGeometryFactory::createFromWkb()` for standard WKB and
GeoPackage blobs.

### 1. Header-stripping and hex-decoding helpers (`src/wkb_utils.h`)

A lightweight view struct lets you avoid allocating a `std::vector<unsigned char>` when the input is already raw WKB or a GeoPackage blob—you only allocate when decoding hex strings.

```cpp
#include <cstdint>
#include <cstddef>
#include <cstring>
#include <vector>
#include <string>
#include "ogr_geometry.h"
struct WkbSpan {
    const unsigned char* data = nullptr;
    size_t size = 0;
    bool is_empty = false;
};
// Fast lookup table for hex decoding (-1 = invalid)
inline int8_t hex_nibble(unsigned char c) {
    if (c >= '0' && c <= '9') return c - '0';
    if (c >= 'a' && c <= 'f') return c - 'a' + 10;
    if (c >= 'A' && c <= 'F') return c - 'A' + 10;
    return -1;
}
// Decodes hex EWKB/WKB (handles optional "0x", "0X", or Postgres "\\x" prefixes)
inline bool decode_hex_wkb(const char* hex, size_t len, std::vector<unsigned char>& out) {
    out.clear();
    if (!hex || len == 0) return false;
    // Strip common prefixes
    if (len >= 2 && ((hex[0] == '0' && (hex[1] == 'x' || hex[1] == 'X')) ||
                     (hex[0] == '\\' && hex[1] == 'x'))) {
        hex += 2;
        len -= 2;
    }
    if (len == 0 || (len & 1) != 0) return false;
    out.resize(len / 2);
    for (size_t i = 0; i < len; i += 2) {
        int8_t hi = hex_nibble(static_cast<unsigned char>(hex[i]));
        int8_t lo = hex_nibble(static_cast<unsigned char>(hex[i + 1]));
        if (hi < 0 || lo < 0) {
            out.clear();
            return false;
        }
        out[i / 2] = static_cast<unsigned char>((hi << 4) | lo);
    }
    return true;
}
// Strips OGC GeoPackage Binary Header in-place (zero-copy)
inline WkbSpan strip_gpkg_header(const unsigned char* data, size_t len) {
    if (!data || len < 8) return {data, len, len == 0};
    // Check magic bytes 'G' (0x47), 'P' (0x50)
    if (data[0] != 0x47 || data[1] != 0x50) {
        return {data, len, false};
    }
    uint8_t flags = data[3];
    bool empty_flag = ((flags >> 4) & 0x01) != 0;
    uint8_t env_type = (flags >> 1) & 0x07;
    size_t env_bytes = 0;
    switch (env_type) {
        case 0: env_bytes = 0;  break; // No envelope
        case 1: env_bytes = 32; break; // XY (4 doubles)
        case 2: env_bytes = 48; break; // XYZ (6 doubles)
        case 3: env_bytes = 48; break; // XYM (6 doubles)
        case 4: env_bytes = 64; break; // XYZM (8 doubles)
        default: return {nullptr, 0, true}; // Invalid GPKG envelope indicator
    }
    size_t offset = 8 + env_bytes;
    if (len <= offset) {
        return {nullptr, 0, true};
    }
    return {data + offset, len - offset, empty_flag};
}
```

### 2. Parsing into OGRGeometry (ISO WKB and PostGIS EWKB)

Modern GDAL (>= 2.3) handles PostGIS EWKB SRID flags (`0x20000000`) automatically inside `OGRGeometryFactory::createFromWkb()`.

```cpp
inline OGRGeometry* parse_wkb_span(const WkbSpan& span) {
    if (span.is_empty || !span.data || span.size == 0) {
        return nullptr;
    }
    OGRGeometry* geom = nullptr;
    OGRErr err = OGRGeometryFactory::createFromWkb(
        span.data,
        nullptr,
        &geom,
        static_cast<int>(span.size)
    );
    if (err != OGRERR_NONE || !geom) {
        return nullptr;
    }
    return geom;
}
```

### 3. Unified Rcpp entry point

This accepts either a `List` of `RawVector`s (from `DBI::dbGetQuery()` on GeoPackage, DuckDB `ST_AsWKB`, or PostGIS `ST_AsBinary`) or a `CharacterVector` (from raw PostGIS hex EWKB queries). Reusing a single `std::vector<unsigned char> hex_buf` across rows keeps heap allocations to one per call.

```cpp
#include <Rcpp.h>
#include "spatVector.h"
#include "wkb_utils.h"
// [[Rcpp::export]]
SpatVector vect_from_wkb_rcpp(SEXP x, std::string crs = "") {
    SpatVector out;
    out.setSRS(crs);
    std::vector<unsigned char> hex_buf;
    if (TYPEOF(x) == VECSXP) {
        // List of raw vectors (standard WKB, EWKB, or GeoPackage blobs)
        Rcpp::List lst(x);
        R_xlen_t n = lst.size();
        for (R_xlen_t i = 0; i < n; ++i) {
            SEXP elem = lst[i];
            if (Rf_isNull(elem) || TYPEOF(elem) != RAWSXP) {
                out.addGeom(SpatGeom()); // Preserve row alignment for NULL geometries
                continue;
            }
            const unsigned char* ptr = RAW(elem);
            size_t len = static_cast<size_t>(Rf_xlength(elem));
            WkbSpan span = strip_gpkg_header(ptr, len);
            OGRGeometry* ogr_g = parse_wkb_span(span);
            if (ogr_g) {
                // Convert OGRGeometry -> SpatGeom using terra's existing OGR converter
                out.addGeom(ogr_to_spat_geom(ogr_g));
                OGRGeometryFactory::destroyGeometry(ogr_g);
            } else {
                out.addGeom(SpatGeom());
            }
        }
    } else if (TYPEOF(x) == STRSXP) {
        // Character vector of hex-encoded WKB / EWKB
        Rcpp::CharacterVector chr(x);
        R_xlen_t n = chr.size();
        for (R_xlen_t i = 0; i < n; ++i) {
            if (chr[i] == NA_STRING) {
                out.addGeom(SpatGeom());
                continue;
            }
            const char* str = CHAR(chr[i]);
            size_t len = static_cast<size_t>(Rf_length(chr[i]));
            if (decode_hex_wkb(str, len, hex_buf)) {
                WkbSpan span = strip_gpkg_header(hex_buf.data(), hex_buf.size());
                OGRGeometry* ogr_g = parse_wkb_span(span);
                if (ogr_g) {
                    out.addGeom(ogr_to_spat_geom(ogr_g));
                    OGRGeometryFactory::destroyGeometry(ogr_g);
                    continue;
                }
            }
            out.addGeom(SpatGeom());
        }
    } else {
        Rcpp::stop("WKB input must be a list of raw vectors or a character vector of hex strings");
    }
    return out;
}
```

### Implementation notes

- **Row alignment on NULL / empty:** Adding an empty `SpatGeom()` whenever a
  database row has NULL or an empty GPKG geometry keeps the geometry count
  strictly equal to `nrow(df)`, so `values(v) <- df` stays aligned.
- **SpatiaLite blobs:** If you also want to support raw SpatiaLite blobs
  without requiring `ST_AsBinary()` in SQL, SpatiaLite blobs start with
  `0x00`, followed by byte order, 4-byte SRID, 32-byte MBR, and `0x7C` at
  byte 38—so a similar 10-line `strip_spatialite_header()` check can sit
  right next to `strip_gpkg_header()`.
- **Zero-copy fast path:** For `RAWSXP` inputs, `RAW(elem)` points directly
  into R's memory and `strip_gpkg_header()` only advances the pointer by
  `8 + env_bytes`, so no byte copying occurs before GDAL reads the
  coordinates.

## Session 4: The `.rast_dbi()` helper

> **User prompt:** Design the companion `.rast_dbi()` helper that handles
> both GDAL handoff for stored PostGIS/GPKG rasters and `/vsimem/` for
> arbitrary SQL raster queries.

**Response:** `.rast_dbi()` splits cleanly into two paths: GDAL handoff when
reading a stored table (preserving out-of-memory block reading and overviews)
and a `/vsimem/` bridge when running arbitrary SQL raster queries that return
binary blobs.

### 1. Core `.rast_dbi()` helper (R)

```r
.rast_dbi <- function(x, layer = NULL, query = NULL, schema = NULL,
                      mode = 2L, where = NULL, ...) {
  if (!requireNamespace("DBI", quietly = TRUE)) {
    error("rast", "package 'DBI' is required to read from database connections")
  }
  if (is.null(layer) && is.null(query)) {
    error("rast", "provide either 'layer' (table name) or 'query' (SQL string)")
  }
  backend <- .dbi_backend(x)
  # Path A: Stored table -> GDAL Handoff (out-of-memory)
  if (!is.null(layer) && is.null(query)) {
    dsn <- .dbi_to_gdal_dsn(x, layer = layer, backend = backend,
                            schema = schema, mode = mode, where = where)
    if (!is.null(dsn)) {
      return(rast(dsn, ...))
    }
    error("rast", "GDAL handoff is not supported for this DBI backend; supply a SQL 'query' returning a raster blob")
  }
  # Path B: Arbitrary SQL -> DBI raw blob -> C++ /vsimem/ bridge
  df <- DBI::dbGetQuery(x, query)
  if (nrow(df) == 0L) {
    error("rast", "SQL query returned 0 rows")
  }
  blobs <- .dbi_extract_raster_blobs(df)
  if (length(blobs) == 1L) {
    return(rast_from_raw_rcpp(blobs[[1L]]))
  }
  # Multi-row result (e.g., tiled PostGIS query): load each tile and return SpatRasterCollection
  tiles <- lapply(blobs, rast_from_raw_rcpp)
  sprc(tiles)
}
```

### 2. GDAL handoff DSN builder

`DBI::dbGetInfo()` exposes connection metadata for RPostgres and RSQLite, letting you construct a native GDAL connection string without extra packages.

```r
.dbi_to_gdal_dsn <- function(conn, layer, backend, schema = NULL,
                             mode = 2L, where = NULL) {
  info <- DBI::dbGetInfo(conn)
  if (backend == "postgis") {
    # Split optional "schema.table" notation
    parts <- strsplit(layer, "\\.", fixed = FALSE)[[1L]]
    if (length(parts) > 1L && is.null(schema)) {
      schema <- parts[1L]
      layer  <- parts[2L]
    }
    kv <- c(
      dbname = info$dbname,
      host   = info$host,
      port   = info$port,
      user   = info$username %||% info$user,
      schema = schema,
      table  = layer,
      mode   = as.character(mode)
    )
    kv <- kv[!vapply(kv, function(v) is.null(v) || !nzchar(as.character(v)), logical(1L))]
    dsn_parts <- sprintf("%s='%s'", names(kv), gsub("'", "\\\\'", as.character(kv)))
    if (!is.null(where) && nzchar(where)) {
      dsn_parts <- c(dsn_parts, sprintf("where='%s'", gsub("'", "\\\\'", where)))
    }
    return(paste("PG:", paste(dsn_parts, collapse = " "), sep = ""))
  }
  if (backend == "sqlite") {
    db_path <- info$dbname
    if (is.null(db_path) || db_path == ":memory:" || !nzchar(db_path)) {
      return(NULL)
    }
    return(sprintf("GPKG:%s:%s", db_path, layer))
  }
  NULL
}
.dbi_extract_raster_blobs <- function(df) {
  is_blob <- vapply(df, function(col) {
    inherits(col, "blob") || (is.list(col) && length(col) > 0L && is.raw(col[[1L]]))
  }, logical(1L))
  if (!any(is_blob)) {
    error("rast", "query must return a binary raster column (e.g., via PostGIS ST_AsGDALRaster())")
  }
  col <- unclass(df[[which(is_blob)[1L]]])
  # Drop NULL/empty rows
  col[!vapply(col, function(b) is.null(b) || length(b) == 0L, logical(1L))]
}
```

**Credential caveat for PostGIS:** `RPostgres::dbGetInfo()` intentionally omits the password. GDAL's PostGISRaster driver will pick up credentials from `PGPASSWORD`, `~/.pgpass`, or `pg_service.conf`. If a user connected with an inline password in `dbConnect()`, GDAL handoff will fail unless they set `PGPASSWORD` or use the query path.

### 3. C++ `/vsimem/` bridge (`src/rast_vsimem.cpp`)

For SQL queries such as `SELECT ST_AsGDALRaster(ST_Union(rast), 'GTiff') FROM elev`, the raster is already in RAM as an R raw vector. The safest lifecycle pattern is to mount the buffer in `/vsimem/` with `bTakeOwnership = FALSE`, read the raster values into an in-memory `SpatRaster`, and immediately `VSIUnlink()` before returning—avoiding leaked `/vsimem/` buffers or dangling pointers.

```cpp
#include <Rcpp.h>
#include <atomic>
#include <string>
#include "cpl_vsi.h"
#include "spatRaster.h"
static std::atomic<uint64_t> g_vsimem_counter{0};
// [[Rcpp::export]]
SpatRaster rast_from_raw_rcpp(Rcpp::RawVector raw_buf) {
    if (raw_buf.size() == 0) {
        Rcpp::stop("empty raster buffer");
    }
    // Unique virtual path; GDAL identifies format via magic bytes (GeoTIFF, PNG, JP2, etc.)
    uint64_t id = ++g_vsimem_counter;
    std::string vsi_path = "/vsimem/terra_dbi_" + std::to_string(id);
    // Mount R's raw buffer without copying (bTakeOwnership = FALSE)
    VSILFILE* fp = VSIFileFromMemBuffer(
        vsi_path.c_str(),
        reinterpret_cast<GByte*>(RAW(raw_buf)),
        static_cast<vsi_l_offset>(raw_buf.size()),
        FALSE
    );
    if (!fp) {
        Rcpp::stop("failed to mount raster buffer in /vsimem/");
    }
    VSIFCloseL(fp);
    SpatRaster out;
    SpatOptions opt;
    bool ok = out.constructFromFile(vsi_path, {}, {}, {}, {}, false, false, {});
    if (ok) {
        // Materialize values into terra's in-memory storage before unlinking /vsimem/
        out.readAll();
    }
    // Always unlink so GDAL does not retain a pointer to R's GC-managed buffer
    VSIUnlink(vsi_path.c_str());
    if (!ok) {
        Rcpp::stop("GDAL could not open raster blob from /vsimem/");
    }
    return out;
}
```

### Key design details

- **Zero-copy mount:** Passing `bTakeOwnership = FALSE` to
  `VSIFileFromMemBuffer()` avoids duplicating the raw buffer in C++ while
  GDAL decodes the GeoTIFF/PNG/JPEG2000 stream. Calling `out.readAll()`
  followed by `VSIUnlink()` guarantees GDAL never touches R's memory after
  the function returns.
- **PostGIS `mode = 2L`:** In GDAL's PostGISRaster driver, `mode=2` treats
  all rows in the table as tiles of a single seamless raster (the usual case
  for `raster2pgsql -t`). Exposing `mode` as an argument lets users switch to
  `mode=1` when each row is an independent raster.
- **Multi-row SQL queries:** Returning a `SpatRasterCollection` (`sprc`) when
  a SQL query yields multiple raster blobs avoids silently mosaicking tiles
  that might have different resolutions or CRS, while letting the user call
  `merge()` or `mosaic()` explicitly.

## Session 5: Write helpers for vectors and rasters

> **User prompt:** Design `writeVector` and `writeRaster` helpers for DBI
> connections using WKB inserts and PostGIS raster creation without adding
> heavy dependencies.

**Response:** Writing `SpatVector` and `SpatRaster` objects back to a DBI
connection without heavy dependencies mirrors the read path: serialize
geometries or rasters to binary in terra, then push them through standard DBI
parameterized statements inside a transaction.

### 1. `.write_vect_dbi()`: WKB insert + native geometry cast

Writing raw WKB via `DBI::dbWriteTable()` works across backends, but leaves
the geometry column as a plain `bytea`/`BLOB`. A clean two-step approach
inside `DBI::dbWithTransaction()` creates the table with `dbWriteTable()`
(handling all attribute types automatically) and then converts the WKB column
to a native spatial type with its SRID, or uses `ST_GeomFromWKB()` directly.

```r
.write_vect_dbi <- function(x, conn, layer, geom = "geom",
                            overwrite = FALSE, append = FALSE,
                            spatial_index = TRUE, ...) {
  if (!requireNamespace("DBI", quietly = TRUE)) {
    error("writeVector", "package 'DBI' is required to write to database connections")
  }
  if (overwrite && append) {
    error("writeVector", "cannot set both 'overwrite = TRUE' and 'append = TRUE'")
  }
  backend <- .dbi_backend(conn)
  srid <- .crs_to_srid(crs(x))
  # 1. Build data.frame with WKB list-column
  df <- as.data.frame(x)
  wkb_list <- geom(x, wkb = TRUE) # terra's existing C++ WKB serializer
  # GeoPackage requires the 'GP' binary header ahead of ISO WKB
  if (backend == "sqlite" && .is_gpkg_conn(conn)) {
    wkb_list <- lapply(wkb_list, .add_gpkg_header, srid = srid)
  }
  # DBI::dbWriteTable expects a blob/list-of-raw column for binary types
  df[[geom]] <- structure(wkb_list, class = "blob")
  tbl_id  <- DBI::dbQuoteIdentifier(conn, layer)
  geom_id <- DBI::dbQuoteIdentifier(conn, geom)
  DBI::dbWithTransaction(conn, {
    if (overwrite && DBI::dbExistsTable(conn, layer)) {
      DBI::dbRemoveTable(conn, layer)
    }
    if (append && DBI::dbExistsTable(conn, layer)) {
      .dbi_append_wkb(conn, df, layer, geom, backend, srid)
    } else {
      DBI::dbWriteTable(conn, layer, df, overwrite = FALSE, append = FALSE)
      .dbi_promote_geom_col(conn, tbl_id, geom_id, backend, srid, spatial_index)
    }
  })
  invisible(TRUE)
}
```

### Backend geometry promotion and SRID helpers

```r
.dbi_promote_geom_col <- function(conn, tbl_id, geom_id, backend, srid, spatial_index) {
  if (backend == "postgis") {
    # Convert bytea WKB -> PostGIS GEOMETRY with SRID
    sql <- sprintf(
      "ALTER TABLE %s ALTER COLUMN %s TYPE geometry USING ST_SetSRID(ST_GeomFromWKB(%s), %d)",
      tbl_id, geom_id, geom_id, as.integer(srid)
    )
    DBI::dbExecute(conn, sql)
    if (spatial_index) {
      idx_name <- DBI::dbQuoteIdentifier(conn, paste0("idx_", gsub('"', "", tbl_id), "_", gsub('"', "", geom_id)))
      DBI::dbExecute(conn, sprintf("CREATE INDEX %s ON %s USING GIST (%s)", idx_name, tbl_id, geom_id))
    }
  } else if (backend == "duckdb") {
    # DuckDB spatial extension: cast BLOB -> GEOMETRY
    DBI::dbExecute(conn, sprintf(
      "ALTER TABLE %s ALTER COLUMN %s TYPE GEOMETRY USING ST_GeomFromWKB(%s)",
      tbl_id, geom_id, geom_id
    ))
  }
  # Note: For GeoPackage, register the table in gpkg_contents & gpkg_geometry_columns
  # (or hand off to terra::writeVector(x, db_path, filetype = "GPKG", insert = TRUE)).
}
.dbi_append_wkb <- function(conn, df, layer, geom, backend, srid) {
  # Stage into a temp table, then INSERT ... SELECT with ST_GeomFromWKB()
  tmp <- paste0("terra_tmp_", format(Sys.time(), "%Y%m%d%H%M%S"), "_", sample.int(1e5, 1L))
  DBI::dbWriteTable(conn, tmp, df, temporary = TRUE)
  cols <- names(df)
  q_cols <- vapply(cols, function(c) as.character(DBI::dbQuoteIdentifier(conn, c)), character(1L))
  select_exprs <- q_cols
  g_idx <- match(geom, cols)
  if (backend == "postgis") {
    select_exprs[g_idx] <- sprintf("ST_SetSRID(ST_GeomFromWKB(%s), %d)", q_cols[g_idx], as.integer(srid))
  } else if (backend == "duckdb") {
    select_exprs[g_idx] <- sprintf("ST_GeomFromWKB(%s)", q_cols[g_idx])
  }
  sql <- sprintf(
    "INSERT INTO %s (%s) SELECT %s FROM %s",
    DBI::dbQuoteIdentifier(conn, layer),
    paste(q_cols, collapse = ", "),
    paste(select_exprs, collapse = ", "),
    DBI::dbQuoteIdentifier(conn, tmp)
  )
  DBI::dbExecute(conn, sql)
  DBI::dbRemoveTable(conn, tmp)
}
.crs_to_srid <- function(crs_wkt) {
  if (is.null(crs_wkt) || !nzchar(crs_wkt)) return(0L)
  # Extract EPSG code from terra's crs(x, describe = TRUE) or WKT2 ID["EPSG",xxxx]
  m <- regmatches(crs_wkt, regexec('ID\\["EPSG",([0-9]+)\\]\\s*\\]?$', crs_wkt))[[1L]]
  if (length(m) >= 2L) as.integer(m[2L]) else 0L
}
```

**Why stage into a temp table on append?** Calling `DBI::dbWriteTable(..., temporary = TRUE)` lets the DBI driver use its fastest bulk-load path (`COPY` in RPostgres, Arrow/Appender in duckdb) instead of row-by-row parameterized `INSERT`s, then converts the geometry column in one set-based SQL statement.

### 2. `.write_rast_dbi()`: PostGIS `ST_FromGDALRaster` and GPKG handoff

For rasters, PostGIS accepts GeoTIFF (or any GDAL-supported format) bytes directly via `ST_FromGDALRaster($1)`. For GeoPackage (`SQLiteConnection`), handing off to `terra::writeRaster()` with `APPEND_SUBDATASET=YES` avoids reimplementing GPKG tile pyramid tables in SQL.

```r
.write_rast_dbi <- function(x, conn, layer, rast_col = "rast",
                            tile_size = c(256L, 256L), overwrite = FALSE,
                            spatial_index = TRUE, ...) {
  if (!requireNamespace("DBI", quietly = TRUE)) {
    error("writeRaster", "package 'DBI' is required to write to database connections")
  }
  backend <- .dbi_backend(conn)
  # Path A: GeoPackage -> GDAL Handoff
  if (backend == "sqlite") {
    db_path <- DBI::dbGetInfo(conn)$dbname
    if (is.null(db_path) || db_path == ":memory:" || !nzchar(db_path)) {
      error("writeRaster", "cannot write SpatRaster to an in-memory SQLite database")
    }
    return(writeRaster(
      x,
      filename = db_path,
      filetype = "GPKG",
      gdal = c("APPEND_SUBDATASET=YES", paste0("RASTER_TABLE=", layer)),
      overwrite = overwrite,
      ...
    ))
  }
  # Path B: PostGIS -> /vsimem/ GeoTIFF -> ST_FromGDALRaster()
  if (backend != "postgis") {
    error("writeRaster", "writing SpatRaster via DBI is currently supported for PostGIS and GeoPackage")
  }
  tbl_id  <- DBI::dbQuoteIdentifier(conn, layer)
  col_id  <- DBI::dbQuoteIdentifier(conn, rast_col)
  srid    <- .crs_to_srid(crs(x))
  DBI::dbWithTransaction(conn, {
    if (overwrite) {
      DBI::dbExecute(conn, sprintf("DROP TABLE IF EXISTS %s", tbl_id))
    }
    DBI::dbExecute(conn, sprintf(
      "CREATE TABLE IF NOT EXISTS %s (rid SERIAL PRIMARY KEY, %s RASTER)",
      tbl_id, col_id
    ))
    # Serialize raster (or tile blocks) to GeoTIFF bytes in /vsimem/ and insert
    raw_gtiff <- rast_to_raw_rcpp(x, driver = "GTiff")
    if (!is.null(tile_size) && length(tile_size) == 2L) {
      # Let PostGIS tile the raster server-side into uniform blocks
      sql <- sprintf(
        "INSERT INTO %s (%s) SELECT ST_Tile(ST_SetSRID(ST_FromGDALRaster($1), %d), %d, %d)",
        tbl_id, col_id, as.integer(srid), as.integer(tile_size[1L]), as.integer(tile_size[2L])
      )
    } else {
      sql <- sprintf(
        "INSERT INTO %s (%s) VALUES (ST_SetSRID(ST_FromGDALRaster($1), %d))",
        tbl_id, col_id, as.integer(srid)
      )
    }
    DBI::dbExecute(conn, sql, params = list(list(raw_gtiff)))
    # Register PostGIS raster constraints (required for GDAL PostGISRaster mode=2 reads)
    DBI::dbExecute(conn, sprintf(
      "SELECT AddRasterConstraints(%s, %s)",
      DBI::dbQuoteString(conn, layer),
      DBI::dbQuoteString(conn, rast_col)
    ))
    if (spatial_index) {
      idx_name <- DBI::dbQuoteIdentifier(conn, paste0("idx_", layer, "_", rast_col))
      DBI::dbExecute(conn, sprintf(
        "CREATE INDEX %s ON %s USING GIST (ST_ConvexHull(%s))",
        idx_name, tbl_id, col_id
      ))
    }
  })
  invisible(TRUE)
}
```

### 3. C++ `/vsimem/` serializer (`src/rast_vsimem.cpp`)

The companion to `rast_from_raw_rcpp()` writes the `SpatRaster` to a unique `/vsimem/` path, copies the resulting bytes into an `Rcpp::RawVector`, and unlinks the virtual file immediately.

```cpp
#include <Rcpp.h>
#include <atomic>
#include <cstring>
#include <string>
#include "cpl_vsi.h"
#include "spatRaster.h"
static std::atomic<uint64_t> g_vsimem_write_counter{0};
// [[Rcpp::export]]
Rcpp::RawVector rast_to_raw_rcpp(SpatRaster x, std::string driver = "GTiff") {
    uint64_t id = ++g_vsimem_write_counter;
    std::string vsi_path = "/vsimem/terra_write_" + std::to_string(id) + ".tif";
    SpatOptions opt;
    opt.set_filetype(driver);
    opt.set_overwrite(true);
    // Write SpatRaster to GDAL's in-memory filesystem
    SpatRaster written = x.writeRaster(opt, vsi_path);
    if (written.hasError()) {
        VSIUnlink(vsi_path.c_str());
        Rcpp::stop("failed to serialize SpatRaster to /vsimem/: " + written.getError());
    }
    // Grab buffer pointer and size without taking ownership yet
    vsi_l_offset buf_size = 0;
    GByte* buf = VSIGetMemFileBuffer(vsi_path.c_str(), &buf_size, FALSE);
    if (!buf || buf_size == 0) {
        VSIUnlink(vsi_path.c_str());
        Rcpp::stop("empty /vsimem/ buffer after writing SpatRaster");
    }
    Rcpp::RawVector out(static_cast<R_xlen_t>(buf_size));
    std::memcpy(RAW(out), buf, static_cast<size_t>(buf_size));
    VSIUnlink(vsi_path.c_str());
    return out;
}
```

### Key practical notes

- **Large rasters and memory:** `rast_to_raw_rcpp(x)` holds one GeoTIFF in
  memory. For rasters too large for RAM, you can loop over
  `terra::makeTiles()` (or `readStart()` / `blocks()`) in R, serialize each
  chunk via `rast_to_raw_rcpp()`, and insert each chunk inside the same
  transaction.
- **`AddRasterConstraints()`:** Calling PostGIS's `AddRasterConstraints()` at
  the end of `.write_rast_dbi()` populates `raster_columns` with extent,
  pixel size, band count, and SRID—which GDAL's PostGISRaster driver relies
  on when reading the table back with `.rast_dbi(..., mode = 2L)`.
- **Parameter placeholder differences:** RPostgres uses `$1`, whereas RSQLite
  and duckdb use `?` (or `$1` in newer duckdb). Keeping the
  `ST_FromGDALRaster($1)` path scoped to PostGIS avoids placeholder
  mismatches.

## Session 6: External bridge package design

> **User prompt:** What if I want to create a bridge between a package that
> wants to provide terra facilities for DBI but is not part of terra itself?
> What is the minimal work I could do to map them over?

**Response:** Because terra already exports S4 generics (`vect`, `rast`,
`writeVector`, `writeRaster`), an external bridge package (e.g., `terradbi`)
can be 100% pure R with zero C++ and zero GDAL linking. The minimal work
splits cleanly into two small primitives in terra and four S4 method
registrations in the bridge package.

### 1. Minimal work in terra

To keep the bridge package free of C++ and GDAL dependencies, terra only
needs to expose binary-level in/out primitives:

1. **Expose raw ↔ `SpatRaster` (`/vsimem/`):**
   - Add `setMethod("rast", signature(x = "raw"), ...)` backed by
     `rast_from_raw_rcpp()` so any package can hand terra a GeoTIFF/PNG/JP2
     raw vector from a database blob.
   - Expose a serializer (e.g., `as.raw()` or an exported helper like
     `serialize_rast(x, filetype = "GTiff")`) backed by
     `rast_to_raw_rcpp()`.
2. **Ensure `vect()` handles WKB lists cleanly:**
   - terra already has WKB support (`vect(wkb)` and `geom(x, wkb = TRUE)`).
     Making sure `vect()` accepts a list of raw vectors (preserving
     NULL/empty rows for attribute alignment) and hex-encoded EWKB / GPKG
     headers in C++ removes the last reason the bridge package would ever
     need compiled code.
3. **Check `writeVector` / `writeRaster` generic signatures:**
   - Because terra's generics already dispatch on `(x, filename)`, an
     external package can register
     `signature(x = "SpatVector", filename = "DBIConnection")` directly—no
     changes to terra's generics are needed.
4. **(Optional) Soft discovery in terra:**
   - In terra's fallback `ANY` method for `vect()`/`rast()`, a 3-line check
     for `inherits(x, "DBIConnection")` can either load
     `namespace("terradbi")` if installed or emit a helpful error pointing
     the user to the bridge package.

### 2. Minimal work in the bridge package (`terradbi`)

Because DBI is in `Imports` of the bridge package (not terra), `R CMD check`
stays completely clean with standard S4 dispatch.

**`DESCRIPTION`**

```text
Imports:
    methods,
    DBI,
    terra
```

**`R/dbi-methods.R`**

```r
#' @importClassesFrom DBI DBIConnection
#' @importFrom terra vect rast writeVector writeRaster
NULL
#' @export
setMethod("vect", signature(x = "DBIConnection"),
  function(x, layer = NULL, query = NULL, geom = NULL, crs = NULL, ...) {
    .vect_dbi(x, layer = layer, query = query, geom = geom, crs = crs, ...)
  }
)
#' @export
setMethod("rast", signature(x = "DBIConnection"),
  function(x, layer = NULL, query = NULL, schema = NULL, mode = 2L, where = NULL, ...) {
    .rast_dbi(x, layer = layer, query = query, schema = schema, mode = mode, where = where, ...)
  }
)
#' @export
setMethod("writeVector", signature(x = "SpatVector", filename = "DBIConnection"),
  function(x, filename, layer, geom = "geom", overwrite = FALSE, append = FALSE, ...) {
    .write_vect_dbi(x, conn = filename, layer = layer, geom = geom,
                    overwrite = overwrite, append = append, ...)
  }
)
#' @export
setMethod("writeRaster", signature(x = "SpatRaster", filename = "DBIConnection"),
  function(x, filename, layer, rast_col = "rast", tile_size = c(256L, 256L),
           overwrite = FALSE, ...) {
    .write_rast_dbi(x, conn = filename, layer = layer, rast_col = rast_col,
                    tile_size = tile_size, overwrite = overwrite, ...)
  }
)
```

### 3. Why this split works well

| Concern | Handled by terra | Handled by bridge package |
|---|---|---|
| **Dependencies** | Zero new `Imports` (no DBI, no blob) | `Imports: DBI, terra` only; DB drivers stay in `Suggests` |
| **C++ / GDAL** | Owns `/vsimem/` and WKB/EWKB/GPKG parsing | Pure R—no `src/` directory, instant installs |
| **SQL dialects** | None | PostGIS, GeoPackage, SpatiaLite, DuckDB, ODBC quirks evolve independently of terra's release cycle |
| **User API** | Unchanged (`vect()`, `rast()`, `writeVector()`, `writeRaster()`) | Same generics work seamlessly once `library(terradbi)` is loaded |

One minor ergonomic detail: in `writeVector(x, filename, ...)` and
`writeRaster(x, filename, ...)`, the second argument is named `filename` in
terra's generic, so the S4 method signature must keep `filename` as the
parameter name even though the user passes a `DBIConnection` there
(positional calls like `writeVector(v, conn, layer = "parcels")` feel
completely natural).

## Session 7: Arrow stream bridge

> **User prompt:** Show how an external bridge package could pass
> `DBI::dbGetQueryArrow()` streams into terra without taking on heavy
> dependencies.

**Response:** Passing `DBI::dbGetQueryArrow()` streams into terra works with
zero arrow C++ dependencies because the Arrow C Data Interface is a tiny,
stable C ABI. `DBI::dbGetQueryArrow()` returns a `nanoarrow_array_stream`—an R
external pointer (`EXTPTRSXP`) wrapping a standard
`struct ArrowArrayStream*`—which the bridge package can hand straight to
terra without touching the data in R.

### 1. Bridge package side (pure R)

In the bridge package (`terradbi`), DBI and nanoarrow (a zero-dependency
C-library package) are the only pieces involved. If a backend supports Arrow
(like duckdb, adbc, or newer RPostgres), you pass the stream directly to
terra; otherwise you fall back to the standard `dbGetQuery()` path.

```r
.vect_dbi_arrow <- function(conn, sql, geom = NULL, crs = NULL) {
  # Returns a nanoarrow_array_stream (EXTPTRSXP wrapping ArrowArrayStream*)
  stream <- tryCatch(
    DBI::dbGetQueryArrow(conn, sql),
    error = function(e) NULL
  )
  if (is.null(stream)) {
    return(NULL) # Signal caller to fall back to DBI::dbGetQuery()
  }
  on.exit(stream$release(), add = TRUE)
  # Hand the raw external pointer straight to terra's S4 method
  terra::vect(stream, geom = geom, crs = crs)
}
```

In terra, you expose a single S4 method (or handle `inherits(x, "nanoarrow_array_stream")` in `vect()`'s `ANY` method):

```r
# In terra (no Imports needed; nanoarrow stays out of DESCRIPTION completely)
setMethod("vect", signature(x = "ANY"), function(x, geom = NULL, crs = "", ...) {
  if (inherits(x, "nanoarrow_array_stream")) {
    return(vect_from_arrow_stream_rcpp(x, geom_col = geom %||% "", crs = crs))
  }
  # ... existing fallback ...
})
```

### 2. terra C++ side (`src/arrow_stream.cpp`)

terra does not need to link against libarrow or nanoarrow. GDAL 3.6+ already ships the Arrow C Data Interface struct definitions in `ogr_recordbatch.h` (or you can vendor the ~60-line `ArrowSchema` / `ArrowArray` / `ArrowArrayStream` C structs directly).

The C++ reader pulls batches directly from the database driver's memory buffers, reads WKB slices with zero R allocations, and populates a `SpatVector` + `SpatDataFrame`.

```cpp
#include <Rcpp.h>
#include <cstdint>
#include <cstring>
#include <string>
#include <vector>
#include "ogr_recordbatch.h" // Defines ArrowSchema, ArrowArray, ArrowArrayStream (GDAL >= 3.6)
#include "spatVector.h"
#include "wkb_utils.h"       // strip_gpkg_header(), parse_wkb_span()
// Helper: check if an ArrowSchema child carries GeoArrow WKB extension metadata
// (or matches the user-supplied geom_col name)
static int find_geom_column(const ArrowSchema& schema, const std::string& geom_col) {
    for (int64_t i = 0; i < schema.n_children; ++i) {
        const ArrowSchema* child = schema.children[i];
        if (!geom_col.empty() && child->name && geom_col == child->name) {
            return static_cast<int>(i);
        }
    }
    // Fallback: pick first binary ('z') or large_binary ('Z') column
    for (int64_t i = 0; i < schema.n_children; ++i) {
        const char* fmt = schema.children[i]->format;
        if (fmt && (std::strcmp(fmt, "z") == 0 || std::strcmp(fmt, "Z") == 0)) {
            return static_cast<int>(i);
        }
    }
    return -1;
}
// Helper: check Arrow validity bitmap (buffers[0]); NULL bitmap means all valid
static inline bool is_valid_row(const void* validity_buf, int64_t row_idx) {
    if (!validity_buf) return true;
    const auto* bits = static_cast<const uint8_t*>(validity_buf);
    return (bits[row_idx >> 3] & (1u << (row_idx & 7))) != 0;
}
// [[Rcpp::export]]
SpatVector vect_from_arrow_stream_rcpp(SEXP stream_xptr,
                                       std::string geom_col = "",
                                       std::string crs = "") {
    if (TYPEOF(stream_xptr) != EXTPTRSXP) {
        Rcpp::stop("expected a nanoarrow_array_stream external pointer");
    }
    auto* stream = static_cast<ArrowArrayStream*>(R_ExternalPtrAddr(stream_xptr));
    if (!stream || !stream->release) {
        Rcpp::stop("ArrowArrayStream is null or already released");
    }
    ArrowSchema schema{};
    if (stream->get_schema(stream, &schema) != 0) {
        Rcpp::stop("failed to read ArrowSchema from stream");
    }
    int g_idx = find_geom_column(schema, geom_col);
    if (g_idx < 0) {
        if (schema.release) schema.release(&schema);
        Rcpp::stop("could not find a binary WKB geometry column in Arrow stream");
    }
    bool is_large_binary = (std::strcmp(schema.children[g_idx]->format, "Z") == 0);
    SpatVector out;
    out.setSRS(crs);
    // Pull batches until end-of-stream (batch.release == nullptr)
    ArrowArray batch{};
    while (stream->get_next(stream, &batch) == 0) {
        if (!batch.release) break; // End of stream
        const ArrowArray* geom_arr = batch.children[g_idx];
        const void* validity = geom_arr->buffers[0];
        const auto* data_buf = static_cast<const unsigned char*>(geom_arr->buffers[2]);
        for (int64_t r = 0; r < batch.length; ++r) {
            int64_t idx = r + geom_arr->offset;
            if (!is_valid_row(validity, idx)) {
                out.addGeom(SpatGeom());
                continue;
            }
            int64_t start = 0, end = 0;
            if (is_large_binary) {
                const auto* offsets = static_cast<const int64_t*>(geom_arr->buffers[1]);
                start = offsets[idx];
                end   = offsets[idx + 1];
            } else {
                const auto* offsets = static_cast<const int32_t*>(geom_arr->buffers[1]);
                start = offsets[idx];
                end   = offsets[idx + 1];
            }
            WkbSpan span = strip_gpkg_header(data_buf + start, static_cast<size_t>(end - start));
            OGRGeometry* ogr_g = parse_wkb_span(span);
            if (ogr_g) {
                out.addGeom(ogr_to_spat_geom(ogr_g));
                OGRGeometryFactory::destroyGeometry(ogr_g);
            } else {
                out.addGeom(SpatGeom());
            }
        }
        // Append non-geometry attribute columns from batch.children[c] into out.df
        // (mapping Arrow formats: 'i' -> int32, 'l' -> int64, 'g' -> double, 'u'/'U' -> string, 'b' -> bool)
        batch.release(&batch);
    }
    if (schema.release) schema.release(&schema);
    return out;
}
```

### 3. Key implementation details

- **Ownership and safety:** Never call `stream->release(stream)` inside
  `vect_from_arrow_stream_rcpp()` unless you also clear the external
  pointer—leaving release to the R `on.exit(stream$release())` (or
  nanoarrow's finalizer) prevents double-free bugs. You do own and must
  release `schema` and each `batch` returned by `get_schema()` /
  `get_next()`.
- **Why this beats `dbGetQuery()` for large tables:** With `dbGetQuery()`, R
  allocates one `RAWSXP` per row (millions of small GC-tracked objects). With
  `dbGetQueryArrow()`, all WKB geometries in a batch live in a single
  contiguous `buffers[2]` byte array, and terra reads them directly before
  releasing the batch.
- **GeoArrow CRS auto-detection:** If the database driver attaches
  `ARROW:extension:metadata` (a JSON string containing `"crs": ...` per the
  GeoArrow spec) to `schema.children[g_idx]->metadata`, terra can parse that
  CRS automatically when `crs == ""`.

## Architecture summary

<!-- This section is a synthesis for planning. It is not part of the original
conversation, but it consolidates the design decisions above. -->

### Proposed package boundary

```text
terra                 terradbi                  DBI drivers
-----                 --------                  -----------
vect(wkb)     <----   .vect_dbi()       <----   dbGetQuery()
rast(raw)     <----   .rast_dbi()       <----   dbGetQuery()
geom(wkb=)    ---->   .write_vect_dbi() ---->   dbWriteTable()
writeRaster() <----   .write_rast_dbi() ---->   dbExecute()
                      S4 methods for
                      DBIConnection
```

- `terra` stays free of hard DBI dependencies.
- `terradbi` owns DBI dispatch, SQL dialect handling, and optional Arrow
  streams.
- Database drivers (`RPostgres`, `RSQLite`, `duckdb`, `odbc`) remain in
  `Suggests`; only `DBI` and `terra` are imported.

### Read/write matrix

| Operation | Stored table / layer | Arbitrary SQL |
|---|---|---|
| Read `SpatVector` | Metadata lookup + `ST_AsBinary` / raw GPKG blob → WKB → terra | `dbGetQuery()` + geometry-column inference → WKB → terra |
| Read `SpatRaster` | GDAL DSN handoff (`PG:... mode=2`, `GPKG:path:table`) | Raw blob → `/vsimem/` → `SpatRaster`; multiple rows → `sprc` |
| Write `SpatVector` | `dbWriteTable()` + geometry promotion (`ST_GeomFromWKB`, `ST_SetSRID`) | Temp-table staging + `INSERT ... SELECT` |
| Write `SpatRaster` | PostGIS `ST_FromGDALRaster()` + `AddRasterConstraints()`; GPKG via `terra::writeRaster()` | `/vsimem/` GeoTIFF serialization + parameterized insert |

### Implementation risks and open questions

1. **Credential handoff:** `DBI::dbGetInfo()` does not expose passwords.
   Document `PGPASSWORD`, `~/.pgpass`, or `pg_service.conf`, and prefer the
   query path when credentials are only available inside the connection.
2. **Geometry-column inference:** Hex EWKB strings, raw blobs, GeoPackage
   headers, and SpatiaLite blobs all need distinct handling. The
   `geom`/`crs` arguments should remain explicit escape hatches.
3. **Schema-qualified identifiers:** `DBI::dbQuoteIdentifier()` treats
   `"schema.table"` as one identifier. Normalize to `DBI::Id()` or split
   before quoting.
4. **CRS authority:** Prefer `srtext`/`definition` from the backend catalog;
   fall back to SRID (`EPSG:<n>`) and finally to `""`.
5. **Arrow compatibility:** `dbGetQueryArrow()` is not universal. Treat it as
   an optional fast path with a `dbGetQuery()` fallback.
6. **Raster memory:** The `/vsimem/` bridge materializes one raster in RAM.
   Large rasters need block/tile iteration or the GDAL handoff path.
7. **CRAN checks:** Keep DBI in `Suggests` for terra; in `terradbi`, use
   `Imports: DBI, terra` and register S4 methods against `DBIConnection`.
8. **Testing matrix:** At minimum, cover PostGIS, GeoPackage/SpatiaLite,
   DuckDB, and a generic/ODBC backend; include NULL geometries, empty
   results, multi-row raster results, and CRS round-trips.