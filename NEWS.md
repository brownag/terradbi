# terradbi (development version)

* Extended `terra::vect(conn, layer = ...)` to support named feature layers on
  DuckDB (`duckdb_connection`, via the `spatial` extension and `ST_AsWKB()`) and
  PostGIS (`PqConnection`, via `geometry_columns`/`geography_columns` and
  `ST_AsEWKB()`), including `"schema.table"` addressing and `geom`
  disambiguation for multi-geometry tables.
* Extended `terra::writeVector()` for `DBIConnection` to support writing and
  replacing (`overwrite = TRUE`) named spatial tables on DuckDB connections via
  WKB staging and `ST_GeomFromWKB()`.
* Added exported `writeRasterBlob()` helper to serialize a `SpatRaster` via
  `terra::writeRaster()` and store the resulting BLOB in a DBI table for
  read-back with `terra::rast(conn, query = ...)`.

# terradbi 0.1.0

* Added `terra::vect()` methods for `DBIConnection` supporting SQL `query`
  execution and named GeoPackage `layer` reads, with fast bulk Well-Known
  Binary (WKB) decoding, hex-encoded WKB/EWKB character column support in
  `query` reads (plain hex, `0x`/`0X`, and `\x` prefixes via explicit `geom`),
  and automatic per-row fallback diagnostics.
* Added `terra::writeVector()` method for `DBIConnection` to append or replace
  (`overwrite = TRUE`) named vector layers in existing GeoPackages, with
  case-insensitive collision checks, advisory-lock serialization across
  concurrent `terradbi` writers, and read-back verification.
* Added `terra::rast()` methods for `DBIConnection` supporting named GeoPackage
  raster `layer` reads (rejecting empty 0-tile layers) and `query`-backed
  in-memory decoding of GDAL-readable raster BLOBs into `SpatRaster` or
  `SpatRasterCollection` objects.
* Added `terra::writeRaster()` method for `DBIConnection` to append named
  raster tables to existing GeoPackages, with exact 1-4 band `INT1U` round-trip
  via `gpkg_metadata` (`BAND_COUNT`), post-write 0-tile verification, and
  advisory-lock serialization across concurrent `terradbi` writers.
