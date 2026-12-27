.geopackage_inject_band_count_xml <- function(xml, bands) {
    band_entry <- paste0('<MDI key="BAND_COUNT">', bands, "</MDI>")
    if (is.na(xml) || !nzchar(trimws(xml))) {
        return(paste0(
            "<GDALMultiDomainMetadata>\n",
            '  <Metadata domain="IMAGE_STRUCTURE">\n',
            "    ", band_entry, "\n",
            "  </Metadata>\n",
            "</GDALMultiDomainMetadata>"
        ))
    }
    if (grepl('<MDI\\s+key=["\']BAND_COUNT["\']\\s*>', xml, perl = TRUE)) {
        return(sub(
            '<MDI\\s+key=["\']BAND_COUNT["\']\\s*>.*?</MDI>',
            band_entry,
            xml,
            perl = TRUE
        ))
    }
    if (grepl('<Metadata\\s+domain=["\']IMAGE_STRUCTURE["\']\\s*>', xml, perl = TRUE)) {
        return(sub(
            '(<Metadata\\s+domain=["\']IMAGE_STRUCTURE["\']\\s*>)',
            paste0("\\1\n    ", band_entry),
            xml,
            perl = TRUE
        ))
    }
    if (grepl('<Metadata\\s+domain=["\']IMAGE_STRUCTURE["\']\\s*/>', xml, perl = TRUE)) {
        return(sub(
            '<Metadata\\s+domain=["\']IMAGE_STRUCTURE["\']\\s*/>',
            paste0(
                '<Metadata domain="IMAGE_STRUCTURE">\n',
                "    ", band_entry, "\n",
                "  </Metadata>"
            ),
            xml,
            perl = TRUE
        ))
    }
    if (grepl("</GDALMultiDomainMetadata>", xml, fixed = TRUE)) {
        return(sub(
            "</GDALMultiDomainMetadata>",
            paste0(
                '  <Metadata domain="IMAGE_STRUCTURE">\n',
                "    ", band_entry, "\n",
                "  </Metadata>\n",
                "</GDALMultiDomainMetadata>"
            ),
            xml,
            fixed = TRUE
        ))
    }
    paste0(
        "<GDALMultiDomainMetadata>\n",
        '  <Metadata domain="IMAGE_STRUCTURE">\n',
        "    ", band_entry, "\n",
        "  </Metadata>\n",
        "</GDALMultiDomainMetadata>"
    )
}

.geopackage_ensure_metadata_tables <- function(conn, tables) {
    if (!"gpkg_metadata" %in% tables) {
        DBI::dbExecute(conn, paste(
            "CREATE TABLE IF NOT EXISTS main.gpkg_metadata (",
            "id INTEGER CONSTRAINT m_pk PRIMARY KEY ASC NOT NULL,",
            "md_scope TEXT NOT NULL DEFAULT 'dataset',",
            "md_standard_uri TEXT NOT NULL,",
            "mime_type TEXT NOT NULL DEFAULT 'text/xml',",
            "metadata TEXT NOT NULL DEFAULT '')"
        ))
    }
    if (!"gpkg_metadata_reference" %in% tables) {
        DBI::dbExecute(conn, paste(
            "CREATE TABLE IF NOT EXISTS main.gpkg_metadata_reference (",
            "reference_scope TEXT NOT NULL,",
            "table_name TEXT,",
            "column_name TEXT,",
            "row_id_value INTEGER,",
            "timestamp DATETIME NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ','now')),",
            "md_file_id INTEGER NOT NULL,",
            "md_parent_id INTEGER,",
            "CONSTRAINT crmr_mfi_fk FOREIGN KEY (md_file_id) REFERENCES gpkg_metadata(id),",
            "CONSTRAINT crmr_mpi_fk FOREIGN KEY (md_parent_id) REFERENCES gpkg_metadata(id))"
        ))
    }
    if (!"gpkg_extensions" %in% tables) {
        DBI::dbExecute(conn, paste(
            "CREATE TABLE IF NOT EXISTS main.gpkg_extensions (",
            "table_name TEXT,",
            "column_name TEXT,",
            "extension_name TEXT NOT NULL,",
            "definition TEXT NOT NULL,",
            "scope TEXT NOT NULL,",
            "CONSTRAINT ge_tce UNIQUE (table_name, column_name, extension_name))"
        ))
    }
    existing <- DBI::dbGetQuery(conn, paste(
        "SELECT 1 FROM main.gpkg_extensions",
        "WHERE table_name IS NULL AND column_name IS NULL",
        "AND extension_name = 'gpkg_metadata'"
    ))
    if (nrow(existing) == 0L) {
        DBI::dbExecute(conn, paste(
            "INSERT INTO main.gpkg_extensions",
            "(table_name, column_name, extension_name, definition, scope)",
            "VALUES (NULL, NULL, 'gpkg_metadata',",
            "'http://www.geopackage.org/spec/#extension_metadata', 'read-write')"
        ))
    }
    invisible(NULL)
}

# Persist GDAL's IMAGE_STRUCTURE BAND_COUNT metadata in gpkg_metadata so
# default GeoPackage reads open 1-3 band INT1U layers with exact band count.
.geopackage_set_band_count <- function(conn, layer, bands) {
    bands <- as.integer(bands)
    tables <- DBI::dbGetQuery(conn,
        "SELECT name FROM main.sqlite_master WHERE type = 'table'")$name
    if (all(c("gpkg_metadata", "gpkg_metadata_reference") %in% tables)) {
        row <- DBI::dbGetQuery(conn, paste(
            "SELECT m.id, m.metadata",
            "FROM main.gpkg_metadata_reference r",
            "JOIN main.gpkg_metadata m ON r.md_file_id = m.id",
            "WHERE r.reference_scope = 'table'",
            "AND r.table_name = ?",
            "AND m.md_standard_uri = 'http://gdal.org'"
        ), params = list(layer))
        if (nrow(row) > 0L) {
            updated_xml <- .geopackage_inject_band_count_xml(
                row$metadata[1L], bands
            )
            DBI::dbExecute(conn,
                "UPDATE main.gpkg_metadata SET metadata = ? WHERE id = ?",
                params = list(updated_xml, row$id[1L])
            )
            return(invisible(NULL))
        }
    }
    .geopackage_ensure_metadata_tables(conn, tables)
    xml <- .geopackage_inject_band_count_xml("", bands)
    DBI::dbExecute(conn, paste(
        "INSERT INTO main.gpkg_metadata",
        "(md_scope, md_standard_uri, mime_type, metadata)",
        "VALUES ('dataset', 'http://gdal.org', 'text/xml', ?)"
    ), params = list(xml))
    md_id <- DBI::dbGetQuery(conn, "SELECT last_insert_rowid() AS id")$id[1L]
    DBI::dbExecute(conn, paste(
        "INSERT INTO main.gpkg_metadata_reference",
        "(reference_scope, table_name, md_file_id)",
        "VALUES ('table', ?, ?)"
    ), params = list(layer, md_id))
    invisible(NULL)
}
