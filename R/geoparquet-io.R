### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
### GeoParquet connection setup and lazy read
###

#' Enable DuckDB GeoParquet conversion on a connection
#'
#' Sets \code{enable_geoparquet_conversion = true} so geometry columns in
#' Parquet files are read as native \code{GEOMETRY} types.
#'
#' @param conn A DuckDB DBI connection. When \code{NULL}, uses
#'   \code{\link[DuckDBDataFrame]{acquireDuckDBConn}()}.
#'
#' @return The connection, invisibly.
#'
#' @examples
#' enableGeoParquetConversion()
#'
#' @export
#' @importFrom DBI dbExecute
#' @importFrom DuckDBDataFrame acquireDuckDBConn
enableGeoParquetConversion <- function(conn = NULL) {
    if (is.null(conn))
        conn <- acquireDuckDBConn()
    tryCatch(
        dbExecute(conn, "SET enable_geoparquet_conversion = true"),
        error = function(e) invisible(NULL)
    )
    invisible(conn)
}

#' Read a GeoParquet file as a lazy \code{DuckDBDataFrame}
#'
#' @param path Path to a GeoParquet file or directory.
#' @param geom Geometry column name to check for after reading; warns if
#'   \code{path} has no such \code{GEOMETRY}-typed column (see
#'   \code{\link{hasGeometry}}), since that usually means \code{path}
#'   isn't actually a GeoParquet file. The read itself still succeeds and
#'   returns the (non-spatial) data either way.
#' @param ... Passed to \code{\link[DuckDBDataFrame]{DuckDBDataFrame}}.
#'
#' @details
#' When \code{path} is one file, its \code{geo} metadata is checked against the
#' columns first: a geometry column that is not stored as binary, or that has a
#' GeoArrow encoding (only \code{"WKB"} is read), is an error that names the
#' column or the encoding.
#'
#' @return A \link[DuckDBDataFrame:DuckDBDataFrame-class]{DuckDBDataFrame}.
#'
#' @examples
#' spatial_path <- system.file("extdata", "spatial", package = "DuckDBSpatial")
#' ddb <- readGeoParquet(spatial_path)
#' nrow(ddb)
#' colnames(ddb)
#'
#' @export
#' @importFrom DuckDBDataFrame DuckDBDataFrame
readGeoParquet <- function(path, geom = "geometry", ...) {
    conn <- enableGeoParquetConversion(list(...)[["conn"]])
    .check_geoparquet_footer(conn, path)
    result <- DuckDBDataFrame(path, ...)
    if (!hasGeometry(result, geom)) {
        warning("no '", geom, "' GEOMETRY column found in '", path, "'; ",
                "this may not be a GeoParquet file")
    }
    result
}

#' @importFrom DBI dbGetQuery
#' @importFrom DuckDBDataFrame escapeSQLPath
.check_geoparquet_footer <- function(conn, path) {
    if (!is.character(path) || length(path) != 1L || is.na(path) ||
        !file.exists(path) || dir.exists(path))
        return(invisible(NULL))
    cols <- tryCatch(
        dbGetQuery(conn, sprintf(paste0(
            "SELECT je.key AS name, ",
            "json_extract_string(je.value, '$.encoding') AS encoding ",
            "FROM (SELECT decode(value)::JSON AS geo FROM parquet_kv_metadata('%s') ",
            "WHERE key = 'geo') kv, ",
            "json_each(json_extract(kv.geo, '$.columns')) je"),
            escapeSQLPath(path))),
        error = function(e) NULL)
    if (is.null(cols) || nrow(cols) == 0L)
        return(invisible(NULL))
    schema <- dbGetQuery(conn, sprintf(paste0(
        "SELECT name, type, converted_type FROM parquet_schema('%s') ",
        "WHERE num_children IS NULL"), escapeSQLPath(path)))
    for (i in seq_len(nrow(cols))) {
        name <- cols[["name"]][i]
        encoding <- cols[["encoding"]][i]
        if (is.na(encoding) || !identical(encoding, "WKB")) {
            stop("the GeoParquet metadata of '", path, "' gives column '", name,
                 "' the encoding '", if (is.na(encoding)) "" else encoding,
                 "', which readGeoParquet() does not read; only 'WKB' is ",
                 "supported", call. = FALSE)
        }
        j <- match(name, schema[["name"]])
        if (is.na(j))
            stop("the GeoParquet metadata of '", path, "' names a column '",
                 name, "' that the file does not have", call. = FALSE)
        if (!identical(schema[["type"]][j], "BYTE_ARRAY") ||
            identical(schema[["converted_type"]][j], "UTF8"))
            stop("the GeoParquet metadata of '", path, "' declares column '",
                 name, "' as WKB, but the column is stored as ",
                 if (identical(schema[["converted_type"]][j], "UTF8")) "strings"
                 else schema[["type"]][j], call. = FALSE)
    }
    invisible(NULL)
}
