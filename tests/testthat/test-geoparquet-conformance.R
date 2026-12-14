# GeoParquet footers and reads: what the files say must match what they hold, and
# the files that scibis writes must read the way scibis means them.

.kv_values <- function(path, key = "geo") {
    conn <- DuckDBDataFrame::acquireDuckDBConn()
    res <- DBI::dbGetQuery(conn, sprintf(
        "SELECT value FROM parquet_kv_metadata('%s') WHERE key = '%s'", path, key))
    vapply(res[["value"]], rawToChar, "")
}

.geo_json <- function(path) {
    footer <- .kv_values(path)
    expect_length(footer, 1L)        # exactly one 'geo' key
    jsonlite::fromJSON(footer, simplifyVector = FALSE)
}

.points_sf <- function(crs = 4326) {
    sf::st_sf(id = 1:3, geometry = sf::st_sfc(sf::st_point(c(1, 2)), sf::st_point(c(3, 4)),
                                              sf::st_point(c(5, 6)), crs = crs))
}

test_that("an unknown CRS leaves one 'geo' key in the file, the one that says so", {
    skip_if_not_installed("jsonlite")
    from <- tempfile(fileext = ".geojson")
    to <- tempfile(fileext = ".parquet")
    on.exit(unlink(c(from, to)), add = TRUE)
    suppressWarnings(sf::st_write(.points_sf(3857), from, quiet = TRUE))
    convertToGeoParquet(from, to, crs = NA)
    spec <- .geo_json(to)$columns$geometry
    expect_true("crs" %in% names(spec))
    expect_null(spec$crs)
    expect_identical(unlist(spec$geometry_types), "Point")
    expect_equal(unlist(spec$bbox), c(1, 2, 5, 6))
    expect_true(is.na(sf::st_crs(readGeoParquet(to))))
})

test_that("an unknown CRS with 3-D geometries writes no bbox of the wrong length", {
    skip_if_not_installed("jsonlite")
    from <- tempfile(fileext = ".geojson")
    to <- tempfile(fileext = ".parquet")
    on.exit(unlink(c(from, to)), add = TRUE)
    z <- sf::st_sf(id = 1:2, geometry = sf::st_sfc(sf::st_point(c(1, 2, 3)),
                                                   sf::st_point(c(4, 5, 6))))
    suppressWarnings(sf::st_write(z, from, quiet = TRUE))
    convertToGeoParquet(from, to, crs = NA)
    expect_null(.geo_json(to)$columns$geometry$bbox)
})

test_that("st_crs of an empty selection is the CRS of the table", {
    path <- tempfile(fileext = ".parquet")
    on.exit(unlink(path), add = TRUE)
    writeGeoParquet(.points_sf(3857), path)
    ddb <- readGeoParquet(path)
    none <- ddb[ddb$id > 100L, ]
    expect_identical(nrow(none), 0L)
    expect_identical(sf::st_crs(none)$epsg, 3857L)
})

test_that("an empty table is written with the CRS it has and no types or extent", {
    skip_if_not_installed("jsonlite")
    path <- tempfile(fileext = ".parquet")
    out <- tempfile(fileext = ".parquet")
    on.exit(unlink(c(path, out)), add = TRUE)
    writeGeoParquet(.points_sf(3857), path)
    ddb <- readGeoParquet(path)
    writeGeoParquet(ddb[ddb$id > 100L, ], out)
    spec <- .geo_json(out)$columns$geometry
    expect_identical(spec$crs$id$code, 3857L)
    expect_identical(spec$geometry_types, list())      # the spec's "not known"
    expect_null(spec$bbox)
    expect_identical(nrow(readGeoParquet(out)), 0L)
})

test_that("3-D geometries get a six-value bbox, also when appended", {
    skip_if_not_installed("jsonlite")
    skip_if_not_installed("blob")
    z <- function(v) sf::st_sf(id = seq_len(nrow(v)), geometry = sf::st_sfc(
        lapply(seq_len(nrow(v)), function(i) sf::st_point(v[i, ])), crs = 4326))
    path <- tempfile(fileext = ".parquet")
    on.exit(unlink(path), add = TRUE)
    writeGeoParquet(z(rbind(c(1, 2, 3), c(4, 5, 9))), path)
    spec <- .geo_json(path)$columns$geometry
    expect_identical(unlist(spec$geometry_types), "Point Z")
    expect_equal(unlist(spec$bbox), c(1, 2, 3, 4, 5, 9))
    writeGeoParquet(z(rbind(c(-1, 0, -7))), path, append = TRUE)
    expect_equal(unlist(.geo_json(path)$columns$geometry$bbox), c(-1, 0, -7, 4, 5, 9))
})

test_that("a NULL geometry of a lazy table stays NULL in the file", {
    skip_if_not_installed("jsonlite")
    conn <- DuckDBDataFrame::acquireDuckDBConn()
    path <- tempfile(fileext = ".parquet")
    holey <- tempfile(fileext = ".parquet")
    out <- tempfile(fileext = ".parquet")
    on.exit(unlink(c(path, holey, out)), add = TRUE)
    writeGeoParquet(.points_sf(), path)
    DBI::dbExecute(conn, sprintf(paste(
        "COPY (SELECT id, CASE WHEN id = 2 THEN NULL ELSE geometry END AS geometry",
        "FROM read_parquet('%s')) TO '%s' (FORMAT PARQUET)"), path, holey))
    writeGeoParquet(DuckDBDataFrame::DuckDBDataFrame(holey), out)
    res <- DBI::dbGetQuery(conn, sprintf(
        "SELECT id, geometry IS NULL AS missing FROM read_parquet('%s') ORDER BY id", out))
    expect_identical(res$missing, c(FALSE, TRUE, FALSE))
    spec <- .geo_json(out)$columns$geometry
    expect_identical(unlist(spec$geometry_types), "Point")     # no GeometryCollection
    expect_equal(unlist(spec$bbox), c(1, 2, 5, 6))
})

test_that("readGeoParquet refuses a footer that does not match the columns, and the connection lives", {
    conn <- DuckDBDataFrame::acquireDuckDBConn()
    footer <- function(encoding) sprintf(paste0(
        "{\"version\":\"1.0.0\",\"primary_column\":\"geometry\",\"columns\":",
        "{\"geometry\":{\"encoding\":\"%s\",\"geometry_types\":[]}}}"), encoding)
    write <- function(select, encoding) {
        path <- tempfile(fileext = ".parquet")
        DBI::dbExecute(conn, sprintf("COPY (%s) TO '%s' (FORMAT PARQUET, KV_METADATA {geo: '%s'})",
                                     select, path, footer(encoding)))
        path
    }
    strings <- write("SELECT 'abc' AS geometry", "WKB")
    arrowpt <- write("SELECT {'x': 1.0, 'y': 2.0} AS geometry", "point")
    on.exit(unlink(c(strings, arrowpt)), add = TRUE)
    expect_error(readGeoParquet(strings), "column 'geometry' as WKB.*strings")
    expect_error(readGeoParquet(arrowpt), "encoding 'point'")
    expect_identical(DBI::dbGetQuery(conn, "SELECT 1 AS one")$one, 1L)

    ok <- tempfile(fileext = ".parquet")
    on.exit(unlink(ok), add = TRUE)
    writeGeoParquet(.points_sf(), ok)
    expect_identical(nrow(readGeoParquet(ok)), 3L)
})

test_that("files that scibis writes read with the CRS, types and values it recorded", {
    skip_if_not_installed("jsonlite")
    dir <- test_path("scibis", "geo")
    skip_if_not(dir.exists(dir))
    read <- function(name) readGeoParquet(file.path(dir, paste0(name, ".parquet")))

    p <- read("points_4326")
    expect_identical(sf::st_crs(p)$epsg, 4326L)
    expect_equal(sf::st_coordinates(sf::st_as_sf(p)), cbind(X = c(1, 3, -5), Y = c(2, 4, 6)),
                 ignore_attr = TRUE)
    expect_identical(sf::st_crs(read("points_32633"))$epsg, 32633L)
    expect_true(is.na(sf::st_crs(read("polygons_nocrs"))))

    z <- sf::st_as_sf(read("points_z"))
    expect_true(all(vapply(sf::st_geometry(z), inherits, NA, "XYZ")))
    expect_equal(sf::st_coordinates(z)[, "Z"], c(3, 9), ignore_attr = TRUE)

    e <- read("points_empty")
    expect_identical(nrow(e), 0L)
    expect_identical(sf::st_crs(e)$epsg, 3857L)

    # and what scibis wrote can be written again, with its CRS
    out <- tempfile(fileext = ".parquet")
    on.exit(unlink(out), add = TRUE)
    writeGeoParquet(read("points_32633"), out)
    expect_identical(sf::st_crs(readGeoParquet(out))$epsg, 32633L)
})

test_that("the Morton order agrees with the one scibis computes", {
    golden <- test_path("scibis", "morton-golden.csv")
    skip_if_not(file.exists(golden))
    g <- utils::read.csv(golden)
    scrambled <- g[sample(nrow(g)), ]
    expect_identical(spatialSortPoints(scrambled)$id, g$id[order(g$rank2d)])
    expect_identical(spatialSortPoints(scrambled, z_col = "z")$id, g$id[order(g$rank3d)])
})

test_that("a transform that records (y, x) axes is refused where (x, y) is assumed", {
    dict <- function(input, output) list(type = "scale", scale = c(2, 3),
                                         input = list(name = "in", axes = lapply(input, function(n) list(name = n))),
                                         output = list(name = "out", axes = output))
    xy <- asCoordinateTransform(dict(c("x", "y"), c("x", "y")))
    expect_identical(xy$input_axes, c("x", "y"))
    expect_identical(asCoordinateTransform(list(type = "identity"))$input_axes, NULL)

    layer <- DuckDBDataFrame::DuckDBDataFrame({
        p <- tempfile(fileext = ".parquet")
        writeSpatialPointsParquet(data.frame(x = c(1, 2), y = c(10, 20)), p)
        p
    })
    expect_identical(as.data.frame(transformLayer(layer, xy))$x, c(2, 4))
    yx <- asCoordinateTransform(dict(c("y", "x"), c("y", "x")))
    expect_error(transformLayer(layer, yx), "\\(y, x\\).*ctBetween")
    expect_error(st_affine(layer[["x"]], yx), "\\(y, x\\)")
})
