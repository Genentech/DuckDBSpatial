# The faster routes of the spatial package must give what the plain routes give:
# wk's WKB reader, hex WKB sent to DuckDB, the GeoParquet metadata shortcuts and
# the range test of layerBboxRange().
# library(testthat); library(DuckDBSpatial); source("test-spatial-fast-paths.R")

.wkb_of <- function(wkt) {
    conn <- DuckDBDataFrame::acquireDuckDBConn()
    lapply(wkt, function(w) as.raw(DBI::dbGetQuery(
        conn, sprintf("SELECT ST_AsWKB(ST_GeomFromText('%s')) AS w", w))$w[[1L]]))
}

# what sf's own reader makes of the column
.sf_reader <- function(col, crs) {
    empty <- as.raw(c(0x01, 0x07, 0, 0, 0, 0, 0, 0, 0))
    col[vapply(col, is.null, NA)] <- list(empty)
    sf::st_as_sfc(structure(col, class = "WKB"), crs = crs)
}

test_that(".wkb_column_to_sfc is identical to sf's reader", {
    skip_if_not_installed("wk")
    wkt <- c(pt = "POINT (1 2)", ls = "LINESTRING (0 0, 1 1, 2 0)",
             pg = "POLYGON ((0 0, 10 0, 10 10, 0 10, 0 0), (2 2, 3 2, 3 3, 2 2))",
             mpg = "MULTIPOLYGON (((0 0, 1 0, 1 1, 0 0)), ((5 5, 6 5, 6 6, 5 5)))",
             mls = "MULTILINESTRING ((0 0, 1 1), (2 2, 3 3))",
             ptz = "POINT Z (1 2 3)", ptm = "POINT M (1 2 3)", ptzm = "POINT ZM (1 2 3 4)",
             pgz = "POLYGON Z ((0 0 1, 1 0 1, 1 1 1, 0 0 1))",
             precise = "POINT (0.30000000000000004 1e-17)")
    w <- .wkb_of(unname(wkt))
    names(w) <- names(wkt)
    for (crs in list(sf::st_crs(NA), sf::st_crs(4326))) {
        for (nm in names(w)) {
            expect_identical(DuckDBSpatial:::.wkb_column_to_sfc(unname(rep(w[nm], 3L)), crs),
                             .sf_reader(unname(rep(w[nm], 3L)), crs), info = nm)
        }
        col <- unname(w[c("pt", "ls", "pg", "mpg", "mls")])
        expect_identical(DuckDBSpatial:::.wkb_column_to_sfc(col, crs), .sf_reader(col, crs))
    }
})

test_that(".wkb_column_to_sfc keeps sf's result where wk would differ", {
    skip_if_not_installed("wk")
    w <- .wkb_of(c("POINT (1 2)", "POINT EMPTY", "POLYGON ((0 0, 1 0, 1 1, 0 0))",
                   "GEOMETRYCOLLECTION (POINT EMPTY, POINT (1 2))",
                   "MULTIPOINT (EMPTY, (1 2))", "LINESTRING EMPTY",
                   "GEOMETRYCOLLECTION (POINT (1 2), LINESTRING (0 0, 1 1))"))
    crs <- sf::st_crs(NA)
    # empty and non-empty geometries in one column, a collection, a missing row
    for (idx in list(1:2, c(1, 3, 2), 4, 5, c(1, 4), 6, 7, c(1, 3, 7), integer())) {
        col <- w[idx]
        expect_identical(DuckDBSpatial:::.wkb_column_to_sfc(col, crs), .sf_reader(col, crs),
                         info = paste(idx, collapse = ","))
    }
    col <- c(w[1], list(NULL), w[3])
    expect_identical(DuckDBSpatial:::.wkb_column_to_sfc(col, crs), .sf_reader(col, crs))
    # an empty point inside a collection stays NaN, as in sf
    gc <- DuckDBSpatial:::.wkb_column_to_sfc(w[4], crs)
    expect_true(all(is.nan(unclass(gc[[1L]][[1L]]))))
    # a coordinate that is not finite keeps sf's bounding box
    inf <- lapply(DBI::dbGetQuery(DuckDBDataFrame::acquireDuckDBConn(),
        "SELECT ST_AsWKB(ST_Point('Infinity'::DOUBLE, 1)) w")$w, as.raw)
    expect_identical(DuckDBSpatial:::.wkb_column_to_sfc(inf, crs), .sf_reader(inf, crs))
})

test_that("an sf object sent to DuckDB arrives exactly, also when it has Z, M, empties", {
    skip_if_not_installed("sf")
    conn <- DuckDBDataFrame::acquireDuckDBConn()
    wkbOf <- function(x) {
        tab <- DuckDBSpatial:::.as_duckdb_table(x, conn)
        q <- dbplyr::sql_render(DuckDBDataFrame::tblconn(tab, select = TRUE))
        gc <- DuckDBSpatial:::.geom_colname(tab)
        DBI::dbGetQuery(conn, sprintf('SELECT ST_AsWKB("%s") AS w FROM (%s) ORDER BY "id"', gc, q))$w
    }
    pts <- sf::st_sf(id = 1:6, geometry = sf::st_sfc(
        sf::st_point(c(0.1 + 0.2, 1 / 3)), sf::st_point(c(1e-17, -1e-17)),
        sf::st_point(c(1e300, -1e300)), sf::st_point(c(1234567.123456789, -98765.4321098765)),
        sf::st_point(c(-0, 0)), sf::st_point(c(Inf, -Inf))))
    got <- wkbOf(pts)
    expect_identical(lapply(got, as.raw),
                     as.list(unclass(sf::st_as_binary(sf::st_geometry(pts)))))
    wkt <- c("POINT EMPTY", "POLYGON EMPTY", "GEOMETRYCOLLECTION EMPTY", "POINT Z (1 2 3)",
             "LINESTRING M (0 0 1, 1 1 2)", "POLYGON ZM ((0 0 1 2, 1 0 1 2, 1 1 1 2, 0 0 1 2))",
             "MULTIPOINT Z (1 2 3, 4 5 6)")
    for (w in wkt) {
        x <- sf::st_sf(id = 1L, geometry = sf::st_as_sfc(w))
        expect_identical(lapply(wkbOf(x), as.raw),
                         as.list(unclass(sf::st_as_binary(sf::st_geometry(x)))), info = w)
    }
    # an sfc that mixes XY and XYZ cannot go as WKB (sf writes it with one dimension)
    mixed <- sf::st_sf(id = 1:2, geometry = sf::st_sfc(sf::st_point(c(1, 2)), sf::st_point(c(1, 2, 3))))
    got <- DuckDBSpatial:::.as_duckdb_table(mixed, conn)
    expect_identical(nrow(got), 2L)
    expect_identical(unname(as.vector(sf::st_as_text(got[["geometry"]]))),
                     c("POINT (1 2)", "POINT Z (1 2 3)"))
})

test_that("the GeoParquet geometry types of an sfc are the ones of each geometry", {
    skip_if_not_installed("sf")
    types <- function(x)
        DuckDBSpatial:::.geometryTypeToGeoParquet(as.character(sf::st_geometry_type(x)),
                                                  DuckDBSpatial:::.sfcHasZ(x))
    poly <- function(z = NULL) {
        m <- rbind(c(0, 0), c(1, 0), c(1, 1), c(0, 0))
        sf::st_polygon(list(if (is.null(z)) m else cbind(m, z)))
    }
    p <- function(...) sf::st_point(c(...))
    sfcs <- list(
        points = sf::st_sfc(p(1, 2), p(3, 4)), points_z = sf::st_sfc(p(1, 2, 3), p(3, 4, 5)),
        points_mixed_dim = sf::st_sfc(p(1, 2), p(3, 4, 5)),
        points_m = sf::st_sfc(sf::st_point(c(1, 2, 3), dim = "XYM")),
        polys = sf::st_sfc(poly(), poly()), polys_z = sf::st_sfc(poly(1), poly(2)),
        multipolys = sf::st_sfc(sf::st_multipolygon(list(unclass(poly())))),
        collections = sf::st_sfc(sf::st_geometrycollection(list(p(1, 2)))),
        mixed = sf::st_sfc(p(1, 2), poly()), mixed_z = sf::st_sfc(p(1, 2, 3), poly()),
        with_empty = sf::st_sfc(p(1, 2), sf::st_point()),
        one = sf::st_sfc(p(1, 2)), zero = sf::st_sfc(crs = sf::st_crs(4326)),
        zero_points = sf::st_sfc(p(1, 2))[0])
    for (nm in names(sfcs))
        expect_identical(DuckDBSpatial:::.sfcGeoParquetTypes(sfcs[[nm]]), types(sfcs[[nm]]),
                         info = nm)
    skip_if_not_installed("jsonlite")
    meta <- jsonlite::fromJSON(DuckDBSpatial:::.buildGeoParquetMetadata("geometry", sfcs$points_z),
                               simplifyVector = FALSE)
    expect_identical(unlist(meta$columns$geometry$geometry_types), "Point Z")
})

test_that("layerBboxRange keeps the box of the data with NaN, NA and infinite values", {
    set.seed(5L)
    n <- 3000L
    d <- data.frame(id = seq_len(n), x = runif(n, 2, 5), y = runif(n, 1, 4), z = runif(n, 0, 3))
    for (nm in c("x", "y", "z")) {
        v <- d[[nm]]
        v[sample(n, 30L)] <- NaN
        v[sample(n, 30L)] <- NA
        v[sample(n, 6L)] <- rep(c(Inf, -Inf), 3L)
        d[[nm]] <- v
    }
    p <- tempfile(fileext = ".parquet")
    on.exit(unlink(p), add = TRUE)
    arrow::write_parquet(d, p, chunk_size = 500L)
    for (layer in c("keyed", "rownum")) {
        x <- if (layer == "keyed")
            DuckDBDataFrame::DuckDBDataFrame(p, datacols = c("x", "y", "z"), keycol = "id")
        else
            DuckDBDataFrame::DuckDBDataFrame(p, datacols = c("id", "x", "y", "z"))
        ids <- function(r) {
            df <- as.data.frame(r)
            sort(if (layer == "keyed") as.integer(rownames(df)) else df$id)
        }
        for (b in list(c(0, 10, 0, 10), c(2.5, 4, 1.5, 3), c(-Inf, Inf, -Inf, Inf),
                       c(4, 6, 0, 10), c(10, 20, 10, 20))) {
            keep <- with(d, x >= b[1] & x <= b[2] & y >= b[3] & y <= b[4])
            expect_identical(ids(layerBboxRange(x, b[1], b[2], b[3], b[4])), d$id[which(keep)],
                             info = paste(layer, paste(b, collapse = ",")))
            keep3 <- keep & with(d, z >= 0.5 & z <= 2.5)
            expect_identical(ids(layerBboxRange(x, b[1], b[2], b[3], b[4], zmin = 0.5, zmax = 2.5)),
                             d$id[which(keep3)], info = paste(layer, "z", paste(b, collapse = ",")))
        }
    }
    # on a keyed layer the range reaches the Parquet scan, which skips the row groups
    # outside the box (a layer numbered by row cannot, as documented)
    ds <- d[order(d$x), ]
    ps <- tempfile(fileext = ".parquet")
    on.exit(unlink(ps), add = TRUE)
    arrow::write_parquet(ds, ps, chunk_size = 500L)
    q <- layerBboxRange(DuckDBDataFrame::DuckDBDataFrame(ps, datacols = c("x", "y"), keycol = "id"),
                        2, 2.5, -Inf, Inf)
    sql <- dbplyr::sql_render(DuckDBDataFrame::tblconn(q, select = TRUE))
    plan <- DBI::dbGetQuery(DuckDBDataFrame::acquireDuckDBConn(),
                            paste("EXPLAIN ANALYZE", sql))[[2L]][1L]
    scanned <- regmatches(plan, regexec("Row Groups Scanned: (\\d+) / (\\d+)", plan))[[1L]]
    skip_if(length(scanned) != 3L, "this DuckDB does not report the row groups scanned")
    expect_lt(as.integer(scanned[2L]), as.integer(scanned[3L]))
})
