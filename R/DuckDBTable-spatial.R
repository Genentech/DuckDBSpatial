#' Spatial operations on DuckDBTable objects
#'
#' @description
#' Spatial operations on DuckDBTable objects.
#'
#' @section Geometry Coercion:
#' In the code snippets below, \code{x} is a DuckDBTable object. These stay
#' lazy (they build SQL and return another \code{DuckDBTable}); see
#' \emph{Materialization} below for the in-memory counterparts.
#' \describe{
#'   \item{\code{st_as_binary(x, hex = FALSE)}:}{
#'     Converts to WKB (\code{ST_AsWKB}) or hex-encoded WKB
#'     (\code{ST_AsHEXWKB}).
#'   }
#'   \item{\code{st_as_text(x, geojson = FALSE)}:}{
#'     Converts to WKT (\code{ST_AsText}) or GeoJSON
#'     (\code{ST_AsGeoJSON}).
#'   }
#' }
#'
#' @section Introspection:
#' \describe{
#'   \item{\code{hasGeometry(x, geom = "geometry")}:}{
#'     Logical: does \code{x} have a column named \code{geom} that is
#'     actually \code{GEOMETRY}-typed?
#'   }
#'   \item{\code{st_geometry(obj)}:}{
#'     Narrows \code{obj} to a one-column \code{DuckDBTable} holding only its
#'     GEOMETRY-typed column, detected by type rather than by name. Errors
#'     if \code{obj} does not have exactly one such column. Every function in
#'     \emph{Geometry Accessors}/\emph{Measurement}/\emph{Unary Geometry
#'     Operations} below (and every binary predicate/operation that takes a
#'     \code{y}) narrows to this one column via \code{st_geometry()} first,
#'     rather than applying its SQL function to every column of \code{obj}.
#'   }
#' }
#'
#' @section Materialization:
#' Unlike \emph{Coercion} above, which stays lazy (it builds SQL and returns
#' another \code{DuckDBTable}), these bring \code{x} into memory as native
#' \pkg{sf} objects -- matching how \code{st_as_sfc()}/\code{st_as_sf()}
#' always behave in plain \pkg{sf} itself (there is no lazy variant there).
#' A SQL-side, still-lazy parse of a WKT/WKB/GeoJSON column into native
#' \code{GEOMETRY} (for chaining further lazy spatial ops at out-of-core
#' scale, without ever collecting) is still available, just not under a
#' hijacked \pkg{sf} generic name: \code{sql_call(x, "ST_GeomFromText")} (or
#' \code{"ST_GeomFromWKB"}/\code{"ST_GeomFromGeoJSON"}).
#' \describe{
#'   \item{\code{st_crs(x, geom = "geometry")}:}{
#'     The CRS of column \code{geom}, via \code{ST_CRS}.
#'   }
#'   \item{\code{st_bbox(obj, geom = NULL)}:}{
#'     The \code{bbox} of a geometry column, as for a \code{DuckDBColumn}.
#'     \code{geom} names the column; by default it is the table's only
#'     \code{GEOMETRY} column.
#'   }
#'   \item{\code{st_coordinates(x, geom = NULL)}:}{
#'     A \code{DuckDBDataFrame} with the X, Y (and Z, M when present)
#'     coordinate columns of a geometry column, as for a
#'     \code{DuckDBColumn}. \code{geom} is as for \code{st_bbox()}. Only
#'     point geometries have coordinates here: for lines and polygons DuckDB
#'     stops with an error, where \code{sf} returns every vertex.
#'   }
#'   \item{\code{st_as_sfc(x, ..., crs = NA_integer_, GeoJSON = FALSE, WKB = FALSE, geom = "geometry")}:}{
#'     Collects column \code{geom} into an in-memory \code{\link[sf]{sfc}},
#'     tagged with its \code{st_crs()} unless overridden by an explicit,
#'     non-\code{NA} \code{crs}. If \code{geom} is already
#'     \code{GEOMETRY}-typed, it's parsed from its raw WKB directly;
#'     otherwise it's collected as-is (WKT text, GeoJSON text, or a list of
#'     raw WKB, per \code{WKB}/\code{GeoJSON}) and handed to plain
#'     \code{\link[sf]{st_as_sfc}}'s own parsers. Either way, a missing/
#'     \code{NULL} cell becomes an empty geometry rather than erroring, and
#'     \code{...} reaches \code{st_as_sfc()}'s own parsers.
#'   }
#'   \item{\code{st_as_sf(x, ..., geom = "geometry")}:}{
#'     Collects \code{x} into an in-memory \code{\link[sf]{sf}} object,
#'     with \code{geom} as its active geometry column. Every
#'     \code{GEOMETRY}-typed column (not just \code{geom}) is parsed via
#'     \code{\link[sf]{st_as_sfc}} from its raw WKB and tagged with its own
#'     \code{st_crs(x, geom = <column>)}, so a second geometry column (e.g.
#'     a buffer alongside a point) doesn't survive as inert raw bytes.
#'     \code{...} is passed on to \code{\link[sf]{st_as_sf}}. Unlike
#'     \code{st_collect(x)} below, which combines every row's geometry into
#'     one, this keeps one feature per row.
#'   }
#' }
#'
#' @section Geometry Accessors:
#' Scalar properties of each geometry.
#' \describe{
#'   \item{\code{st_dimension(x)}:}{
#'     Topological dimension: 0 (point), 1 (line), or 2 (polygon).
#'   }
#'   \item{\code{st_end_point(x)}:}{
#'     End point of a linestring.
#'   }
#'   \item{\code{st_geometry_type(x)}:}{
#'     Geometry type name as character (e.g. \code{"POINT"},
#'     \code{"POLYGON"}).
#'   }
#'   \item{\code{st_is_closed(x)}:}{
#'     Logical: is the linestring closed (first point = last point)?
#'   }
#'   \item{\code{st_is_empty(x)}:}{
#'     Logical: is the geometry empty?
#'   }
#'   \item{\code{st_is_ring(x)}:}{
#'     Logical: is the linestring both closed and simple?
#'   }
#'   \item{\code{st_is_simple(x)}:}{
#'     Logical: is the geometry simple (e.g. not self-intersecting)?
#'   }
#'   \item{\code{st_is_valid(x)}:}{
#'     Logical: is the geometry valid?
#'   }
#'   \item{\code{st_num_geometries(x)}:}{
#'     Number of geometries in a geometry collection.
#'   }
#'   \item{\code{st_num_interior_rings(x)}:}{
#'     Number of interior rings in a polygon.
#'   }
#'   \item{\code{st_num_points(x)}:}{
#'     Number of points within a geometry.
#'   }
#'   \item{\code{st_start_point(x)}:}{
#'     Start point of a linestring.
#'   }
#' }
#'
#' @section Measurement:
#' \describe{
#'   \item{\code{st_area(x)}:}{
#'     Area of each geometry.
#'   }
#'   \item{\code{st_distance(x, y)}:}{
#'     Euclidean distance from each geometry in \code{x} to \code{y}.
#'     Argument \code{y} accepts WKT character, \code{sfg}, \code{sfc}
#'     (length 1), or \code{call}.
#'   }
#'   \item{\code{st_length(x)}:}{
#'     Length of linestring or multilinestring; zero for points and polygons.
#'   }
#'   \item{\code{st_perimeter(x)}:}{
#'     Perimeter of polygon or multipolygon; zero for points and lines.
#'   }
#' }
#'
#' @section Unary Geometry Operations:
#' Each returns a DuckDBTable with a transformed geometry per row.
#' \describe{
#'   \item{\code{st_boundary(x)}:}{
#'     Geometry boundary.
#'   }
#'   \item{\code{st_buffer(x, dist, nQuadSegs = 30, endCapStyle = "ROUND",
#'     joinStyle = "ROUND", mitreLimit = 1, singleSide = FALSE)}:}{
#'     Buffer by \code{dist} units, as \code{sf::st_buffer()} does.
#'     \code{nQuadSegs} is the number of segments that approximate a quarter
#'     circle, \code{endCapStyle} is \code{"ROUND"}, \code{"FLAT"} or
#'     \code{"SQUARE"}, \code{joinStyle} is \code{"ROUND"}, \code{"MITRE"} or
#'     \code{"BEVEL"}, and \code{mitreLimit} applies to a mitre join. The
#'     styles are case-insensitive. DuckDB cannot buffer on one side only, so
#'     \code{singleSide = TRUE} is an error. \code{dist} is a single number.
#'   }
#'   \item{\code{st_build_area(x)}:}{
#'     Build area of a geometry.
#'   }
#'   \item{\code{st_centroid(x)}:}{
#'     Centroid point.
#'   }
#'   \item{\code{st_collection_extract(x, type = c("POLYGON", "POINT", "LINESTRING"))}:}{
#'     Extract geometries of given type from collections.
#'   }
#'   \item{\code{st_concave_hull(x, ratio, allow_holes = FALSE)}:}{
#'     Concave hull; \code{ratio} in [0,1] (1 = convex).
#'   }
#'   \item{\code{st_convex_hull(x)}:}{
#'     Convex hull polygon.
#'   }
#'   \item{\code{st_envelope(x)}:}{
#'     Axis-aligned bounding-box polygon.
#'   }
#'   \item{\code{st_exterior_ring(x)}:}{
#'     Exterior ring of a polygon.
#'   }
#'   \item{\code{st_flip_coordinates(x)}:}{
#'     Flip the coordinates of a geometry.
#'   }
#'   \item{\code{st_inscribed_circle(x, dTolerance, ..., nQuadSegs = 30)}:}{
#'     Maximum inscribed circle of polygon; \code{dTolerance} required.
#'   }
#'   \item{\code{st_line_interpolate(line, dist, normalized = FALSE)}:}{
#'     Point at distance \code{dist} along \code{line}; when
#'     \code{normalized = FALSE}, \code{dist} is in line units; when
#'     \code{TRUE}, \code{dist} is fraction in [0,1].
#'   }
#'   \item{\code{st_line_merge(x, directed = FALSE)}:}{
#'     Merge connected line segments.
#'   }
#'   \item{\code{st_line_project(line, point, normalized = FALSE)}:}{
#'     Distance or fraction along \code{line} to nearest point to
#'     \code{point}; \code{normalized} controls units vs fraction.
#'   }
#'   \item{\code{st_line_substring(line, start, end)}:}{
#'     Substring of \code{line} between \code{start} and \code{end} fractions.
#'   }
#'   \item{\code{st_make_valid(x)}:}{
#'     Repair invalid geometry.
#'   }
#'   \item{\code{st_minimum_rotated_rectangle(x)}:}{
#'     Minimum-area rotated bounding rectangle.
#'   }
#'   \item{\code{st_node(x)}:}{
#'     Add nodes at intersection points (noding) for line geometry.
#'   }
#'   \item{\code{st_normalize(x)}:}{
#'     Normalise vertex order.
#'   }
#'   \item{\code{st_point_on_surface(x)}:}{
#'     A point guaranteed to lie on the surface.
#'   }
#'   \item{\code{st_reduce_precision(x, precision)}:}{
#'     Reduce precision of a geometry.
#'   }
#'   \item{\code{st_remove_repeated_points(x)}:}{
#'     Remove repeated points from a geometry.
#'   }
#'   \item{\code{st_reverse(x)}:}{
#'     Reverse vertex order.
#'   }
#'   \item{\code{st_simplify(x, preserveTopology = FALSE, dTolerance = 0.0)}:}{
#'     Simplify geometry.  Uses \code{ST_SimplifyPreserveTopology} when
#'     \code{preserveTopology = TRUE}.
#'   }
#'   \item{\code{st_voronoi(x)}:}{
#'     Voronoi diagram of points (DuckDB: no envelope/tolerance).
#'   }
#' }
#'
#' @section Binary Spatial Predicates:
#' Each takes a second geometry argument \code{y} and returns a BOOLEAN
#' DuckDBTable.  Argument \code{y} accepts a WKT character string, an
#' \code{sfc}/\code{sfg} object from \pkg{sf}, or a \code{call} (raw SQL
#' expression).  Results are usable for row filtering via
#' \code{extractROWS} or \code{subset}.
#' \describe{
#'   \item{\code{st_contains(x, y)}:}{
#'     Does \code{x} contain \code{y}?
#'   }
#'   \item{\code{st_contains_properly(x, y)}:}{
#'     Does \code{x} properly contain \code{y} (boundary excluded)?
#'   }
#'   \item{\code{st_covered_by(x, y)}:}{
#'     Is \code{x} covered by \code{y}?
#'   }
#'   \item{\code{st_covers(x, y)}:}{
#'     Does \code{x} cover \code{y}?
#'   }
#'   \item{\code{st_crosses(x, y)}:}{
#'     Does \code{x} cross \code{y}?
#'   }
#'   \item{\code{st_disjoint(x, y)}:}{
#'     Are \code{x} and \code{y} disjoint?
#'   }
#'   \item{\code{st_equals(x, y)}:}{
#'     Are \code{x} and \code{y} geometrically equal?
#'   }
#'   \item{\code{st_intersects(x, y)}:}{
#'     Do \code{x} and \code{y} intersect?
#'   }
#'   \item{\code{st_is_within_distance(x, y, dist)}:}{
#'     Is \code{x} within \code{dist} of \code{y}?
#'   }
#'   \item{\code{st_overlaps(x, y)}:}{
#'     Does \code{x} overlap \code{y}?
#'   }
#'   \item{\code{st_touches(x, y)}:}{
#'     Does \code{x} touch \code{y}?
#'   }
#'   \item{\code{st_within(x, y)}:}{
#'     Is \code{x} within \code{y}?
#'   }
#'   \item{\code{st_within_properly(x, y)}:}{
#'     Is \code{x} properly within \code{y} (boundary excluded)?
#'   }
#' }
#'
#' @section Binary Set Operations:
#' Each takes a second geometry argument \code{y} (same accepted types as
#' predicates) and returns a GEOMETRY DuckDBTable.
#' \describe{
#'   \item{\code{st_difference(x, y)}:}{
#'     Portion of \code{x} that does not intersect \code{y}.
#'   }
#'   \item{\code{st_intersection(x, y)}:}{
#'     Portion of \code{x} that intersects \code{y}.
#'   }
#'   \item{\code{st_nearest_points(x, y)}:}{
#'     Shortest line between \code{x} and \code{y} (DuckDB \code{ST_ShortestLine}).
#'   }
#'   \item{\code{st_union(x)} (no \code{y}):}{
#'     Returns an \code{sfc} of length one with the union of all the geometries
#'     of \code{x}, in the CRS of \code{x}, as \code{sf::st_union()} does for an
#'     \code{sf} data frame.
#'   }
#'   \item{\code{st_union(x, y)}:}{
#'     Union of \code{x} and \code{y}.  Binary form only at the
#'     DuckDBTable level; aggregate union is available on DuckDBColumn.
#'   }
#' }
#'
#' @section Aggregate Operations:
#' \describe{
#'   \item{\code{st_collect(x)}:}{
#'     Combine all geometries into a single collection.
#'   }
#'   \item{\code{st_union_agg(x, by = NULL)}:}{
#'     Aggregate union over a geometry column via \code{ST_Union_Agg}.
#'   }
#'   \item{\code{st_collect_agg(x, by = NULL)}:}{
#'     Aggregate collect over a geometry column via \code{ST_Collect}.
#'   }
#'   \item{\code{st_envelope_agg(x, by = NULL)}:}{
#'     Aggregate envelope over a geometry column via \code{ST_Envelope_Agg}.
#'   }
#' }
#'
#' @section Table Filter, Join, and Sparse Intersects:
#' \describe{
#'   \item{\code{st_filter(x, y, .predicate = st_intersects)}:}{
#'     Return rows of \code{x} that spatially match \code{y}.
#'   }
#'   \item{\code{st_join(x, y, join = st_intersects)}:}{
#'     Spatial inner join of two tables on \code{geometry}; \code{x} is a
#'     lazy table, \code{y} may be lazy or an in-memory \code{sf}/
#'     \code{data.frame}.
#'   }
#'   \item{\code{st_intersects_table(x, y, sparse = TRUE)}:}{
#'     Return a sparse index table of rows of \code{x} intersecting a
#'     single reference geometry \code{y}.
#'   }
#'   \item{\code{st_join_table(x, y, join = st_intersects, sparse = TRUE)}:}{
#'     Return a sparse (id_x, id_y) index table of row pairs between
#'     \code{x} and \code{y} (either lazy or an in-memory \code{sf}/
#'     \code{data.frame}) matching a spatial predicate.
#'   }
#' }
#' \code{st_join()}/\code{st_join_table()}'s \code{"geometry"} column, on
#' either \code{x} or \code{y}, does not need to already be DuckDB-native
#' \code{GEOMETRY}: a plain WKT-text column (e.g. from a CSV, or any
#' non-GeoParquet source) is detected automatically and cast as needed: an
#' in-memory \code{sf}/\code{data.frame} is cast on upload (same as always),
#' and a \code{DuckDBTable}/\code{DuckDBDataFrame} whose \code{"geometry"}
#' column is still text is detected via a cheap schema probe and cast in the
#' join SQL itself, so either input shape works without an explicit
#' \code{ST_GeomFromText()} cast from the caller.
#'
#' @section SQL Geometry Helpers:
#' Low-level helpers that return \code{dplyr::sql} expressions for use in
#' lazy queries.
#' \describe{
#'   \item{\code{st_make_envelope_sql(xmin, ymin, xmax, ymax)}:}{
#'     Bounding-box envelope expression via \code{ST_MakeEnvelope}.
#'   }
#'   \item{\code{st_point_sql(x_col, y_col)}:}{
#'     Point expression from column names via \code{ST_Point}.
#'   }
#'   \item{\code{st_geomfromtext_sql(wkt)}:}{
#'     Geometry expression from WKT via \code{ST_GeomFromText}.
#'   }
#' }
#'
#' @author Patrick Aboyoun
#'
#' @seealso
#' \itemize{
#'   \item \code{\link[DuckDBDataFrame]{DuckDBTable-class}} for the main class
#'   \item \code{\link[S4Vectors]{RectangularData}} for the base class
#' }
#'
#' @aliases st_as_sfc.DuckDBTable
#'
#' @aliases hasGeometry
#'
#' @aliases st_crs.DuckDBTable
#' @aliases st_bbox.DuckDBTable
#' @aliases st_coordinates.DuckDBTable
#' @aliases st_as_sf.DuckDBTable
#'
#' @aliases st_as_binary.DuckDBTable
#' @aliases st_as_text.DuckDBTable
#'
#' @aliases st_dimension
#' @aliases st_dimension.default
#' @aliases st_dimension.DuckDBTable
#' @aliases st_end_point
#' @aliases st_end_point.default
#' @aliases st_end_point.DuckDBTable
#' @aliases st_geometry_type
#' @aliases st_geometry_type.default
#' @aliases st_geometry_type.DuckDBTable
#' @aliases st_is_closed
#' @aliases st_is_closed.default
#' @aliases st_is_closed.DuckDBTable
#' @aliases st_is_empty
#' @aliases st_is_empty.default
#' @aliases st_is_empty.DuckDBTable
#' @aliases st_is_ring
#' @aliases st_is_ring.default
#' @aliases st_is_ring.DuckDBTable
#' @aliases st_is_simple
#' @aliases st_is_simple.default
#' @aliases st_is_simple.DuckDBTable
#' @aliases st_is_valid.DuckDBTable
#' @aliases st_num_geometries
#' @aliases st_num_geometries.default
#' @aliases st_num_geometries.DuckDBTable
#' @aliases st_num_interior_rings
#' @aliases st_num_interior_rings.default
#' @aliases st_num_interior_rings.DuckDBTable
#' @aliases st_num_points
#' @aliases st_num_points.default
#' @aliases st_num_points.DuckDBTable
#' @aliases st_start_point
#' @aliases st_start_point.default
#' @aliases st_start_point.DuckDBTable
#'
#' @aliases st_area.DuckDBTable
#' @aliases st_distance
#' @aliases st_distance.default
#' @aliases st_distance.DuckDBTable
#' @aliases st_length
#' @aliases st_length.default
#' @aliases st_length.DuckDBTable
#' @aliases st_perimeter
#' @aliases st_perimeter.default
#' @aliases st_perimeter.DuckDBTable
#'
#' @aliases st_boundary.DuckDBTable
#' @aliases st_buffer.DuckDBTable
#' @aliases st_build_area
#' @aliases st_build_area.default
#' @aliases st_build_area.DuckDBTable
#' @aliases st_centroid.DuckDBTable
#' @aliases st_collection_extract.DuckDBTable
#' @aliases st_concave_hull.DuckDBTable
#' @aliases st_convex_hull.DuckDBTable
#' @aliases st_envelope
#' @aliases st_envelope.DuckDBTable
#' @aliases st_exterior_ring.DuckDBTable
#' @aliases st_flip_coordinates
#' @aliases st_flip_coordinates.default
#' @aliases st_flip_coordinates.DuckDBTable
#' @aliases st_inscribed_circle
#' @aliases st_inscribed_circle.default
#' @aliases st_inscribed_circle.DuckDBTable
#' @aliases st_line_interpolate
#' @aliases st_line_interpolate.default
#' @aliases st_line_interpolate.DuckDBTable
#' @aliases st_line_merge.DuckDBTable
#' @aliases st_line_project
#' @aliases st_line_project.default
#' @aliases st_line_project.DuckDBTable
#' @aliases st_line_substring
#' @aliases st_line_substring.default
#' @aliases st_line_substring.DuckDBTable
#' @aliases st_make_valid.DuckDBTable
#' @aliases st_minimum_rotated_rectangle.DuckDBTable
#' @aliases st_node.DuckDBTable
#' @aliases st_normalize.DuckDBTable
#' @aliases st_point_on_surface.DuckDBTable
#' @aliases st_reduce_precision
#' @aliases st_reduce_precision.default
#' @aliases st_reduce_precision.DuckDBTable
#' @aliases st_remove_repeated_points
#' @aliases st_remove_repeated_points.default
#' @aliases st_remove_repeated_points.DuckDBTable
#' @aliases st_reverse.DuckDBTable
#' @aliases st_simplify.DuckDBTable
#' @aliases st_voronoi.DuckDBTable
#'
#' @aliases st_contains
#' @aliases st_contains.default
#' @aliases st_contains.DuckDBTable
#' @aliases st_contains_properly
#' @aliases st_contains_properly.default
#' @aliases st_contains_properly.DuckDBTable
#' @aliases st_covered_by
#' @aliases st_covered_by.default
#' @aliases st_covered_by.DuckDBTable
#' @aliases st_covers
#' @aliases st_covers.default
#' @aliases st_covers.DuckDBTable
#' @aliases st_crosses
#' @aliases st_crosses.default
#' @aliases st_crosses.DuckDBTable
#' @aliases st_disjoint
#' @aliases st_disjoint.default
#' @aliases st_disjoint.DuckDBTable
#' @aliases st_equals
#' @aliases st_equals.default
#' @aliases st_equals.DuckDBTable
#' @aliases st_intersects.DuckDBTable
#' @aliases st_is_within_distance
#' @aliases st_is_within_distance.default
#' @aliases st_is_within_distance.DuckDBTable
#' @aliases st_overlaps
#' @aliases st_overlaps.default
#' @aliases st_overlaps.DuckDBTable
#' @aliases st_touches
#' @aliases st_touches.default
#' @aliases st_touches.DuckDBTable
#' @aliases st_within
#' @aliases st_within.default
#' @aliases st_within.DuckDBTable
#' @aliases st_within_properly
#' @aliases st_within_properly.default
#' @aliases st_within_properly.DuckDBTable
#'
#' @aliases st_difference.DuckDBTable
#' @aliases st_intersection.DuckDBTable
#' @aliases st_nearest_points.DuckDBTable
#' @aliases st_union.DuckDBTable
#'
#' @aliases st_collect
#' @aliases st_collect.default
#'
#' @aliases st_filter.DuckDBTable
#' @aliases st_join.DuckDBTable
#' @aliases st_intersects_table
#' @aliases st_join_table
#' @aliases st_make_envelope_sql
#' @aliases st_point_sql
#' @aliases st_geomfromtext_sql
#' @aliases st_union_agg
#' @aliases st_collect_agg
#' @aliases st_envelope_agg
#'
#' @keywords utilities methods
#'
#' @return
#' Method return types are documented in the sections above.
#'
#' @examples
#' spatial_path <- system.file("extdata", "spatial", package = "DuckDBSpatial")
#' df <- DuckDBDataFrame(spatial_path)
#' df <- df[!is.na(df$type), ]
#' query_pt <- sf::st_sfc(sf::st_point(c(30, 10)))
#' filtered <- st_filter(df, query_pt)
#' nrow(filtered)
#' st_make_envelope_sql(0, 0, 100, 100)
#'
#' @name DuckDBTable-spatial
NULL

#' @import methods BiocGenerics
replaceSlots <- BiocGenerics:::replaceSlots

### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
### Internal geometry-to-SQL helpers
###

#' @importFrom sf st_as_text
.wkt <- function(x) st_as_text(x, digits = 17L)

#' @importFrom sf st_as_text
#' @importFrom dplyr sql
.geom_to_sql <- function(y) {
    if (inherits(y, "sql"))
        return(y)
    if (is.call(y))
        return(y)
    if (is.character(y))
        return(sql(sprintf("ST_GeomFromText('%s')", y)))
    if (inherits(y, "sfg"))
        return(sql(sprintf("ST_GeomFromText('%s')", .wkt(y))))
    if (inherits(y, "sfc")) {
        if (length(y) != 1L)
            stop("'y' must be a single geometry (sfc of length 1); use ",
                 "layerSpatialMatch(), st_join(), or st_join_table() to ",
                 "match against multiple features instead")
        return(sql(sprintf("ST_GeomFromText('%s')", .wkt(y[[1L]]))))
    }
    if (is(y, "DuckDBTable") || is.data.frame(y))
        stop("'y' is a table with multiple features, not a single ",
             "reference geometry; use layerSpatialMatch(), st_join(), or ",
             "st_join_table() to match against another table instead")
    stop("unsupported geometry type: ", class(y)[1L])
}

#' @rdname DuckDBTable-spatial
#' @param xmin,ymin,xmax,ymax Bounding box limits.
#' @export
st_make_envelope_sql <- function(xmin, ymin, xmax, ymax) {
    .st_make_envelope_sql(xmin, ymin, xmax, ymax)
}

#' @importFrom dplyr sql
.st_make_envelope_sql <- function(xmin, ymin, xmax, ymax) {
    sql(sprintf("ST_MakeEnvelope(%s, %s, %s, %s)",
                as.numeric(xmin), as.numeric(ymin),
                as.numeric(xmax), as.numeric(ymax)))
}

### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
### Coercion methods
###

#' @exportS3Method sf::st_as_binary
#' @importFrom DuckDBDataFrame sql_call
#' @importFrom sf st_as_binary
st_as_binary.DuckDBTable <- function(x, ..., hex = FALSE) {
    fun <- if (isTRUE(hex)) "ST_AsHEXWKB" else "ST_AsWKB"
    .sql_call_geom(x, fun)
}

#' @exportS3Method sf::st_as_text
#' @importFrom DuckDBDataFrame sql_call
#' @importFrom sf st_as_text
st_as_text.DuckDBTable <- function(x, ..., geojson = FALSE) {
    fun <- if (isTRUE(geojson)) "ST_AsGeoJSON" else "ST_AsText"
    .sql_call_geom(x, fun)
}

### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
### Introspection methods
###

#' @export
#' @importFrom DuckDBDataFrame coltypes
hasGeometry <- function(x, geom = "geometry") {
    if (!is(x, "DuckDBTable"))
        stop("'x' must be a DuckDBTable or DuckDBDataFrame")
    types <- coltypes(x)
    geom %in% names(types) && isTRUE(unname(types[[geom]]) == "geometry")
}

#' @importFrom DuckDBDataFrame coltypes
.detect_geom_colname <- function(x, arg = "x") {
    types <- coltypes(x)
    geom <- names(types)[!is.na(types) & unname(types) == "geometry"]
    if (length(geom) != 1L)
        stop("'", arg, "' must have exactly one GEOMETRY column")
    geom
}

#' @importFrom DuckDBDataFrame coltypes
.geom_colname <- function(x, default = "geometry") {
    types <- coltypes(x)
    geom <- names(types)[!is.na(types) & unname(types) == "geometry"]
    if (length(geom) == 1L) geom else default
}

#' @export
#' @importFrom DuckDBDataFrame coltypes
#' @importFrom sf st_geometry
st_geometry.DuckDBTable <- function(obj, ...) {
    obj[, .detect_geom_colname(obj, "obj"), drop = FALSE]
}

#' @importFrom DuckDBDataFrame sql_call
.sql_call_geom <- function(x, fun, ...) {
    sql_call(st_geometry(x), fun, ...)
}

.sql_call_geom_replace <- function(x, fun, ...) {
    geom <- .detect_geom_colname(x)
    datacols <- x@datacols
    datacols[[geom]] <- do.call("call", list(fun, datacols[[geom]], ...), quote = TRUE)
    replaceSlots(x, datacols = datacols, check = FALSE)
}

### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
### Materialization methods
###

#' @exportS3Method sf::st_crs
#' @importFrom dplyr summarize
#' @importFrom sf st_crs
st_crs.DuckDBTable <- function(x, ..., geom = "geometry") {
    if (!hasGeometry(x, geom))
        stop("'", geom, "' is not a GEOMETRY column of 'x'")
    aggr <- list(crs = call("ST_CRS", call("FIRST", x@datacols[[geom]])))
    res <- as.data.frame(summarize(tblconn(x, select = FALSE), !!!aggr))
    st_crs(res[["crs"]])
}

# The one-geometry-column table that 'geom' (default: the only GEOMETRY
# column) selects from 'x'.
.geometry_table <- function(x, geom, arg) {
    if (is.null(geom)) {
        geom <- .detect_geom_colname(x, arg)
    } else if (!hasGeometry(x, geom)) {
        stop("'", geom, "' is not a GEOMETRY column of '", arg, "'")
    }
    x[, geom, drop = FALSE]
}

#' @exportS3Method sf::st_bbox
#' @importFrom sf st_bbox
st_bbox.DuckDBTable <- function(obj, ..., geom = NULL) {
    .bbox_of(.geometry_table(obj, geom, "obj"))
}

#' @exportS3Method sf::st_coordinates
#' @importFrom sf st_coordinates
st_coordinates.DuckDBTable <- function(x, ..., geom = NULL) {
    .coordinates_of(.geometry_table(x, geom, "x"))
}

#' @exportS3Method sf::st_as_sfc
#' @importFrom sf st_as_sfc st_crs<-
st_as_sfc.DuckDBTable <-
function(x, ..., crs = NA_integer_, GeoJSON = FALSE, WKB = FALSE, geom = "geometry") {
    if (!geom %in% names(x@datacols))
        stop("'", geom, "' is not a column of 'x'")
    col <- as.data.frame(x[, geom, drop = FALSE], optional = TRUE)[[geom]]
    if (hasGeometry(x, geom)) {
        out <- .wkb_column_to_sfc(col, st_crs(x, geom = geom), ...)
        if (!is.na(crs))
            st_crs(out) <- crs
        return(out)
    }
    if (isTRUE(WKB)) {
        .wkb_column_to_sfc(col, crs, ...)
    } else {
        .text_column_to_sfc(col, crs, isTRUE(GeoJSON), ...)
    }
}

#' @importFrom sf st_as_sfc
.wkb_column_to_sfc <- function(col, crs, ...) {
    if (inherits(col, "wk_wkb"))
        col <- unclass(col)
    empty <- as.raw(c(0x01, 0x07, 0, 0, 0, 0, 0, 0, 0))
    col[vapply(col, is.null, NA)] <- list(empty)
    if (...length() == 0L && length(col) > 0L) {
        out <- .wkbColumnToSfcFast(col)
        if (!is.null(out)) {
            st_crs(out) <- crs
            return(out)
        }
    }
    st_as_sfc(structure(col, class = "WKB"), ..., crs = crs)
}

.wkbColumnToSfcFast <- function(col) {
    tryCatch({
        wkb <- wk::new_wk_wkb(col)
        if (any(wk::wk_meta(wkb)$geometry_type %in% c(4L, 7L))) {
            NULL
        } else {
            out <- st_as_sfc(wkb)
            if (identical(attr(out, "n_empty"), 0L) && .allCoordsFinite(wkb)) out
        }
    }, error = function(e) NULL)
}

.allCoordsFinite <- function(wkb, block = 65536L) {
    n <- length(wkb)
    for (from in seq.int(1L, n, by = block)) {
        v <- wk::wk_coords(wkb[from:min(n, from + block - 1L)])
        v <- v[setdiff(names(v), c("feature_id", "part_id", "ring_id"))]
        if (!all(vapply(v, function(a) all(is.finite(a)), NA)))
            return(FALSE)
    }
    TRUE
}

#' @importFrom sf st_as_sfc
.text_column_to_sfc <- function(col, crs, GeoJSON, ...) {
    empty <- if (isTRUE(GeoJSON))
        '{"type":"GeometryCollection","geometries":[]}'
    else
        "GEOMETRYCOLLECTION EMPTY"
    col[is.na(col)] <- empty
    st_as_sfc(col, ..., crs = crs, GeoJSON = isTRUE(GeoJSON))
}

#' @exportS3Method sf::st_as_sf
#' @importFrom DuckDBDataFrame coltypes
#' @importFrom sf st_as_sf
st_as_sf.DuckDBTable <- function(x, ..., geom = "geometry") {
    if (!hasGeometry(x, geom))
        stop("'", geom, "' is not a GEOMETRY column of 'x'")
    types <- coltypes(x)
    geomcols <- names(types)[types == "geometry"]
    df <- as.data.frame(x, optional = TRUE)
    for (gc in geomcols) {
        df[[gc]] <- .wkb_column_to_sfc(df[[gc]], st_crs(x, geom = gc))
    }
    st_as_sf(df, ..., sf_column_name = geom)
}

### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
### Accessor methods
###

#' @export
st_dimension <- function(x, ...) UseMethod("st_dimension")

#' @export
st_dimension.default <- function(x, ...) sf::st_dimension(x, ...)

#' @export
#' @importFrom DuckDBDataFrame sql_call
st_dimension.DuckDBTable <- function(x, ...) {
    .sql_call_geom(x, "ST_Dimension")
}

#' @export
st_end_point <- function(x, ...) UseMethod("st_end_point")

#' @export
st_end_point.default <- function(x, ...) {
    stop("st_end_point is not implemented for this class")
}

#' @export
#' @importFrom DuckDBDataFrame sql_call
st_end_point.DuckDBTable <- function(x, ...) {
    .sql_call_geom(x, "ST_EndPoint")
}

#' @export
st_geometry_type <- function(x, ...) UseMethod("st_geometry_type")

#' @export
st_geometry_type.default <- function(x, ...) sf::st_geometry_type(x, ...)

#' @export
#' @importFrom DuckDBDataFrame sql_call
st_geometry_type.DuckDBTable <- function(x, ...) {
    .sql_call_geom(x, "ST_GeometryType")
}

#' @export
st_is_closed <- function(x, ...) UseMethod("st_is_closed")

#' @export
st_is_closed.default <- function(x, ...) {
    stop("st_is_closed is not implemented for this class")
}

#' @export
#' @importFrom DuckDBDataFrame sql_call
st_is_closed.DuckDBTable <- function(x, ...) {
    .sql_call_geom(x, "ST_IsClosed")
}

#' @export
st_is_empty <- function(x, ...) UseMethod("st_is_empty")

#' @export
st_is_empty.default <- function(x, ...) sf::st_is_empty(x, ...)

#' @export
#' @importFrom DuckDBDataFrame sql_call
st_is_empty.DuckDBTable <- function(x, ...) {
    .sql_call_geom(x, "ST_IsEmpty")
}

#' @export
st_is_ring <- function(x, ...) UseMethod("st_is_ring")

#' @export
st_is_ring.default <- function(x, ...) {
    stop("st_is_ring is not implemented for this class")
}

#' @export
#' @importFrom DuckDBDataFrame sql_call
st_is_ring.DuckDBTable <- function(x, ...) {
    .sql_call_geom(x, "ST_IsRing")
}

#' @export
st_is_simple <- function(x, ...) UseMethod("st_is_simple")

#' @export
st_is_simple.default <- function(x, ...) sf::st_is_simple(x, ...)

#' @export
#' @importFrom DuckDBDataFrame sql_call
st_is_simple.DuckDBTable <- function(x, ...) {
    .sql_call_geom(x, "ST_IsSimple")
}

#' @exportS3Method sf::st_is_valid
#' @importFrom DuckDBDataFrame sql_call
#' @importFrom sf st_is_valid
st_is_valid.DuckDBTable <- function(x, ...) {
    .sql_call_geom(x, "ST_IsValid")
}

#' @export
st_num_geometries <- function(x, ...) UseMethod("st_num_geometries")

#' @export
st_num_geometries.default <- function(x, ...) {
    stop("st_num_geometries is not implemented for this class")
}
#' @export
#' @importFrom DuckDBDataFrame sql_call
st_num_geometries.DuckDBTable <- function(x, ...) {
    .sql_call_geom(x, "ST_NumGeometries")
}

#' @export
st_num_interior_rings <- function(x, ...) UseMethod("st_num_interior_rings")

#' @export
st_num_interior_rings.default <- function(x, ...) {
    stop("st_num_interior_rings is not implemented for this class")
}
#' @export
#' @importFrom DuckDBDataFrame sql_call
st_num_interior_rings.DuckDBTable <- function(x, ...) {
    .sql_call_geom(x, "ST_NumInteriorRings")
}

#' @export
st_num_points <- function(x, ...) UseMethod("st_num_points")

#' @export
st_num_points.default <- function(x, ...) {
    stop("st_num_points is not implemented for this class")
}

#' @export
#' @importFrom DuckDBDataFrame sql_call
st_num_points.DuckDBTable <- function(x, ...) {
    .sql_call_geom(x, "ST_NumPoints")
}

#' @export
st_start_point <- function(x, ...) UseMethod("st_start_point")

#' @export
st_start_point.default <- function(x, ...) {
    stop("st_start_point is not implemented for this class")
}

#' @export
#' @importFrom DuckDBDataFrame sql_call
st_start_point.DuckDBTable <- function(x, ...) {
    .sql_call_geom(x, "ST_StartPoint")
}

### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
### Measurement methods
###

#' @exportS3Method sf::st_area
#' @importFrom DuckDBDataFrame sql_call
#' @importFrom sf st_area
st_area.DuckDBTable <- function(x, ...) {
    .sql_call_geom(x, "ST_Area")
}

#' @export
st_distance <- function(x, y, ...) UseMethod("st_distance")

#' @export
st_distance.default <- function(x, y, ...) sf::st_distance(x, y, ...)

#' @export
#' @importFrom DuckDBDataFrame sql_call
st_distance.DuckDBTable <- function(x, y, ...) {
    .sql_call_geom(x, "ST_Distance", .geom_to_sql(y))
}

#' @export
st_length <- function(x, ...) UseMethod("st_length")

#' @export
st_length.default <- function(x, ...) sf::st_length(x, ...)

#' @export
#' @importFrom DuckDBDataFrame sql_call
st_length.DuckDBTable <- function(x, ...) {
    .sql_call_geom(x, "ST_Length")
}

#' @export
st_perimeter <- function(x, ...) UseMethod("st_perimeter")

#' @export
st_perimeter.default <- function(x, ...) sf::st_perimeter(x, ...)

#' @export
#' @importFrom DuckDBDataFrame sql_call
st_perimeter.DuckDBTable <- function(x, ...) {
    .sql_call_geom(x, "ST_Perimeter")
}

### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
### Unary operations
###

#' @exportS3Method sf::st_boundary
#' @importFrom DuckDBDataFrame sql_call
#' @importFrom sf st_boundary
st_boundary.DuckDBTable <- function(x, ...) {
    .sql_call_geom_replace(x, "ST_Boundary")
}

#' @exportS3Method sf::st_buffer
#' @importFrom DuckDBDataFrame sql_call
#' @importFrom sf st_buffer
st_buffer.DuckDBTable <-
function(x, dist, nQuadSegs = 30L, endCapStyle = "ROUND", joinStyle = "ROUND",
         mitreLimit = 1, singleSide = FALSE, ...)
{
    if (...length())
        stop("unused argument", if (...length() > 1L) "s", " in st_buffer(): ",
             paste(...names() %||% rep("", ...length()), collapse = ", "))
    args <- .buffer_arguments(dist, nQuadSegs, endCapStyle, joinStyle,
                              mitreLimit, singleSide)
    do.call(.sql_call_geom_replace, c(list(x, "ST_Buffer"), args))
}

.buffer_arguments <-
function(dist, nQuadSegs, endCapStyle, joinStyle, mitreLimit, singleSide)
{
    number <- function(x, what, positive = FALSE) {
        if (!is.numeric(x) || length(x) != 1L || !is.finite(x) ||
            (positive && x <= 0))
            stop("'", what, "' must be a single ", if (positive) "positive ",
                 "number")
        as.numeric(x)
    }
    style <- function(x, what, choices, prefix) {
        if (!is.character(x) || length(x) != 1L || is.na(x) ||
            !toupper(x) %in% choices)
            stop("'", what, "' must be one of ",
                 paste(sprintf('"%s"', choices), collapse = ", "))
        paste0(prefix, toupper(x))
    }
    if (!isTRUE(singleSide) && !isFALSE(singleSide))
        stop("'singleSide' must be TRUE or FALSE")
    if (singleSide)
        stop("'singleSide = TRUE' is not supported: DuckDB's ST_Buffer() cannot ",
             "buffer on one side only")
    list(number(dist, "dist"),
         as.integer(number(nQuadSegs, "nQuadSegs", positive = TRUE)),
         style(endCapStyle, "endCapStyle", c("ROUND", "FLAT", "SQUARE"), "CAP_"),
         style(joinStyle, "joinStyle", c("ROUND", "MITRE", "BEVEL"), "JOIN_"),
         number(mitreLimit, "mitreLimit", positive = TRUE))
}

#' @export
st_build_area <- function(x, ...) UseMethod("st_build_area")

#' @export
st_build_area.default <- function(x, ...) {
    stop("st_build_area is not implemented for this class")
}

#' @export
#' @importFrom DuckDBDataFrame sql_call
st_build_area.DuckDBTable <- function(x, ...) {
    .sql_call_geom_replace(x, "ST_BuildArea")
}

#' @exportS3Method sf::st_centroid
#' @importFrom DuckDBDataFrame sql_call
#' @importFrom sf st_centroid
st_centroid.DuckDBTable <- function(x, ...) {
    .sql_call_geom_replace(x, "ST_Centroid")
}

.collection_extract_type_to_int <- function(type) {
    type <- match.arg(type, c("POINT", "LINESTRING", "POLYGON"))
    switch(type, POINT = 1L, LINESTRING = 2L, POLYGON = 3L)
}

#' @exportS3Method sf::st_collection_extract
#' @importFrom DuckDBDataFrame sql_call
#' @importFrom sf st_collection_extract
st_collection_extract.DuckDBTable <-
function(x, type = c("POLYGON", "POINT", "LINESTRING"), warn = FALSE, ...) {
    type_int <- .collection_extract_type_to_int(type)
    .sql_call_geom_replace(x, "ST_CollectionExtract", type_int)
}

#' @exportS3Method sf::st_concave_hull
#' @importFrom DuckDBDataFrame sql_call
#' @importFrom sf st_concave_hull
st_concave_hull.DuckDBTable <-
function(x, ratio, ..., allow_holes = FALSE) {
    .sql_call_geom_replace(x, "ST_ConcaveHull", as.numeric(ratio), allow_holes)
}

#' @exportS3Method sf::st_convex_hull
#' @importFrom DuckDBDataFrame sql_call
#' @importFrom sf st_convex_hull
st_convex_hull.DuckDBTable <- function(x, ...) {
    .sql_call_geom_replace(x, "ST_ConvexHull")
}

#' @export
st_envelope <- function(x, ...) UseMethod("st_envelope")

#' @export
#' @importFrom DuckDBDataFrame sql_call
st_envelope.DuckDBTable <- function(x, ...) {
    .sql_call_geom_replace(x, "ST_Envelope")
}

#' @exportS3Method sf::st_exterior_ring
#' @importFrom DuckDBDataFrame sql_call
#' @importFrom sf st_exterior_ring
st_exterior_ring.DuckDBTable <- function(x, ...) {
    .sql_call_geom_replace(x, "ST_ExteriorRing")
}

#' Apply a 2-D affine coordinate transform to geometries
#'
#' Applies a 2-D affine map to a geometry column via DuckDB \code{ST_Affine}:
#' \eqn{x' = a x + b y + xoff}, \eqn{y' = d x + e y + yoff}. The affine may be a
#' \code{\link{coordinate-transforms}} object (e.g. \code{ctScale},
#' \code{ctRotation}, \code{ctSequence}), lowered to its 2-D coefficients, or a
#' numeric matrix (\code{2x2} linear, \code{2x3} linear+offset, or \code{3x3}
#' homogeneous). Errors if the transform is not 2-D-expressible (e.g. a
#' dimensionality change). For point layers stored as \code{x}/\code{y} columns
#' rather than a geometry column, use \code{\link{transformLayer}}.
#'
#' @param x A \code{DuckDBTable} / \code{DuckDBColumn} geometry, or an \code{sf}
#'   object (default method).
#' @param affine A \code{CoordinateTransform} or affine matrix.
#' @param ... Ignored.
#'
#' @return An object of the same class as \code{x} with transformed geometries.
#'
#' @examples
#' spatial_path <- system.file("extdata", "spatial", "type=polygon",
#'                             package = "DuckDBSpatial")
#' df <- DuckDBDataFrame::DuckDBDataFrame(spatial_path)
#' geom <- df[["geometry"]]
#'
#' # doubling both x and y scale quadruples the area
#' sf::st_area(geom)
#' scaled <- st_affine(geom, ctScale(c(2, 2)))
#' sf::st_area(scaled)
#'
#' @seealso \code{\link{coordinate-transforms}}, \code{\link{transformLayer}}
#' @export
st_affine <- function(x, affine, ...) UseMethod("st_affine")

#' @export
st_affine.default <- function(x, affine, ...) {
    stop("st_affine is not implemented for this class")
}

#' @export
#' @importFrom DuckDBDataFrame sql_call
st_affine.DuckDBTable <- function(x, affine, ...) {
    co <- .ctTo2DAffine(affine)
    .sql_call_geom_replace(x, "ST_Affine", co$a, co$b, co$d, co$e, co$xoff, co$yoff)
}

#' @export
st_flip_coordinates <- function(x, ...) UseMethod("st_flip_coordinates")

#' @export
st_flip_coordinates.default <- function(x, ...) {
    stop("st_flip_coordinates is not implemented for this class")
}

#' @export
#' @importFrom DuckDBDataFrame sql_call
st_flip_coordinates.DuckDBTable <- function(x, ...) {
    .sql_call_geom_replace(x, "ST_FlipCoordinates")
}

#' @export
#' @importFrom S4Vectors endoapply
st_inscribed_circle <- function(x, ...) UseMethod("st_inscribed_circle")

#' @export
#' @importFrom sf st_inscribed_circle
st_inscribed_circle.default <- function(x, ...) sf::st_inscribed_circle(x, ...)

#' @export
st_inscribed_circle.DuckDBTable <-
function(x, dTolerance, ..., nQuadSegs = 30) {
    stopifnot(!missing(dTolerance), is.numeric(dTolerance), length(dTolerance) == 1L)
    dtol <- as.numeric(dTolerance)
    geom <- .detect_geom_colname(x)
    datacols <- x@datacols
    j <- datacols[[geom]]
    mic <- call("ST_MaximumInscribedCircle", j, dtol)
    center <- call("struct_extract", mic, "center")
    radius <- call("struct_extract", mic, "radius")
    datacols[[geom]] <- call("ST_Buffer", center, radius)
    replaceSlots(x, datacols = datacols, check = FALSE)
}

#' @export
st_line_interpolate <- function(line, dist, ...) UseMethod("st_line_interpolate")

#' @export
#' @importFrom sf st_line_interpolate
st_line_interpolate.default <- function(line, dist, ...) {
    sf::st_line_interpolate(line, dist, ...)
}

#' @export
#' @importFrom S4Vectors endoapply
st_line_interpolate.DuckDBTable <-
function(line, dist, ..., normalized = FALSE) {
    stopifnot(is.numeric(dist), length(dist) == 1L)
    d <- as.numeric(dist)
    line <- st_geometry(line)
    FUN <- function(j) {
        frac <- if (normalized) d
                else call("/", d, call("ST_Length", j))
        call("ST_LineInterpolatePoint", j, frac)
    }
    datacols <- endoapply(line@datacols, FUN)
    replaceSlots(line, datacols = datacols, check = FALSE)
}

#' @exportS3Method sf::st_line_merge
#' @importFrom DuckDBDataFrame sql_call
#' @importFrom sf st_line_merge
st_line_merge.DuckDBTable <- function(x, ..., directed = FALSE) {
    .sql_call_geom_replace(x, "ST_LineMerge", directed)
}

#' @export
st_line_project <- function(line, point, ...) UseMethod("st_line_project")

#' @export
#' @importFrom sf st_line_project
st_line_project.default <- function(line, point, ...) {
    sf::st_line_project(line, point, ...)
}

#' @export
#' @importFrom S4Vectors endoapply
st_line_project.DuckDBTable <-
function(line, point, ..., normalized = FALSE) {
    pt_sql <- .geom_to_sql(point)
    line <- st_geometry(line)
    FUN <- function(j) {
        frac <- call("ST_LineLocatePoint", j, pt_sql)
        if (normalized) frac else call("*", frac, call("ST_Length", j))
    }
    datacols <- endoapply(line@datacols, FUN)
    replaceSlots(line, datacols = datacols, check = FALSE)
}

#' @export
st_line_substring <- function(line, start, end, ...) UseMethod("st_line_substring")

#' @export
st_line_substring.default <- function(line, start, end, ...) {
    stop("st_line_substring is not implemented for this class")
}

#' @export
#' @importFrom DuckDBDataFrame sql_call
st_line_substring.DuckDBTable <- function(line, start, end, ...) {
    .sql_call_geom_replace(line, "ST_LineSubstring", as.numeric(start), as.numeric(end))
}

#' @exportS3Method sf::st_make_valid
#' @importFrom DuckDBDataFrame sql_call
#' @importFrom sf st_make_valid
st_make_valid.DuckDBTable <- function(x, ...) {
    .sql_call_geom_replace(x, "ST_MakeValid")
}

#' @exportS3Method sf::st_minimum_rotated_rectangle
#' @importFrom DuckDBDataFrame sql_call
#' @importFrom sf st_minimum_rotated_rectangle
st_minimum_rotated_rectangle.DuckDBTable <- function(x, ...) {
    .sql_call_geom_replace(x, "ST_MinimumRotatedRectangle")
}

#' @exportS3Method sf::st_node
#' @importFrom DuckDBDataFrame sql_call
#' @importFrom sf st_node
st_node.DuckDBTable <- function(x, ...) {
    .sql_call_geom_replace(x, "ST_Node")
}

#' @exportS3Method sf::st_normalize
#' @importFrom DuckDBDataFrame sql_call
#' @importFrom sf st_normalize
st_normalize.DuckDBTable <- function(x, ...) {
    .sql_call_geom_replace(x, "ST_Normalize")
}

#' @exportS3Method sf::st_point_on_surface
#' @importFrom DuckDBDataFrame sql_call
#' @importFrom sf st_point_on_surface
st_point_on_surface.DuckDBTable <- function(x, ...) {
    .sql_call_geom_replace(x, "ST_PointOnSurface")
}

#' @export
st_reduce_precision <- function(x, precision, ...) UseMethod("st_reduce_precision")

#' @export
st_reduce_precision.default <- function(x, precision, ...) {
    stop("st_reduce_precision is not implemented for this class")
}

#' @export
#' @importFrom DuckDBDataFrame sql_call
st_reduce_precision.DuckDBTable <- function(x, precision, ...) {
    .sql_call_geom_replace(x, "ST_ReducePrecision", as.numeric(precision))
}

#' @export
st_remove_repeated_points <- function(x, ...) UseMethod("st_remove_repeated_points")

#' @export
st_remove_repeated_points.default <- function(x, ...) {
    stop("st_remove_repeated_points is not implemented for this class")
}

#' @export
#' @importFrom DuckDBDataFrame sql_call
st_remove_repeated_points.DuckDBTable <- function(x, ...) {
    .sql_call_geom_replace(x, "ST_RemoveRepeatedPoints")
}

#' @exportS3Method sf::st_reverse
#' @importFrom DuckDBDataFrame sql_call
#' @importFrom sf st_reverse
st_reverse.DuckDBTable <- function(x, ...) {
    .sql_call_geom_replace(x, "ST_Reverse")
}

#' @exportS3Method sf::st_simplify
#' @importFrom DuckDBDataFrame sql_call
#' @importFrom sf st_simplify
st_simplify.DuckDBTable <-
function(x, preserveTopology = FALSE, dTolerance = 0.0, ...) {
    fun <- if (isTRUE(preserveTopology)) "ST_SimplifyPreserveTopology"
           else "ST_Simplify"
    .sql_call_geom_replace(x, fun, as.numeric(dTolerance))
}

#' @exportS3Method sf::st_voronoi
#' @importFrom DuckDBDataFrame sql_call
#' @importFrom sf st_voronoi
st_voronoi.DuckDBTable <- function(x, ...) {
    .sql_call_geom_replace(x, "ST_VoronoiDiagram")
}

### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
### Binary spatial predicates
###

#' @export
st_contains <- function(x, y, ...) UseMethod("st_contains")

#' @export
st_contains.default <- function(x, y, ...) sf::st_contains(x, y, ...)

#' @export
#' @importFrom DuckDBDataFrame sql_call
st_contains.DuckDBTable <- function(x, y, ...) {
    .sql_call_geom(x, "ST_Contains", .geom_to_sql(y))
}

#' @export
st_contains_properly <- function(x, y, ...) UseMethod("st_contains_properly")

#' @export
st_contains_properly.default <- function(x, y, ...) {
    sf::st_contains_properly(x, y, ...)
}

#' @export
#' @importFrom DuckDBDataFrame sql_call
st_contains_properly.DuckDBTable <- function(x, y, ...) {
    .sql_call_geom(x, "ST_ContainsProperly", .geom_to_sql(y))
}

#' @export
st_covered_by <- function(x, y, ...) UseMethod("st_covered_by")

#' @export
st_covered_by.default <- function(x, y, ...) sf::st_covered_by(x, y, ...)

#' @export
#' @importFrom DuckDBDataFrame sql_call
st_covered_by.DuckDBTable <- function(x, y, ...) {
    .sql_call_geom(x, "ST_CoveredBy", .geom_to_sql(y))
}

#' @export
st_covers <- function(x, y, ...) UseMethod("st_covers")

#' @export
st_covers.default <- function(x, y, ...) sf::st_covers(x, y, ...)

#' @export
#' @importFrom DuckDBDataFrame sql_call
st_covers.DuckDBTable <- function(x, y, ...) {
    .sql_call_geom(x, "ST_Covers", .geom_to_sql(y))
}

#' @export
st_crosses <- function(x, y, ...) UseMethod("st_crosses")

#' @export
st_crosses.default <- function(x, y, ...) sf::st_crosses(x, y, ...)

#' @export
#' @importFrom DuckDBDataFrame sql_call
st_crosses.DuckDBTable <- function(x, y, ...) {
    .sql_call_geom(x, "ST_Crosses", .geom_to_sql(y))
}

#' @export
st_disjoint <- function(x, y, ...) UseMethod("st_disjoint")

#' @export
st_disjoint.default <- function(x, y, ...) sf::st_disjoint(x, y, ...)

#' @export
#' @importFrom DuckDBDataFrame sql_call
st_disjoint.DuckDBTable <- function(x, y, ...) {
    .sql_call_geom(x, "ST_Disjoint", .geom_to_sql(y))
}

#' @export
st_equals <- function(x, y, ...) UseMethod("st_equals")

#' @export
st_equals.default <- function(x, y, ...) sf::st_equals(x, y, ...)

#' @export
#' @importFrom DuckDBDataFrame sql_call
st_equals.DuckDBTable <- function(x, y, ...) {
    .sql_call_geom(x, "ST_Equals", .geom_to_sql(y))
}

#' @exportS3Method sf::st_intersects
#' @importFrom DuckDBDataFrame sql_call
#' @importFrom sf st_intersects
st_intersects.DuckDBTable <- function(x, y, ...) {
    .sql_call_geom(x, "ST_Intersects", .geom_to_sql(y))
}

#' @export
st_is_within_distance <- function(x, y, ...) UseMethod("st_is_within_distance")

#' @export
st_is_within_distance.default <- function(x, y, ...) {
    sf::st_is_within_distance(x, y, ...)
}

#' @export
#' @importFrom DuckDBDataFrame sql_call
st_is_within_distance.DuckDBTable <- function(x, y, dist, ...) {
    .sql_call_geom(x, "ST_DWithin", .geom_to_sql(y), as.numeric(dist))
}

#' @export
st_overlaps <- function(x, y, ...) UseMethod("st_overlaps")

#' @export
st_overlaps.default <- function(x, y, ...) sf::st_overlaps(x, y, ...)

#' @export
#' @importFrom DuckDBDataFrame sql_call
st_overlaps.DuckDBTable <- function(x, y, ...) {
    .sql_call_geom(x, "ST_Overlaps", .geom_to_sql(y))
}

#' @export
st_touches <- function(x, y, ...) UseMethod("st_touches")

#' @export
st_touches.default <- function(x, y, ...) sf::st_touches(x, y, ...)

#' @export
#' @importFrom DuckDBDataFrame sql_call
st_touches.DuckDBTable <- function(x, y, ...) {
    .sql_call_geom(x, "ST_Touches", .geom_to_sql(y))
}

#' @export
st_within <- function(x, y, ...) UseMethod("st_within")

#' @export
st_within.default <- function(x, y, ...) sf::st_within(x, y, ...)

#' @export
#' @importFrom DuckDBDataFrame sql_call
st_within.DuckDBTable <- function(x, y, ...) {
    .sql_call_geom(x, "ST_Within", .geom_to_sql(y))
}

#' @export
st_within_properly <- function(x, y, ...) UseMethod("st_within_properly")

#' @export
st_within_properly.default <- function(x, y, ...) {
    t(sf::st_contains_properly(y, x, ...))
}

#' @export
#' @importFrom DuckDBDataFrame sql_call
st_within_properly.DuckDBTable <- function(x, y, ...) {
    .sql_call_geom(x, "ST_WithinProperly", .geom_to_sql(y))
}

### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
### Binary spatial set operations
###

#' @exportS3Method sf::st_difference
#' @importFrom DuckDBDataFrame sql_call
#' @importFrom sf st_difference
st_difference.DuckDBTable <- function(x, y, ...) {
    .sql_call_geom_replace(x, "ST_Difference", .geom_to_sql(y))
}

#' @exportS3Method sf::st_intersection
#' @importFrom DuckDBDataFrame sql_call
#' @importFrom sf st_intersection
st_intersection.DuckDBTable <- function(x, y, ...) {
    .sql_call_geom_replace(x, "ST_Intersection", .geom_to_sql(y))
}

#' @exportS3Method sf::st_nearest_points
#' @importFrom DuckDBDataFrame sql_call
#' @importFrom sf st_nearest_points
st_nearest_points.DuckDBTable <- function(x, y, ...) {
    .sql_call_geom(x, "ST_ShortestLine", .geom_to_sql(y))
}

#' @exportS3Method sf::st_union
#' @importFrom DuckDBDataFrame sql_call
#' @importFrom sf st_union
st_union.DuckDBTable <- function(x, y, ...) {
    if (missing(y))
        return(.union_agg_sfc(x, .detect_geom_colname(x)))
    .sql_call_geom_replace(x, "ST_Union", .geom_to_sql(y))
}

#' @importFrom DuckDBDataFrame DuckDBTable tblconn
#' @importFrom dplyr summarize
#' @importFrom sf st_as_sfc
.union_agg_sfc <- function(x, geom) {
    aggr <- list(geometry = call("ST_Union_Agg", x@datacols[[geom]]))
    conn <- summarize(tblconn(x, select = FALSE), !!!aggr)
    st_as_sfc(DuckDBTable(conn, datacols = "geometry"))
}

### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
### Aggregate spatial operations (generic and default only)
###

#' @export
st_collect <- function(x, ...) UseMethod("st_collect")

#' @export
st_collect.default <- function(x, ...) sf::st_combine(x, ...)

### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
### Spatial filter, join, sparse intersects
### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -

#' @rdname DuckDBTable-spatial
#' @param wkt A WKT character string.
#' @export
st_geomfromtext_sql <- function(wkt) .geom_to_sql(wkt)

#' @rdname DuckDBTable-spatial
#' @param x_col,y_col Column names for x and y coordinates.
#' @importFrom dplyr sql
#' @export
st_point_sql <- function(x_col, y_col) {
    sql(sprintf('ST_Point("%s", "%s")', x_col, y_col))
}

#' @importFrom DuckDBDataFrame DuckDBDataFrame tblconn dbconn
#' @importFrom dbplyr sql_render
#' @importFrom dplyr sql tbl
.lazy_sql_ddf <- function(conn, sql_txt) {
    DuckDBDataFrame(tbl(conn, sql(sql_txt)))
}

#' @importFrom DuckDBDataFrame addRowPosition tblconn
#' @importFrom dbplyr sql_render
.query_with_position <- function(x) {
    sql_render(addRowPosition(x, tblconn(x, select = FALSE), "__rowid__"))
}

#' @rdname DuckDBTable-spatial
#' @param x A \code{DuckDBTable} or \code{DuckDBDataFrame}.
#' @param y A geometry to test against.
#' @param sparse Logical; return a lazy table when \code{TRUE}.
#' @param ... Ignored.
#' @importFrom DuckDBDataFrame DuckDBDataFrame tblconn dbconn
#' @importFrom dbplyr sql_render
#' @importFrom DBI dbGetQuery
#' @export
st_intersects_table <- function(x, y, sparse = TRUE, ...) {
    if (!is(x, "DuckDBTable"))
        stop("'x' must be a DuckDBTable or DuckDBDataFrame")
    y_sql <- .geom_to_sql(y)
    conn <- dbconn(x)
    x_q <- .query_with_position(x)
    x_geom <- .geom_col_sql_ref(conn, x_q, .geom_colname(x), prefix = "t")
    sql_txt <- sprintf(
        paste0("SELECT CAST(t.__rowid__ AS BIGINT) AS id_x, 1 AS id_y ",
               "FROM (%s) t WHERE ST_Intersects(%s, %s)"),
        x_q, x_geom, as.character(y_sql))
    if (isTRUE(sparse)) {
        .lazy_sql_ddf(conn, sql_txt)
    } else {
        sql_txt
    }
}

#' @rdname DuckDBTable-spatial
#' @param x A \code{DuckDBTable} or \code{DuckDBDataFrame}.
#' @param y A geometry to test against.
#' @param .predicate Spatial predicate function (default \code{st_intersects}).
#' @param ... Passed to \code{.predicate}.
#' @exportS3Method sf::st_filter
#' @importFrom sf st_filter st_intersects
st_filter.DuckDBTable <- function(x, y, ..., .predicate = st_intersects) {
    geom <- x[[.geom_colname(x)]]
    hits <- .predicate(geom, y, ...)
    if (is(hits, "DuckDBColumn")) {
        x[hits, , drop = FALSE]
    } else {
        hits <- as.logical(hits)
        idx <- which(hits)
        if (length(idx))
            x[idx, , drop = FALSE]
        else
            x[integer(0L), , drop = FALSE]
    }
}

.st_predicate_sql_name <- function(join) {
    preds <- c(
        st_intersects = "ST_Intersects", st_within = "ST_Within",
        st_contains = "ST_Contains", st_covers = "ST_Covers",
        st_covered_by = "ST_CoveredBy", st_overlaps = "ST_Overlaps",
        st_touches = "ST_Touches", st_equals = "ST_Equals",
        st_crosses = "ST_Crosses", st_disjoint = "ST_Disjoint")
    for (nm in names(preds)) {
        fn <- tryCatch(getExportedValue("sf", nm), error = function(e) NULL)
        if (!is.null(fn) && identical(join, fn)) {
            return(preds[[nm]])
        }
    }
    stop("st_join() on a DuckDBTable supports an sf spatial predicate ",
         "(st_intersects, st_within, st_contains, st_covers, st_covered_by, ",
         "st_overlaps, st_touches, st_equals, st_crosses, st_disjoint); ",
         "the supplied 'join' was not recognized")
}

.duckdbspatial_tmp_counter <- local({
    i <- 0L
    function() {
        i <<- i + 1L
        sprintf("__duckdbspatial_tmp_%d_%d__", Sys.getpid(), i)
    }
})

### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
### WKT-vs-GEOMETRY schema probe for hand-built join SQL
###

#' @importFrom DBI dbGetQuery
.geom_col_is_native <- function(conn, query_sql, colname) {
    colname_sql <- gsub('"', '""', colname, fixed = TRUE)
    probe_sql <- sprintf('SELECT typeof("%s") AS "__type__" FROM (%s) LIMIT 1',
                         colname_sql, query_sql)
    probed <- tryCatch(dbGetQuery(conn, probe_sql), error = function(e) NULL)
    if (is.null(probed) || nrow(probed) == 0L) {
        probed <- tryCatch(dbGetQuery(conn, sprintf("DESCRIBE (%s)", query_sql)),
                           error = function(e) NULL)
        if (is.null(probed))
            return(FALSE)
        idx <- match(colname, probed$column_name)
        return(!is.na(idx) && .is_geometry_type(probed$column_type[idx]))
    }
    .is_geometry_type(probed[["__type__"]][1L])
}

.is_geometry_type <- function(type) {
    !is.na(type) && grepl("^geometry(\\(.*\\))?$", tolower(type))
}

.geom_col_sql_ref <- function(conn, query_sql, colname, prefix = NULL) {
    colname_sql <- gsub('"', '""', colname, fixed = TRUE)
    ref <- if (is.null(prefix)) sprintf('"%s"', colname_sql)
           else sprintf('%s."%s"', prefix, colname_sql)
    if (.geom_col_is_native(conn, query_sql, colname)) ref
    else sprintf("ST_GeomFromText(%s)", ref)
}

.sfcUniformDim <- function(sfc) {
    if (is.null(attr(sfc, "z_range")) && is.null(attr(sfc, "m_range")))
        return(TRUE)
    length(unique(vapply(sfc, function(g) class(g)[1L], ""))) <= 1L
}

#' @importFrom DuckDBDataFrame DuckDBDataFrame acquireDuckDBConn
#' @importFrom dplyr copy_to mutate sql
#' @importFrom sf st_as_binary st_as_sfc st_as_text st_geometry st_sfc
.as_duckdb_table <- function(x, conn = NULL) {
    if (is(x, "DuckDBTable"))
        return(x)
    if (is.null(conn))
        conn <- acquireDuckDBConn()
    df <- as.data.frame(x, optional = TRUE)
    if (inherits(x, "sf")) {
        geomcol <- attr(x, "sf_column")
        sfc <- st_geometry(x)
    } else {
        geomcol <- "geometry"
        if (!geomcol %in% names(df))
            stop("'x' must be an sf object or a data.frame with a ",
                 "'geometry' column")
        col <- df[[geomcol]]
        if (inherits(col, "sfc")) {
            sfc <- col
        } else if (is.character(col)) {
            col[is.na(col)] <- "GEOMETRYCOLLECTION EMPTY"
            sfc <- tryCatch(st_as_sfc(col), error = function(e) NULL)
            if (is.null(sfc))
                stop("cannot parse WKT geometry column; pass an sf object")
        } else if (is.list(col) && all(vapply(col, function(r) is.null(r) || is.raw(r), NA))) {
            empty_geom <- st_as_sfc("GEOMETRYCOLLECTION EMPTY")[[1L]]
            sfc <- tryCatch(
                st_sfc(lapply(col, function(r) {
                    if (is.null(r)) empty_geom
                    else st_as_sfc(structure(list(r), class = "WKB"))[[1L]]
                })),
                error = function(e) NULL)
            if (is.null(sfc))
                stop("cannot infer geometry types from WKB column; pass an sf object")
        } else {
            stop("'x' must be an sf object, or a data.frame whose ",
                 "'geometry' column is an 'sfc' or a list of raw WKB")
        }
    }
    wkb <- .sfcUniformDim(sfc)
    df[[geomcol]] <- if (wkb) st_as_binary(sfc, hex = TRUE) else .wkt(sfc)
    tmp <- copy_to(conn, df, name = .duckdbspatial_tmp_counter(),
                   temporary = TRUE, overwrite = TRUE)
    geomcol_sql <- gsub('"', '""', geomcol, fixed = TRUE)
    cast <- setNames(list(sql(sprintf('%s("%s")',
        if (wkb) "ST_GeomFromHEXWKB" else "ST_GeomFromText", geomcol_sql))), geomcol)
    tmp <- mutate(tmp, !!!cast)
    DuckDBDataFrame(tmp)
}

#' @rdname DuckDBTable-spatial
#' @param x A \code{DuckDBTable}/\code{DuckDBDataFrame}, or an in-memory
#'   \code{sf}/\code{data.frame} with a geometry column.
#' @param y A \code{DuckDBTable}/\code{DuckDBDataFrame}, or an in-memory
#'   \code{sf}/\code{data.frame} with a geometry column, to join against.
#' @param join Spatial predicate function (default \code{st_intersects}).
#' @param suffix Length-two character vector of suffixes for attribute names
#'   that \code{x} and \code{y} share, as in \code{sf::st_join()}.
#' @param left Logical; keep the rows of \code{x} that match nothing (a left
#'   join, the default, as in \code{sf::st_join()}), or only those that match.
#' @param largest Not supported; \code{TRUE} is an error.
#' @param ... Ignored.
#' @exportS3Method sf::st_join
#' @importFrom DuckDBDataFrame DuckDBDataFrame tblconn dbconn keynames
#' @importFrom dbplyr sql_render
#' @importFrom sf st_join st_intersects
st_join.DuckDBTable <- function(x, y, join = st_intersects, ...,
                                suffix = c(".x", ".y"), left = TRUE,
                                largest = FALSE) {
    if (isTRUE(largest))
        stop("'largest = TRUE' is not supported on a DuckDBTable")
    if (!isTRUEorFALSE(left))
        stop("'left' must be TRUE or FALSE")
    y <- .as_duckdb_table(y, dbconn(x))
    pred <- .st_predicate_sql_name(join)
    conn <- dbconn(x)
    x_q <- sql_render(tblconn(x, select = FALSE))
    y_q <- sql_render(tblconn(y, select = FALSE))
    x_gname <- .geom_colname(x)
    y_gname <- .geom_colname(y)
    x_geom <- .geom_col_sql_ref(conn, x_q, x_gname, prefix = "x")
    y_geom <- .geom_col_sql_ref(conn, y_q, y_gname, prefix = "y")
    x_cols <- setdiff(unique(c(keynames(x), colnames(x))), x_gname)
    y_cols <- setdiff(unique(c(keynames(y), colnames(y))), y_gname)
    shared <- intersect(x_cols, y_cols)
    x_out <- ifelse(x_cols %in% shared, paste0(x_cols, suffix[1L]), x_cols)
    y_out <- ifelse(y_cols %in% shared, paste0(y_cols, suffix[2L]), y_cols)
    q <- function(v) paste0('"', gsub('"', '""', v, fixed = TRUE), '"')
    select_sql <- paste(c(sprintf("x.%s AS %s", q(x_cols), q(x_out)),
                          sprintf("y.%s AS %s", q(y_cols), q(y_out)),
                          sprintf("x.%s AS %s", q(x_gname), q(x_gname))),
                        collapse = ", ")
    sql_txt <- sprintf("SELECT %s FROM (%s) x %s JOIN (%s) y ON %s(%s, %s)",
                       select_sql, x_q, if (left) "LEFT" else "INNER", y_q,
                       pred, x_geom, y_geom)
    .lazy_sql_ddf(conn, sql_txt)
}

#' @rdname DuckDBTable-spatial
#' @param sparse Logical; return a lazy table when \code{TRUE} (default).
#' @export
#' @importFrom DuckDBDataFrame DuckDBDataFrame tblconn dbconn
#' @importFrom dbplyr sql_render
#' @importFrom sf st_intersects
st_join_table <- function(x, y, join = st_intersects, sparse = TRUE, ...) {
    x <- .as_duckdb_table(x)
    y <- .as_duckdb_table(y, dbconn(x))
    pred <- .st_predicate_sql_name(join)
    conn <- dbconn(x)
    x_q <- .query_with_position(x)
    y_q <- .query_with_position(y)
    x_geom <- .geom_col_sql_ref(conn, x_q, .geom_colname(x), prefix = "x")
    y_geom <- .geom_col_sql_ref(conn, y_q, .geom_colname(y), prefix = "y")
    sql_txt <- sprintf(
        paste0("SELECT CAST(x.__rowid__ AS BIGINT) AS id_x, ",
               "CAST(y.__rowid__ AS BIGINT) AS id_y ",
               "FROM (%s) x INNER JOIN (%s) y ON %s(%s, %s)"),
        x_q, y_q, pred, x_geom, y_geom)
    if (isTRUE(sparse)) {
        .lazy_sql_ddf(conn, sql_txt)
    } else {
        sql_txt
    }
}

#' @importFrom DuckDBDataFrame DuckDBTable tblconn
#' @importFrom dplyr group_by summarize
#' @importFrom S4Vectors new2
.spatial_geometry_agg <- function(x, fun, by = NULL) {
    if (is(x, "DuckDBTable"))
        x <- x[[.detect_geom_colname(x)]]
    if (!is(x, "DuckDBColumn"))
        stop("'x' must be a DuckDBColumn or DuckDBTable with a geometry column")
    table <- x@table
    geom <- table@datacols[[1L]]
    conn <- tblconn(x, select = FALSE)
    aggr <- list(geometry = call("ST_AsText", call(fun, geom)))
    if (is.null(by)) {
        conn <- summarize(conn, !!!aggr)
    } else {
        conn <- summarize(group_by(conn, !!!lapply(by, as.name)), !!!aggr)
    }
    new2("DuckDBColumn", table = DuckDBTable(conn, datacols = "geometry"), check = FALSE)
}

#' @rdname DuckDBTable-spatial
#' @param x A \code{DuckDBColumn} or \code{DuckDBTable} geometry column.
#' @param by Optional grouping column name(s).
#' @param ... Ignored.
#' @export
st_union_agg <- function(x, by = NULL, ...) {
    .spatial_geometry_agg(x, "ST_Union_Agg", by = by)
}

#' @rdname DuckDBTable-spatial
#' @param x A \code{DuckDBColumn} or \code{DuckDBTable} geometry column.
#' @param by Optional grouping column name(s).
#' @param ... Ignored.
#' @export
st_collect_agg <- function(x, by = NULL, ...) {
    if (is(x, "DuckDBTable"))
        x <- x[[.detect_geom_colname(x)]]
    if (!is(x, "DuckDBColumn"))
        stop("'x' must be a DuckDBColumn or DuckDBTable with a geometry column")
    table <- x@table
    geom <- table@datacols[[1L]]
    conn <- tblconn(x, select = FALSE)
    aggr <- list(geometry = call("ST_AsText", call("ST_Collect", call("list", geom))))
    if (is.null(by)) {
        conn <- summarize(conn, !!!aggr)
    } else {
        conn <- summarize(group_by(conn, !!!lapply(by, as.name)), !!!aggr)
    }
    new2("DuckDBColumn", table = DuckDBTable(conn, datacols = "geometry"), check = FALSE)
}

#' @rdname DuckDBTable-spatial
#' @param x A \code{DuckDBColumn} or \code{DuckDBTable} geometry column.
#' @param by Optional grouping column name(s).
#' @param ... Ignored.
#' @export
st_envelope_agg <- function(x, by = NULL, ...) {
    .spatial_geometry_agg(x, "ST_Envelope_Agg", by = by)
}
