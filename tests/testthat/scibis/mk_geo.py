import sys, shutil, tempfile, glob, os
import pandas as pd, pyarrow as pa, pyarrow.parquet as pq
from shapely import wkb, Point, Polygon, MultiPoint
import scibis as sb
from scibis import DuckDBGeoDataFrame, write_parquet

out = sys.argv[1]
os.makedirs(out, exist_ok=True)

def make(name, geoms, crs, ids=None):
    tmp = tempfile.mkdtemp()
    src = os.path.join(tmp, "src.parquet")
    df = pd.DataFrame({"id": list(range(len(geoms))) if ids is None else ids,
                       "geometry": [g.wkb if g is not None else None for g in geoms]})
    schema = pa.schema([("id", pa.int64()), ("geometry", pa.binary())])
    pq.write_table(pa.Table.from_pandas(df, schema=schema, preserve_index=False), src)
    gdf = DuckDBGeoDataFrame(src, crs=crs)
    dst = os.path.join(tmp, "out")
    write_parquet(gdf, dst)
    part = glob.glob(os.path.join(dst, "shapes", "*.parquet"))
    assert len(part) == 1, part
    shutil.copy(part[0], os.path.join(out, name + ".parquet"))

make("points_4326", [Point(1, 2), Point(3, 4), Point(-5, 6)], "EPSG:4326")
make("points_32633", [Point(500000, 4649776), Point(500100, 4649876)], "EPSG:32633")
make("polygons_nocrs", [Polygon([(0, 0), (4, 0), (4, 4), (0, 0)]), MultiPoint([(1, 1), (2, 2)])], None)
make("points_z", [Point(1, 2, 3), Point(4, 5, 9)], "EPSG:4326")
make("points_empty", [], "EPSG:3857")
print(sorted(os.listdir(out)))
