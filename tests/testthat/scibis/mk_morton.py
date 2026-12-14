import sys, numpy as np, pandas as pd
from scibis._core._cluster import cluster_sort, as_cluster_spec  # noqa
import scibis._core._cluster as c
rng = np.random.default_rng(20261212)
n = 40
df = pd.DataFrame({"id": np.arange(1, n + 1),
                   "x": np.round(rng.uniform(-50, 250, n), 3),
                   "y": np.round(rng.uniform(0, 1000, n), 3),
                   "z": np.round(rng.uniform(-5, 5, n), 3)})
def order(cols):
    code = c.morton_code_nd([df[k].to_numpy() for k in cols])
    return np.argsort(code, kind="stable")
o2 = order(["x", "y"]); o3 = order(["x", "y", "z"])
df["rank2d"] = np.empty(n, int); df.loc[o2, "rank2d"] = np.arange(1, n + 1)
df["rank3d"] = np.empty(n, int); df.loc[o3, "rank3d"] = np.arange(1, n + 1)
df.to_csv(sys.argv[1], index=False)
