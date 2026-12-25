import hashlib
import json
import os
import platform
import sys
from importlib.metadata import version
from pathlib import Path

import numpy as np
import pandas as pd
import patsy
from scipy.special import expit
from threadpoolctl import threadpool_limits

kok = Path(__file__).resolve().parents[1]
kaynak = os.environ.get("GYKA_VERI") or (kok / "veri_klasoru.txt").read_text(encoding="utf-8").splitlines()[0].strip()
src = kok / kaynak / "yetiskin_2025.parquet"
dest = kok / "Results" / "18_main_bootstrap.csv"
kapi_dosya = kok / "Results" / "denetim" / "kapi_python.csv"
ortam = kok / "Results" / "python_ortam.txt"

md5 = hashlib.md5(src.read_bytes()).hexdigest()
fields = ["FK070", "f_kayit", "hane_buyuklugu", "FY050", "MODUL1_F_8", "MODUL1_F_9", "FB100",
          "FE030", "FK090", "gelir_dilim5", "HB030", "FS020", "FS030", "FB030", "hane_kimlik"]
tum = pd.read_parquet(src)
satir, sutun = tum.shape
d = tum[fields]
del tum
q = d.loc[(d.FK070 >= 65) & (d.f_kayit == 1) & (d.hane_buyuklugu > 1)].copy()
assert len(q) == 7417 and not q.isna().any().any()
q["no"] = (q.FY050 != 1).astype(float)
q["mar"] = np.where(q.FB100 == 1, 1, np.where(q.FB100 == 3, 3, 2))
q["size"] = np.minimum(q.hane_buyuklugu, 4)
q["edu"] = pd.cut(q.FE030, [-1, 1, 3, 4, 6, 10], labels=False)
assert np.allclose(np.quantile(q.FK070, [0, .25, .50, .75, 1]), [65, 68, 71, 76, 102])
x = patsy.dmatrix('1+no+cr(FK070,knots=(68,71,76),constraints="center")+C(FK090)+C(edu)'
                  '+C(gelir_dilim5)+C(HB030)+C(FS020)+C(FS030)+C(mar)+C(size)', q,
                  return_type="dataframe", NA_action="raise")
j = x.columns.get_loc("no")
X = np.ascontiguousarray(x.to_numpy())
base = (q.FB030 / q.FB030.mean()).to_numpy()
y = (q.MODUL1_F_8.isin([11, 12]) & q.MODUL1_F_9.isin([11, 12])).astype(float).to_numpy()
idx, labels = pd.factorize(q.hane_kimlik, sort=True)
G = len(labels)
assert G == 5101 and idx.min() == 0
B, seed = 2000, 20261213
rng = np.random.default_rng(seed)


def fit(w, start):
    coef = start.copy()
    for _ in range(30):
        p = expit(X @ coef)
        a = X.T @ (X * (w * p * (1 - p))[:, None])
        change = np.linalg.solve(a, X.T @ (w * (y - p)))
        coef += change
        if np.max(np.abs(change)) < 1e-8:
            eta0 = X @ coef - coef[j] * X[:, j]
            return coef, 100 * (w @ (expit(eta0 + coef[j]) - expit(eta0))) / w.sum()
    raise ArithmeticError("Non-convergence")


with threadpool_limits(limits=1):
    init, estimate = fit(base, np.zeros(X.shape[1]))
    vals = []
    for b in range(B):
        count = np.bincount(rng.integers(G, size=G), minlength=G)
        try:
            vals.append(fit(base * count[idx], init)[1])
        except (ArithmeticError, np.linalg.LinAlgError):
            continue
if len(vals) < .99 * B:
    raise ArithmeticError("Excessive failures")
lo, hi = np.quantile(vals, [.025, .975])
summary = dict(estimate_pp=estimate, se_boot=np.std(vals, ddof=1), lo=lo, hi=hi,
               seed=seed, B=B, failed=B - len(vals), households=G, adults=len(q))
pd.DataFrame([summary]).to_csv(dest, index=False)

r06 = pd.read_csv(kok / "Results" / "06_main_difference.csv")
kapi = pd.DataFrame([
    ("python_estimate_equals_r", r06.diff_pp.iloc[0], estimate, 1e-5),
    ("python_estimate_plan", -13.0177485, estimate, 1e-5),
    ("bootstrap_se", 1.67, summary["se_boot"], .01),
    ("bootstrap_lo", -16.25, lo, .01),
    ("bootstrap_hi", -9.65, hi, .01),
    ("bootstrap_failed", 0, summary["failed"], 0),
], columns=["kapi", "beklenen", "bulunan", "tolerans"])
kapi["tutuyor"] = (kapi.bulunan - kapi.beklenen).abs() <= kapi.tolerans + 1e-9
kapi.to_csv(kapi_dosya, index=False)

paketler = {p: version(p) for p in ["numpy", "pandas", "pyarrow", "patsy", "scipy", "threadpoolctl", "matplotlib", "fonttools"]}
ortam.write_text("\n".join([
    f"Python {platform.python_version()} ({platform.python_implementation()}, {sys.platform})",
    f"Platform {platform.platform()}",
    f"yetiskin_2025.parquet MD5 {md5}, satir {satir}, sutun {sutun}",
    "Paketler " + json.dumps(paketler),
]) + "\n", encoding="utf-8")
print(summary)
print(kapi.to_string(index=False))
if not kapi.tutuyor.all():
    raise SystemExit("Python kapisi tutmadi.")
