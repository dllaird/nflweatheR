# Visibility extinction-coefficient units check (see inst/TODO_verify.md, item 1).
# Usage: python data-raw/checks/visibility_units_check.py GRB:2023-12-02:2023-12-04 BUF:2022-11-17:2022-11-20 ORD:2024-01-12:2024-01-14 MSP:2023-12-31:2024-01-03
# Compares the 10-min harmonic mean of 1-min visibilities (coefficient read as km^-1) with METAR visibility < 10 mi.
import sys, io, math, urllib.request, time
import pandas as pd, numpy as np
from scipy.optimize import brentq
KM_PER_MI = 1.609344
def night(s):  # s in mi^-1, Rasmussen eq 24, I0=25, CDB=0.084
    f = lambda v: math.log(25/(0.084*v))/v - s
    try: return brentq(f, 1e-5, 25/0.084*0.999999)
    except Exception: return np.nan
res=[]
for spec in sys.argv[1:]:
    st,d1,d2 = spec.split(":")
    u = f"https://mesonet.agron.iastate.edu/cgi-bin/request/asos1min.py?station={st}&vars=vis1_coeff,vis1_nd&sts={d1}T00:00Z&ets={d2}T00:00Z&sample=1min&what=download&tz=UTC"
    m = pd.read_csv(io.StringIO(urllib.request.urlopen(u).read().decode()), na_values="M"); time.sleep(1)
    m["t"] = pd.to_datetime(m["valid(UTC)"]); m=m.set_index("t")
    u2 = f"https://mesonet.agron.iastate.edu/cgi-bin/request/asos.py?station={st}&data=vsby&year1={d1[:4]}&month1={int(d1[5:7])}&day1={int(d1[8:])}&year2={d2[:4]}&month2={int(d2[5:7])}&day2={int(d2[8:])}&tz=Etc/UTC&format=onlycomma&latlon=no&missing=M&report_type=3"
    h = pd.read_csv(io.StringIO(urllib.request.urlopen(u2).read().decode()), na_values="M"); time.sleep(1)
    h["t"] = pd.to_datetime(h["valid"])
    for _, r in h.iterrows():
        if not (r.vsby < 10): continue
        w = m.loc[r.t - pd.Timedelta(minutes=10): r.t - pd.Timedelta(minutes=1)].dropna()
        if len(w) < 8 or w.vis1_nd.nunique()!=1: continue
        nd = w.vis1_nd.iloc[0].upper()
        smi = w.vis1_coeff.values*KM_PER_MI
        if nd=="D": v = 2.9004/smi
        else: v = np.array([night(s) for s in smi])
        hm = len(v)/np.sum(1/v)
        res.append((st, nd, r.vsby, hm))
d = pd.DataFrame(res, columns=["st","nd","metar","calc"]); d["ratio"]=d.calc/d.metar
print(d.groupby("nd").ratio.describe(percentiles=[.25,.5,.75]).round(3))
print(d.groupby(["st","nd"]).ratio.median().round(3))
