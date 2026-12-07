"""Verificación independiente de herramienta_E3.R (otro lenguaje y otros métodos).
Uso: python verificacion_independiente_E3.py <carpeta_datos> <RUT> <resultados_E3.csv>
Rehace desde los datos crudos las 30 métricas con pandas/numpy/scipy/statsmodels:
 - versión más alta con drop_duplicates; ticker->id con merge_asof; t' con groupby().shift();
 - tipo de cambio con merge_asof; salida de bolsa con searchsorted;
 - curva con numpy.lstsq; binomial por inducción hacia atrás (no por fórmula cerrada);
 - fechas de cupón con dateutil.relativedelta; Newey-West con statsmodels (HAC);
 - GARCH con scipy.signal.lfilter.
Compara con el CSV de la herramienta (tolerancia relativa 0,01 % = 1e-4, la del profesor).
"""
import sys
import numpy as np
import pandas as pd
from scipy.stats import norm, chi2
from scipy.signal import lfilter
from scipy.optimize import brentq
from dateutil.relativedelta import relativedelta
import statsmodels.api as sm

datos, rut, archivo_herr = sys.argv[1], sys.argv[2], sys.argv[3]
P = lambda f: f"{datos}/{f}"

# ---------------- lector D4 ----------------
car = pd.read_csv(P("carteras_E3.csv"), dtype=str)
car = car[car.rut.str.replace(".", "", regex=False).str.upper() == rut.replace(".", "").upper()]
w = car.set_index("id").peso.astype(float)
mae = pd.read_csv(P("maestro_emisores.csv"), dtype=str)
mae["desde"] = pd.to_datetime(mae.desde)
mae["hasta"] = pd.to_datetime(mae.hasta.replace("9999-12-31", "2100-01-01"))
scl = pd.read_csv(P("precios_SCL.csv"), sep=";", decimal=",", dtype={"ticker": str})
scl = scl.rename(columns={"cierre": "p"}); scl["fecha"] = pd.to_datetime(scl.fecha, format="%d/%m/%Y"); scl["scl"] = True
nyc = pd.read_csv(P("precios_NYC.csv"), dtype={"ticker": str}).rename(columns={"date": "fecha", "close": "p"})
nyc["fecha"] = pd.to_datetime(nyc.fecha); nyc["scl"] = False
pr = pd.concat([scl[["fecha", "ticker", "p", "version", "scl"]], nyc[["fecha", "ticker", "p", "version", "scl"]]])
dias = np.sort(pr.fecha.unique())
pr = pr.sort_values("version").drop_duplicates(["scl", "ticker", "fecha"], keep="last")


def a_id(df):
    df = df.sort_values("fecha").reset_index(drop=True)
    m = mae.sort_values("desde")
    out = pd.merge_asof(df, m[["ticker", "id", "desde", "hasta"]], left_on="fecha", right_on="desde", by="ticker")
    return out[out.fecha <= out.hasta].drop(columns=["desde", "hasta"])


pr = a_id(pr)
sal = pd.read_csv(P("salidas_de_bolsa.csv"), sep=";", decimal=",")
sal["ultimo_dia"] = pd.to_datetime(sal.ultimo_dia)
pr = pr.merge(sal[["id", "ultimo_dia"]], on="id", how="left")
pr = pr[pr.ultimo_dia.isna() | (pr.fecha <= pr.ultimo_dia)].drop(columns="ultimo_dia")
tc = pd.read_csv(P("tipo_cambio.csv"), sep=";", decimal=",")
tc["fecha"] = pd.to_datetime(tc.fecha, format="%d-%m-%Y")
cal = pd.DataFrame({"fecha": dias})
cal = pd.merge_asof(cal, tc.sort_values("fecha"), on="fecha")
pr = pr.merge(cal, on="fecha", how="left")
pr["X"] = np.where(pr.scl, pr.clp_por_usd, 1.0)
ev = a_id(pd.read_csv(P("eventos_corporativos.csv"), dtype={"ticker": str}).assign(fecha=lambda d: pd.to_datetime(d.fecha)))
kf = ev[ev.tipo == "SPLIT"].groupby(["id", "fecha"]).valor.prod().rename("k")
dv = ev[ev.tipo == "DIVIDENDO"].groupby(["id", "fecha"]).valor.sum().rename("D")
pr = pr.merge(kf, on=["id", "fecha"], how="left").merge(dv, on=["id", "fecha"], how="left").fillna({"k": 1.0, "D": 0.0})
pr = pr.sort_values(["id", "fecha"])
ant = pr.groupby("id").p.shift() / pr.groupby("id").X.shift()
pr["rpx"] = (pr.p * pr.k / pr.X) / ant - 1
pr["rdv"] = (pr.D / pr.X) / ant
pr = pr.dropna(subset=["rpx"])
idx = np.searchsorted(dias, sal.ultimo_dia.values, side="right")
sal = sal[idx < len(dias)].assign(fecha=dias[idx[idx < len(dias)]])
filas = pd.concat([pr[["id", "fecha", "rpx", "rdv"]], sal[["id", "fecha"]].assign(rpx=sal.retorno_final.values, rdv=0.0)])
Rpx = filas.pivot_table(index="fecha", columns="id", values="rpx", aggfunc="sum").reindex(dias)
Rdv = filas.pivot_table(index="fecha", columns="id", values="rdv", aggfunc="sum").reindex(dias)
cols = list(w.index)
rpx = Rpx.reindex(columns=cols).fillna(0).values @ w.values
rdv = Rdv.reindex(columns=cols).fillna(0).values @ w.values
rtot = rpx + rdv
Rtot = Rpx + Rdv.fillna(0).where(Rpx.notna())
rmk_all = Rtot.mean(axis=1).fillna(0).values
dias = pd.to_datetime(dias)
res = {}

# ---------------- D4 ----------------
p4 = pd.read_csv(P("parametros_riesgo.csv"))
s = dias >= pd.Timestamp(p4.inicio[0])
r = rtot[s]; L = -r; rm4 = rmk_all[s]; a = p4.alfa[0]; v = int(p4.ventana[0]); n = len(L); z = norm.ppf(a)
res["N_DIAS"] = n; res["RET_ACUM"] = np.prod(1 + r) - 1
res["VAR_HIST"] = np.quantile(L, a); res["ES_HIST"] = L[L >= res["VAR_HIST"]].mean()
res["VAR_NORMAL"] = -r.mean() + r.std(ddof=1) * z
res["ES_NORMAL"] = -r.mean() + r.std(ddof=1) * norm.pdf(z) / (1 - a)
win = np.lib.stride_tricks.sliding_window_view(L, v)[:-1]       # ventana para t = v+1..n
vh = np.quantile(win, a, axis=1)
I = (L[v:] > vh).astype(int)
res["BT_INCUMPL_HIST"] = I.sum()
T_, N_ = len(I), I.sum(); p = 1 - a; ph = N_ / T_
xl = lambda x, y: 0.0 if x == 0 else x * np.log(y)
lr_uc = -2 * (xl(T_ - N_, 1 - p) + xl(N_, p) - xl(T_ - N_, 1 - ph) - xl(N_, ph))
res["KUPIEC_PVALOR"] = chi2.sf(lr_uc, 1)
pares = list(zip(I[:-1], I[1:])); c = {k: pares.count(k) for k in [(0, 0), (0, 1), (1, 0), (1, 1)]}
p01 = c[(0, 1)] / (c[(0, 0)] + c[(0, 1)]); p11 = c[(1, 1)] / (c[(1, 0)] + c[(1, 1)]) if c[(1, 0)] + c[(1, 1)] else 0
pi = (c[(0, 1)] + c[(1, 1)]) / len(pares)
lr_ind = -2 * (xl(c[(0, 0)] + c[(1, 0)], 1 - pi) + xl(c[(0, 1)] + c[(1, 1)], pi)
               - xl(c[(0, 0)], 1 - p01) - xl(c[(0, 1)], p01) - xl(c[(1, 0)], 1 - p11) - xl(c[(1, 1)], p11))
res["CHRIST_PVALOR_CC"] = chi2.sf(lr_uc + lr_ind, 2)
res["BETA_MERCADO"] = np.cov(r, rm4, ddof=1)[0, 1] / np.var(rm4, ddof=1)

# ---------------- D5 ----------------
p5 = pd.read_csv(P("parametros_D5.csv")).iloc[0]
ta = pd.read_csv(P("tasas_mercado.csv"), comment="#")
ta = ta.sort_values("version").drop_duplicates("instrumento", keep="last")
ta = ta[ta.estado.str.strip() == "ok"].copy()
ta["m"] = ta.plazo * ta.unidad.map({"dias": 1 / 365, "meses": 1 / 12, "anos": 1.0})
y = np.where(ta.tasa > 0.25, ta.tasa / 100, ta.tasa)
ta["z"] = np.select([ta.convencion == "continua", ta.convencion == "efectiva_anual"], [y, np.log(1 + y)], 2 * np.log(1 + y / 2))
f1 = lambda m, t: (1 - np.exp(-m / t)) / (m / t)
X = lambda m, t1, t2: np.column_stack([np.ones_like(m), f1(m, t1), f1(m, t1) - np.exp(-m / t1), f1(m, t2) - np.exp(-m / t2)])
mejor = (np.inf,)
for t1 in np.arange(1, 21) * 0.25:
    for t2 in np.arange(11, 41) * 0.5:
        b, *_ = np.linalg.lstsq(X(ta.m.values, t1, t2), ta.z.values, rcond=None)
        sse = ((X(ta.m.values, t1, t2) @ b - ta.z.values) ** 2).sum()
        if sse < mejor[0] - 1e-18:
            mejor = (sse, t1, t2, b)
_, t1, t2, b = mejor
zc = lambda m: X(np.atleast_1d(np.asarray(m, float)), t1, t2) @ b
rT = zc(p5["T"])[0]; res["R_T"] = rT
fv = pd.Timestamp(p5.fecha_valoracion)
s5 = (dias >= pd.Timestamp(p5.inicio)) & (dias <= fv)
r5, d5 = rpx[s5], rdv[s5]; V = int(p5.ventana)
q = np.log1p(d5[-252:].sum()); res["Q_DIVIDENDOS"] = q
res["SIGMA_HIST"] = r5[-V:].std(ddof=1) * np.sqrt(252)
s2 = np.var(r5[:V], ddof=1); om = (1 - p5.garch_alfa - p5.garch_beta) * s2
for x in r5[V:-1]:
    s2 = om + p5.garch_alfa * x ** 2 + p5.garch_beta * s2
h = [om + p5.garch_alfa * r5[-1] ** 2 + p5.garch_beta * s2]
while len(h) < int(p5.horizonte_dias):
    h.append(om + (p5.garch_alfa + p5.garch_beta) * h[-1])
sig = np.sqrt(np.mean(h) * 252)
S0, K, T = p5.S0, p5.k_put * p5.S0, p5["T"]


def bs(Kx, cp):
    d1 = (np.log(S0 / Kx) + (rT - q + sig ** 2 / 2) * T) / (sig * np.sqrt(T)); d2 = d1 - sig * np.sqrt(T)
    if cp == "p":
        return Kx * np.exp(-rT * T) * norm.cdf(-d2) - S0 * np.exp(-q * T) * norm.cdf(-d1), d1
    return S0 * np.exp(-q * T) * norm.cdf(d1) - Kx * np.exp(-rT * T) * norm.cdf(d2), d1


put, d1 = bs(K, "p"); res["BS_PUT"] = put; res["PUT_DELTA"] = -np.exp(-q * T) * norm.cdf(-d1)
res["COLLAR_K_CALL"] = brentq(lambda k: bs(k, "c")[0] - put, S0, 3 * S0, xtol=1e-12)
Nb = int(p5.N_binomial); dt = T / Nb; u = np.exp(sig * np.sqrt(dt)); pu = (np.exp((rT - q) * dt) - 1 / u) / (u - 1 / u)
val = np.maximum(K - S0 * u ** (2 * np.arange(Nb + 1) - Nb), 0)
for _ in range(Nb):
    val = np.exp(-rT * dt) * (pu * val[1:] + (1 - pu) * val[:-1])
bin_put = val[0]
bo = pd.read_csv(P("bonos_fondo.csv")); bo["venc"] = pd.to_datetime(bo.vencimiento); bo = bo[bo.venc > fv]
cf = []
for _, B in bo.iterrows():
    k = 0
    while True:
        f = B.venc - relativedelta(months=int(k * 12 / B.frecuencia))
        if f <= fv:
            break
        cf.append(((f - fv).days / 365, B.nominal_usd_mm * B.cupon_anual_pct / 100 / B.frecuencia + (B.nominal_usd_mm if k == 0 else 0)))
        k += 1
tt, cc = np.array(cf).T
Vf = lambda hh: (cc * np.exp(-(zc(tt) + hh) * tt)).sum()
V0 = Vf(0); hh = 1e-4
res["VALOR_BONOS"] = V0; res["DURACION_MOD"] = (Vf(-hh) - Vf(hh)) / (2 * V0 * hh)
res["CONVEXIDAD"] = (Vf(hh) + Vf(-hh) - 2 * V0) / (V0 * hh ** 2)
res["CAMBIO_SHOCK_REAL"] = Vf(p5.shock_pb / 1e4) / V0 - 1

# ---------------- D6 ----------------
p6 = pd.read_csv(P("parametros_D6.csv")).iloc[0]
tb = pd.read_csv(P("tbill_3m.csv"), dtype=str)
tb["fecha"] = pd.to_datetime(tb.DATE, format="%m/%d/%Y"); tb["v"] = pd.to_numeric(tb.DTB3, errors="coerce")
tb = tb.dropna(subset=["v"]).sort_values("fecha")
s6 = dias >= pd.Timestamp(p6.inicio)
d6 = pd.DataFrame({"fecha": dias[s6], "r": rtot[s6], "rm": rmk_all[s6]})
d6 = pd.merge_asof(d6, tb[["fecha", "v"]], on="fecha"); d6["rf"] = d6.v / 100 / 252
dm = d6[d6.fecha <= pd.Timestamp(p6.fin_estimacion)]
nn = len(dm); Lnw = int(np.floor(4 * (nn / 100) ** (2 / 9)))
e = (dm.r - dm.rf).values; em = (dm.rm - dm.rf).values
res["T_CLASICO"] = e.mean() / (e.std(ddof=1) / np.sqrt(nn))
o1 = sm.OLS(e, np.ones(nn)).fit(cov_type="HAC", cov_kwds={"maxlags": Lnw, "use_correction": False})
res["T_NW"] = o1.tvalues[0]
o2 = sm.OLS(e, sm.add_constant(em)).fit(cov_type="HAC", cov_kwds={"maxlags": Lnw, "use_correction": False})
res["ALFA_ANUAL"] = 252 * o2.params[0]; res["T_ALFA_NW"] = o2.tvalues[0]
x = dm.r.values; s0 = x.var(ddof=1)


def garch(xx, al, be, lam=None):
    if lam is not None:
        b_, a_, om_ = lam, 1 - lam, 0.0
    else:
        b_, a_, om_ = be, al, (1 - al - be) * s0
    y_, _ = lfilter([1.0], [1.0, -b_], om_ + a_ * xx[:-1] ** 2, zi=[b_ * s0])
    return np.concatenate([[s0], y_])


ll = lambda xx, h_: -0.5 * np.sum(np.log(2 * np.pi) + np.log(h_) + xx ** 2 / h_)
best = (-np.inf, None, None)
for ia in range(1, 31):
    for ib in range(50, 99):
        if ia + ib >= 99.5:
            continue
        l_ = ll(x, garch(x, ia / 100, ib / 100))
        if l_ > best[0]:
            best = (l_, ia / 100, ib / 100)
res["GARCH_ALFA"], res["GARCH_BETA"] = best[1], best[2]
rr = d6.r.values; oos = np.arange(nn, len(rr)); v6 = int(p6.ventana)
hh_ = np.array([rr[t - v6:t].var(ddof=1) for t in oos])
qf = lambda h_: np.mean(np.log(h_) + rr[oos] ** 2 / h_)
res["QLIKE_HIST"] = qf(hh_); res["QLIKE_EWMA"] = qf(garch(rr, 0, 0, lam=p6["lambda"])[oos])
res["QLIKE_GARCH"] = qf(garch(rr, best[1], best[2])[oos])
res["MEJOR_MODELO"] = 1 + int(np.argmin([res["QLIKE_HIST"], res["QLIKE_EWMA"], res["QLIKE_GARCH"]]))

# ---------------- comparar ----------------
herr = pd.read_csv(archivo_herr).set_index("metrica").valor
malas = 0
print(f"{'metrica':20s} {'herramienta':>22s} {'python':>22s} {'dif_rel':>10s}")
for m_ in herr.index:
    a_, b_ = herr[m_], float(res[m_]); d = abs(a_ - b_) / max(abs(b_), 1e-12)
    malas += d > 1e-4
    print(f"{m_:20s} {a_:22.12g} {b_:22.12g} {d:10.2e}{'  <-- DIFIERE' if d > 1e-4 else ''}")
print(f"\nMétricas fuera de tolerancia (0,01 %): {malas} de {len(herr)}")
print(f"Extra: binomial por inducción {bin_put:.8f} (la herramienta usa fórmula cerrada); sigma GARCH_T {sig:.8f}")
