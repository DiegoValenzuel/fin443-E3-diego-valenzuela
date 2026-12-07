# =============================================================================
# Referencia INDEPENDIENTE (Python/pandas) de la herramienta E3, para validar herramienta_E3.R.
# Reimplementa desde cero las reglas de los enunciados D4, D5 y D6 (no traduce el código R).
# Uso: python referencia_E3.py <carpeta_datos> <RUT> <carpeta_salida>
# Escribe <carpeta_salida>/resultados_E3.csv (las 30 métricas) y extras_E3.csv (métricas completas).
# =============================================================================
import sys, os, io, math, time
import numpy as np, pandas as pd
from scipy.stats import norm, chi2
from scipy.optimize import brentq
from dateutil.relativedelta import relativedelta

D, RUT, OUT = sys.argv[1], sys.argv[2], sys.argv[3]
MODO = sys.argv[4] if len(sys.argv) > 4 else "correcto"   # "error a propósito" para medir trampas (impacto_E3.py)
D = os.path.join(D, "")
os.makedirs(OUT, exist_ok=True)
t0 = time.time()


def norm_rut(x):
    return str(x).strip().replace(".", "").replace(" ", "").upper()


def sep(f):
    h = [l for l in open(f, encoding="utf-8-sig").read().splitlines() if l.strip() and not l.lstrip().startswith("#")][0]
    return ";" if h.count(";") >= h.count(",") else ","


def leer(f):
    lines = [l for l in open(f, encoding="utf-8-sig").read().splitlines() if l.strip() and not l.lstrip().startswith("#")]
    s = ";" if lines[0].count(";") >= lines[0].count(",") else ","
    x = pd.read_csv(io.StringIO("\n".join(lines)), sep=s, dtype=str, keep_default_na=False)
    x.columns = [c.strip().lower() for c in x.columns]
    return x, s == ";"


def num(s, chil):
    s = s.astype(str).str.strip()
    if chil:
        s = s.str.replace(".", "", regex=False).str.replace(",", ".", regex=False)
    return pd.to_numeric(s, errors="coerce")


def fecha(s):
    s = s.astype(str).str.strip()
    for fmt in ("%Y-%m-%d", "%d/%m/%Y", "%d-%m-%Y", "%Y/%m/%d"):
        try:
            return pd.to_datetime(s, format=fmt)
        except Exception:
            pass
    raise ValueError("formato de fecha")


# ---------------- cartera del RUT ----------------
ca, _ = leer(D + "carteras_E3.csv")
ca["rutn"] = ca.rut.map(norm_rut)
mi = ca[ca.rutn == norm_rut(RUT)]
if mi.empty:
    sys.exit("RUT no encontrado")
w = dict(zip(mi.id.str.strip(), num(mi.peso, False).astype(float)))

# ---------------- bases del D4 ----------------
m, _ = leer(D + "maestro_emisores.csv")
m["id"] = m.id.str.strip(); m["ticker"] = m.ticker.str.strip(); m["bolsa"] = m.bolsa.str.strip().str.upper()
m["d"] = fecha(m.desde); m["h"] = pd.to_datetime(m.hasta.str.strip().str.replace("9999-12-31", "2262-01-01"))


def precios(f, bolsa):
    x, chil = leer(f)
    fc = "fecha" if "fecha" in x else "date"
    pc = [c for c in ("cierre", "close", "precio", "price") if c in x][0]
    return pd.DataFrame({"f": fecha(x[fc]), "ticker": x.ticker.str.strip(), "p": num(x[pc], chil),
                         "ver": num(x.version, chil), "bolsa": bolsa})


P_all = pd.concat([precios(D + "precios_SCL.csv", "SCL"), precios(D + "precios_NYC.csv", "NYC")], ignore_index=True)
s_, chs = leer(D + "salidas_de_bolsa.csv")
S = pd.DataFrame({"id": s_.id.str.strip(), "u": fecha(s_.ultimo_dia), "rf": num(s_.retorno_final, chs)})
tc_, cht = leer(D + "tipo_cambio.csv")
TC = pd.DataFrame({"f": fecha(tc_.iloc[:, 0]), "x": num(tc_.iloc[:, 1], cht)})
TC = TC[TC.x > 0].sort_values("f")
ev_, che = leer(D + "eventos_corporativos.csv")
EV = pd.DataFrame({"ticker": ev_.ticker.str.strip(), "f": fecha(ev_.fecha), "tipo": ev_.tipo.str.strip().str.upper(),
                   "v": num(ev_.valor, che)})


def series(corte=None):
    """Devuelve DataFrame por día del fondo: rt (total cartera), rp (precio cartera), rm (índice)."""
    P = P_all if corte is None else P_all[P_all.f <= corte]
    U = np.sort(P.f.unique())
    if MODO == "version_primera":                      # error: quedarse con la primera fila del archivo
        P = P[~P.duplicated(["bolsa", "ticker", "f"])]
    else:
        P = P.sort_values(["bolsa", "ticker", "f", "ver"], ascending=[True, True, True, False])
        P = P[~P.duplicated(["bolsa", "ticker", "f"])]
    x = P.merge(m[["ticker", "bolsa", "id", "d", "h"]], on=["ticker", "bolsa"], how="inner")
    x = x[(x.f >= x.d) & (x.f <= x.h)].drop(columns=["d", "h"])
    x = x.merge(S[["id", "u"]], on="id", how="left")
    if MODO != "sin_salidas":                          # error: ignorar salidas de bolsa
        x = x[~(x.u.notna() & (x.f > x.u))]
    x = x.drop(columns="u")
    tc = TC if corte is None else TC[TC.f <= corte]
    fx = pd.merge_asof(pd.DataFrame({"f": U}), tc, on="f", direction="backward")
    fx["x"] = fx.x.fillna(tc.x.iloc[0])
    x = x.merge(fx, on="f", how="left"); x.loc[x.bolsa == "NYC", "x"] = 1.0
    e = EV.merge(m[["ticker", "id", "d", "h"]], on="ticker"); e = e[(e.f >= e.d) & (e.f <= e.h)]
    k = e[(e.tipo == "SPLIT") & (e.v > 0)].groupby(["id", "f"]).v.prod().rename("k")
    dv = e[e.tipo.isin(["DIVIDENDO", "DIVIDEND"])].groupby(["id", "f"]).v.sum().rename("D")
    x = x.join(k, on=["id", "f"]).join(dv, on=["id", "f"]); x["k"] = x.k.fillna(1.0); x["D"] = x.D.fillna(0.0)
    x = x.sort_values(["id", "f"])
    prev = (x.p / x.x).shift(1); same = x.id.eq(x.id.shift(1))
    x["rt"] = np.where(same, ((x.p * x.k + x.D) / x.x) / prev - 1, np.nan)
    x["rp"] = np.where(same, ((x.p * x.k) / x.x) / prev - 1, np.nan)
    pos = np.searchsorted(U, S.u.values, side="right")
    ok = (pos < len(U)) & S.id.isin(m.id).values & S.rf.notna().values & (MODO != "sin_salidas")
    ex = pd.DataFrame({"id": S.id[ok].values, "f": U[pos[ok]], "rt": S.rf[ok].values, "rp": S.rf[ok].values})
    allr = pd.concat([x.loc[x.rt.notna(), ["id", "f", "rt", "rp"]], ex], ignore_index=True)
    out = pd.DataFrame(index=U)
    out["rm"] = allr.groupby("f").rt.mean(); out["rm"] = out.rm.fillna(0.0)
    sub = allr[allr.id.isin(w.keys())].copy(); sub["w"] = sub.id.map(w)
    out["rt"] = (sub.rt * sub.w).groupby(sub.f).sum(); out["rp"] = (sub.rp * sub.w).groupby(sub.f).sum()
    out[["rt", "rp"]] = out[["rt", "rp"]].fillna(0.0)
    return out


SER = series()
print("series completas:", len(SER), "días;", round(time.time() - t0, 1), "s")


def xl(a, b):
    return 0.0 if a == 0 else a * math.log(b)


# =============================== D4 ===============================
p4 = leer(D + "parametros_riesgo.csv")[0].iloc[0]
alfa = float(p4.alfa); v = int(float(p4.ventana)); inicio4 = pd.Timestamp(p4.inicio.strip())
s4 = SER[SER.index >= inicio4]
r = s4.rt.values; rm = s4.rm.values; L = -r; n = len(L)
q = lambda x, a: float(np.quantile(x, a))
VH = q(L, alfa); EH = L[L >= VH].mean(); z = norm.ppf(alfa)
VN = -r.mean() + r.std(ddof=1) * z; EN = -r.mean() + r.std(ddof=1) * norm.pdf(z) / (1 - alfa)
vh = np.array([q(L[t - v:t], alfa) for t in range(v, n)])
Lb = L[v:]; ih = (Lb > vh).astype(int)


def kup(I, al):
    T = len(I); N = int(I.sum()); p = 1 - al; ph = N / T
    return -2 * (xl(T - N, 1 - p) + xl(N, p) - xl(T - N, 1 - ph) - xl(N, ph))


def chr_(I):
    a, b = I[:-1], I[1:]
    n00 = int(((a == 0) & (b == 0)).sum()); n01 = int(((a == 0) & (b == 1)).sum())
    n10 = int(((a == 1) & (b == 0)).sum()); n11 = int(((a == 1) & (b == 1)).sum())
    p01 = n01 / (n00 + n01) if n00 + n01 > 0 else 0; p11 = n11 / (n10 + n11) if n10 + n11 > 0 else 0
    pi = (n01 + n11) / (n00 + n01 + n10 + n11)
    return -2 * ((xl(n00 + n10, 1 - pi) + xl(n01 + n11, pi)) - (xl(n00, 1 - p01) + xl(n01, p01) + xl(n10, 1 - p11) + xl(n11, p11)))


LRuc = kup(ih, alfa); LRind = chr_(ih)
beta_m = np.cov(r, rm, ddof=1)[0, 1] / np.var(rm, ddof=1)
# extras del D4 (para el memo): normal, RM, GARCH, FHS, Z2
eh = np.array([L[t - v:t][L[t - v:t] >= vh[i]].mean() for i, t in enumerate(range(v, n))])
vn = np.array([(L[t - v:t]).mean() + (L[t - v:t]).std(ddof=1) * z for t in range(v, n)])
lam = float(p4["lambda"]); ga = float(p4.garch_alfa); gb = float(p4.garch_beta)
s2 = np.zeros(n); s2[v] = np.var(r[:v], ddof=1)
for t in range(v + 1, n): s2[t] = lam * s2[t - 1] + (1 - lam) * r[t - 1] ** 2
om = (1 - ga - gb) * s2[v]; g2 = np.zeros(n); g2[v] = s2[v]
for t in range(v + 1, n): g2[t] = om + ga * r[t - 1] ** 2 + gb * g2[t - 1]
vrm = z * np.sqrt(s2[v:]); vg = z * np.sqrt(g2[v:])
e_ = np.full(n, np.nan); e_[v:] = L[v:] / np.sqrt(s2[v:])
vf = np.full(n - v, np.nan)
for t in range(2 * v, n): vf[t - v] = np.sqrt(s2[t]) * q(e_[t - v:t], alfa)
inn = (Lb > vn).astype(int); irm = (Lb > vrm).astype(int); ig = (Lb > vg).astype(int)
okf = ~np.isnan(vf); iff = (Lb[okf] > vf[okf]).astype(int)
pv = lambda I: (chi2.sf(kup(I, alfa), 1), chi2.sf(kup(I, alfa) + chr_(I), 2))
srm = math.sqrt(lam * s2[n - 1] + (1 - lam) * r[n - 1] ** 2)
d4x = {"BT_N_OBS": n - v, "BT_INCUMPL_NORMAL": inn.sum(), "BT_INCUMPL_RM": irm.sum(), "BT_INCUMPL_GARCH": ig.sum(),
       "KUPIEC_PVALOR_NORMAL": pv(inn)[0], "CHRIST_PVALOR_CC_NORMAL": pv(inn)[1],
       "KUPIEC_PVALOR_RM": pv(irm)[0], "CHRIST_PVALOR_CC_RM": pv(irm)[1], "KUPIEC_PVALOR_GARCH": pv(ig)[0],
       "CHRIST_PVALOR_CC_GARCH": pv(ig)[1], "BT_N_OBS_FHS": len(iff), "BT_INCUMPL_FHS": iff.sum(),
       "KUPIEC_PVALOR_FHS": pv(iff)[0], "CHRIST_PVALOR_CC_FHS": pv(iff)[1],
       "ES_BT_Z2": (Lb * ih / eh).sum() / ((n - v) * (1 - alfa)) - 1,
       "VAR_RM_SIGUIENTE": z * srm, "VAR_GARCH_SIGUIENTE": z * math.sqrt(om + ga * r[n - 1] ** 2 + gb * g2[n - 1]),
       "VAR_FHS_SIGUIENTE": srm * q(e_[n - v:n], alfa), "RET_ACUM_MERCADO": np.prod(1 + rm) - 1,
       "VAR_HIST_ACTIVO": q(rm - r, alfa), "FECHA_INICIO_D4": str(s4.index[0].date()), "FECHA_FIN_D4": str(s4.index[-1].date())}
D4 = [("N_DIAS", n), ("RET_ACUM", np.prod(1 + r) - 1), ("VAR_HIST", VH), ("ES_HIST", EH), ("VAR_NORMAL", VN),
      ("ES_NORMAL", EN), ("BT_INCUMPL_HIST", int(ih.sum())), ("KUPIEC_PVALOR", chi2.sf(LRuc, 1)),
      ("CHRIST_PVALOR_CC", chi2.sf(LRuc + LRind, 2)), ("BETA_MERCADO", beta_m)]

# =============================== D5 ===============================
p5 = leer(D + "parametros_D5.csv")[0].iloc[0]
fv = pd.Timestamp(p5.fecha_valoracion.strip()); inicio5 = pd.Timestamp(p5.inicio.strip()); v5 = int(float(p5.ventana))
lam5 = float(p5["lambda"]); ga5 = float(p5.garch_alfa); gb5 = float(p5.garch_beta)
S0 = float(p5.s0); kput = float(p5.k_put); T = float(p5.t); H = int(float(p5.horizonte_dias))
NB = int(float(p5.n_binomial)); NMC = int(float(p5.n_mc)); seed = int(float(p5.semilla_mc)); shock = float(p5.shock_pb) / 1e4
tm, _ = leer(D + "tasas_mercado.csv")
cal5 = {"FILAS_TASAS": len(tm)}
tm["ver"] = num(tm.version, False).fillna(0); tm["inst"] = tm.instrumento.str.strip().str.upper()
tm = tm.sort_values(["inst", "ver"], ascending=[True, False], kind="stable")
old = tm.duplicated("inst"); cal5["FILAS_VERSION_ANTIGUA"] = int(old.sum()); tm = tm[~old]
ok = tm.estado.str.strip().str.lower() == "ok"; cal5["FILAS_STALE"] = int((~ok).sum()); tm = tm[ok].copy()
cal5["TASAS_USADAS"] = len(tm)
tx = tm.tasa.str.replace(r"\s", "", regex=True); sg = tx.str.contains("%", regex=False)
tm["y"] = tx.str.replace("%", "", regex=False).str.replace(",", ".").astype(float)
pct = sg | (tm.y >= 0.25); tm.loc[pct, "y"] /= 100; cal5["TASAS_EN_PORCENTAJE"] = int(pct.sum())
u = tm.unidad.str.strip().str.lower(); pz = tm.plazo.str.replace(",", ".").astype(float)
tm["m"] = np.where(u.str.startswith("d"), pz / 365, np.where(u.str.startswith("m"), pz / 12, pz))
c = tm.convencion.str.strip().str.lower()
if MODO == "nota_continua": c = c.map(lambda _: "continua")   # error: creerle a la nota del proveedor
tm["z"] = np.where(c.str.startswith("cont"), tm.y, np.where(c.str.startswith("efec"), np.log1p(tm.y), 2 * np.log1p(tm.y / 2)))
cal5.update(PLAZOS_EN_DIAS=int(u.str.startswith("d").sum()), PLAZOS_EN_MESES=int(u.str.startswith("m").sum()),
            TASAS_CONTINUAS=int(c.str.startswith("cont").sum()), TASAS_EFECTIVAS=int(c.str.startswith("efec").sum()),
            TASAS_NOMINAL_SEMESTRAL=int(c.str.contains("semestral").sum()))


def f1(x): return np.where(x == 0, 1.0, (1 - np.exp(-x)) / np.where(x == 0, 1, x))


def Xn(mm, t1, t2):
    mm = np.asarray(mm, float); a = f1(mm / t1); b = f1(mm / t2)
    return np.column_stack([np.ones_like(mm), a, a - np.exp(-mm / t1), b - np.exp(-mm / t2)])


best = None
for t1 in np.arange(1, 21) * 0.25:
    for t2 in 5.0 + np.arange(1, 31) * 0.5:
        Xm = Xn(tm.m.values, t1, t2); bet, *_ = np.linalg.lstsq(Xm, tm.z.values, rcond=None)
        sse = float(((tm.z.values - Xm @ bet) ** 2).sum())
        if best is None or sse < best[0]: best = (sse, t1, t2, bet)
sse, t1, t2, B = best
zc = lambda mm: Xn(np.atleast_1d(mm), t1, t2) @ B
rT = float(zc(T)[0])
s5 = series(corte=fv); s5 = s5[s5.index >= inicio5]
rt5 = s5.rt.values; rp5 = s5.rp.values; n5 = len(rp5); dd = rt5 - rp5
qd = float(np.log(1 + dd[-252:].sum()))
sig_h = rp5[-v5:].std(ddof=1) * np.sqrt(252)
s2 = np.zeros(n5); s2[v5] = np.var(rp5[:v5], ddof=1)
for t in range(v5 + 1, n5): s2[t] = lam5 * s2[t - 1] + (1 - lam5) * rp5[t - 1] ** 2
sig_e = math.sqrt(252 * (lam5 * s2[n5 - 1] + (1 - lam5) * rp5[n5 - 1] ** 2))
lp = s2[v5]; om5 = (1 - ga5 - gb5) * lp; g2 = np.zeros(n5); g2[v5] = lp
for t in range(v5 + 1, n5): g2[t] = om5 + ga5 * rp5[t - 1] ** 2 + gb5 * g2[t - 1]
g1 = om5 + ga5 * rp5[n5 - 1] ** 2 + gb5 * g2[n5 - 1]
sig_g = math.sqrt(252 * np.mean(lp + (ga5 + gb5) ** np.arange(H) * (g1 - lp)))
K = kput * S0


def bs(Sx, Kx, rr, qq, sgm, TT):
    d1 = (np.log(Sx / Kx) + (rr - qq + sgm ** 2 / 2) * TT) / (sgm * np.sqrt(TT)); d2 = d1 - sgm * np.sqrt(TT)
    cc = Sx * np.exp(-qq * TT) * norm.cdf(d1) - Kx * np.exp(-rr * TT) * norm.cdf(d2)
    pp = Kx * np.exp(-rr * TT) * norm.cdf(-d2) - Sx * np.exp(-qq * TT) * norm.cdf(-d1)
    return cc, pp, d1, d2


C, Pu, d1, d2 = bs(S0, K, rT, qd, sig_g, T)
dt = T / NB; uu = math.exp(sig_g * math.sqrt(dt)); dn = 1 / uu; pr = (math.exp((rT - qd) * dt) - dn) / (uu - dn)
j = np.arange(NB + 1); Vb = np.maximum(K - S0 * uu ** j * dn ** (NB - j), 0)
for i in range(NB): Vb = math.exp(-rT * dt) * (pr * Vb[1:] + (1 - pr) * Vb[:-1])
Zr = np.random.default_rng(seed).standard_normal(NMC // 2)
drf = (rT - qd - sig_g ** 2 / 2) * T; vol = sig_g * math.sqrt(T)
pay = (np.maximum(K - S0 * np.exp(drf + vol * Zr), 0) + np.maximum(K - S0 * np.exp(drf - vol * Zr), 0)) / 2
mc = math.exp(-rT * T) * pay.mean(); mcse = math.exp(-rT * T) * pay.std(ddof=1) / math.sqrt(NMC // 2)
kc = brentq(lambda kk: bs(S0, kk, rT, qd, sig_g, T)[0] - Pu, S0, 10 * S0, xtol=1e-14, rtol=1e-15)
bo, chb = leer(D + "bonos_fondo.csv")
bo["venc"] = fecha(bo.vencimiento); viv = bo[bo.venc > fv]
flows = []
for _, rw in viv.iterrows():
    fr = int(float(rw.frecuencia)); nom = float(num(pd.Series([rw.nominal_usd_mm]), chb)[0]); cp = float(num(pd.Series([rw.cupon_anual_pct]), chb)[0])
    if fr <= 0 or cp == 0:
        flows.append(((rw.venc - fv).days / 365, nom)); continue
    kk = 0
    while True:
        dte = rw.venc - relativedelta(months=12 // fr * kk)
        if dte <= fv: break
        flows.append(((dte - fv).days / 365, nom * cp / 100 / fr + (nom if kk == 0 else 0))); kk += 1
fl = np.array(flows)
val = lambda h: float((fl[:, 1] * np.exp(-(zc(fl[:, 0]) + h) * fl[:, 0])).sum())
V0 = val(0); hh = 1e-4; Vm = val(-hh); Vp = val(hh)
Dm = (Vm - Vp) / (2 * V0 * hh); Cv = (Vp + Vm - 2 * V0) / (V0 * hh * hh)
d5x = {"NSS_B0": B[0], "NSS_B1": B[1], "NSS_B2": B[2], "NSS_B3": B[3], "NSS_TAU1": t1, "NSS_TAU2": t2,
       "NSS_RMSE_PB": math.sqrt(sse / len(tm)) * 1e4, "N_DIAS_HIST": n5, "SIGMA_EWMA": sig_e, "SIGMA_GARCH_T": sig_g,
       "BS_CALL": C, "PARIDAD": C - Pu - (S0 * math.exp(-qd * T) - K * math.exp(-rT * T)), "BIN_PUT": Vb[0],
       "MC_PUT": mc, "MC_SE": mcse, "PUT_GAMMA": math.exp(-qd * T) * norm.pdf(d1) / (S0 * sig_g * math.sqrt(T)),
       "PUT_VEGA": S0 * math.exp(-qd * T) * norm.pdf(d1) * math.sqrt(T) / 100, "PROB_EJERCICIO": norm.cdf(-d2),
       "BS_PUT_SIGMA_HIST": bs(S0, K, rT, qd, sig_h, T)[1], "BS_PUT_SIGMA_EWMA": bs(S0, K, rT, qd, sig_e, T)[1],
       "PERDIDA_MAX_CUBIERTA": (S0 - K + Pu * math.exp(rT * T)) / S0, "N_BONOS_VIGENTES": len(viv),
       "DV01": (Vm - Vp) / 2, "CAMBIO_SHOCK_DURACION": -Dm * shock, "CAMBIO_SHOCK_DUR_CONV": -Dm * shock + 0.5 * Cv * shock ** 2,
       "BONOS_VENCIDOS": len(bo) - len(viv), **cal5}
D5 = [("R_T", rT), ("Q_DIVIDENDOS", qd), ("SIGMA_HIST", sig_h), ("BS_PUT", Pu),
      ("PUT_DELTA", -math.exp(-qd * T) * norm.cdf(-d1)), ("COLLAR_K_CALL", kc), ("VALOR_BONOS", V0),
      ("DURACION_MOD", Dm), ("CONVEXIDAD", Cv), ("CAMBIO_SHOCK_REAL", val(shock) / V0 - 1)]

# =============================== D6 ===============================
p6 = leer(D + "parametros_D6.csv")[0].iloc[0]
inicio6 = pd.Timestamp(p6.inicio.strip()); fin = pd.Timestamp(p6.fin_estimacion.strip())
a6 = float(p6.alfa); v6 = int(float(p6.ventana)); lam6 = float(p6["lambda"]); a4 = float(p6.garch_alfa_d4); b4 = float(p6.garch_beta_d4)
s6 = SER[SER.index >= inicio6]; U6 = s6.index.values; r6 = s6.rt.values; rm6 = s6.rm.values
lineas = open(D + "tbill_3m.csv", encoding="utf-8-sig").read().split("\n")
if lineas[-1] == "": lineas = lineas[:-1]
filas_tb = len(lineas) - 1
tb = pd.read_csv(D + "tbill_3m.csv", dtype=str, keep_default_na=False, encoding="utf-8-sig")
ft = tb.iloc[:, 0].str.strip(); vt = pd.to_numeric(tb.iloc[:, 1].str.strip(), errors="coerce")
pp_ = ft.str.split("/", expand=True).astype(int)
dia_primero = (pp_[0] > 12).any()
fe = pd.to_datetime(pd.DataFrame({"year": pp_[2], "month": pp_[0] if not dia_primero else pp_[1], "day": pp_[1] if not dia_primero else pp_[0]}))
vt = np.where(vt > 25, vt / 100, vt)
tbd = pd.DataFrame({"f": fe, "v": vt, "o": np.arange(len(fe))}).dropna().sort_values(["f", "o"])
falt = filas_tb - len(tbd); tbd = tbd[~tbd.f.duplicated(keep="last")]
i = np.searchsorted(tbd.f.values, U6, side="right") - 1
rf_pct = np.where(i >= 0, tbd.v.values[np.maximum(i, 0)], tbd.v.values[0]); rf = rf_pct / 252 if MODO == "tbill_sin_div100" else rf_pct / 100 / 252
e6 = r6 - rf; em6 = rm6 - rf; IS = U6 <= fin.to_datetime64(); n6 = int(IS.sum())
eI = e6[IS]; emI = em6[IS]; rI = r6[IS]
Lg = int(math.floor(4 * (n6 / 100) ** (2 / 9))); eb = eI.mean()
dm = eI - eb; gam = [np.sum(dm[j:] * dm[:n6 - j]) / n6 for j in range(Lg + 1)]
Vnw = gam[0] + 2 * sum((1 - j / (Lg + 1)) * gam[j] for j in range(1, Lg + 1))
X = np.column_stack([np.ones(n6), emI]); XtXi = np.linalg.inv(X.T @ X); b = XtXi @ X.T @ eI; uu6 = eI - X @ b
se_cl = np.sqrt(np.diag(XtXi * (uu6 @ uu6) / (n6 - 2)))
Xu = X * uu6[:, None]; Sm = Xu.T @ Xu
for j in range(1, Lg + 1):
    G = Xu[j:].T @ Xu[:n6 - j]; Sm += (1 - j / (Lg + 1)) * (G + G.T)
se_nw = np.sqrt(np.diag(XtXi @ Sm @ XtXi))
s0 = rI.var(ddof=1)


def sig2(a, bb, x):
    out = np.empty(len(x)); out[0] = s0; omg = (1 - a - bb) * s0
    for t in range(1, len(x)): out[t] = omg + a * x[t - 1] ** 2 + bb * out[t - 1]
    return out


ll = lambda h, x: -0.5 * np.sum(np.log(2 * np.pi) + np.log(h) + x ** 2 / h)
bst = (-np.inf, None, None)
for ka in range(1, 31):
    for kb in range(50, 99):
        if ka + kb >= 99.5: continue
        l_ = ll(sig2(ka / 100, kb / 100, rI), rI)
        if l_ > bst[0]: bst = (l_, ka / 100, kb / 100)
LL, gA, gB = bst
hrm = np.empty(n6); hrm[0] = s0
for t in range(1, n6): hrm[t] = lam6 * hrm[t - 1] + (1 - lam6) * rI[t - 1] ** 2
N6 = len(r6); hg = np.empty(N6 + 1); hg[0] = s0; omg = (1 - gA - gB) * s0; he = np.empty(N6 + 1); he[0] = s0
for t in range(1, N6 + 1):
    hg[t] = omg + gA * r6[t - 1] ** 2 + gB * hg[t - 1]; he[t] = lam6 * he[t - 1] + (1 - lam6) * r6[t - 1] ** 2
oos = np.where(~IS)[0]
hh_ = np.array([r6[max(0, t - v6):t].var(ddof=1) for t in oos]); ro = r6[oos]
ql = lambda h: float(np.mean(np.log(h) + ro ** 2 / h))
Q = [ql(hh_), ql(he[oos]), ql(hg[oos])]
if MODO == "lookahead":                                 # error: el pronóstico de t usa r_t
    Q = [ql(np.array([r6[max(0, t - v6 + 1):t + 1].var(ddof=1) for t in oos])), ql(he[oos + 1]), ql(hg[oos + 1])]
z6 = norm.ppf(a6); Ig = (-ro > z6 * np.sqrt(hg[oos])).astype(int)
Ih = (-ro > z6 * np.sqrt(hh_)).astype(int); Ie = (-ro > z6 * np.sqrt(he[oos])).astype(int)
d6x = {"N_IS": n6, "MEDIA_EXCESO": eb, "NW_LAGS": Lg, "BETA": b[1], "T_ALFA_CLASICO": b[0] / se_cl[0],
       "T_BETA_NW": b[1] / se_nw[1], "GARCH_PERSISTENCIA": gA + gB, "GARCH_VIDA_MEDIA": math.log(0.5) / math.log(gA + gB),
       "GARCH_LOGVER": LL, "LOGVER_D4": ll(sig2(a4, b4, rI), rI), "LOGVER_RM": ll(hrm, rI), "N_OOS": len(oos),
       "INCUMPL_GARCH_OOS": int(Ig.sum()), "KUPIEC_PVALOR_GARCH_OOS": chi2.sf(kup(Ig, a6), 1),
       "INCUMPL_HIST_OOS": int(Ih.sum()), "KUPIEC_PVALOR_HIST_OOS": chi2.sf(kup(Ih, a6), 1),
       "INCUMPL_EWMA_OOS": int(Ie.sum()), "KUPIEC_PVALOR_EWMA_OOS": chi2.sf(kup(Ie, a6), 1),
       "VOL_GARCH_SIGUIENTE": math.sqrt(252 * hg[N6]), "FILAS_TBILL": filas_tb, "TBILL_FALTANTES": falt,
       "DIAS_FONDO_SIN_TBILL": int((~np.isin(U6, tbd.f.values)).sum()), "RF_PROMEDIO_PCT": float(rf_pct[IS].mean()),
       "FECHA_FIN_PANEL": str(pd.Timestamp(U6[-1]).date())}
D6 = [("T_CLASICO", eb / (eI.std(ddof=1) / math.sqrt(n6))), ("T_NW", eb / math.sqrt(Vnw / n6)),
      ("ALFA_ANUAL", 252 * b[0]), ("T_ALFA_NW", b[0] / se_nw[0]), ("GARCH_ALFA", gA), ("GARCH_BETA", gB),
      ("QLIKE_HIST", Q[0]), ("QLIKE_EWMA", Q[1]), ("QLIKE_GARCH", Q[2]), ("MEJOR_MODELO", int(np.argmin(Q)) + 1)]

res = D4 + D5 + D6
pd.DataFrame(res, columns=["metrica", "valor"]).to_csv(os.path.join(OUT, "resultados_E3.csv"), index=False, float_format="%.15g")
ext = list({**d4x, **d5x, **d6x}.items())
pd.DataFrame(ext, columns=["metrica", "valor"]).to_csv(os.path.join(OUT, "extras_E3.csv"), index=False, float_format="%.15g")
for k_, v_ in res: print(f"{k_:20s} {v_}")
print("---- extras"); [print(f"{k_:26s} {v_}") for k_, v_ in ext]
print("tiempo", round(time.time() - t0, 1), "s")
if os.environ.get("GUARDAR_SERIES"):
    SER.to_csv(os.path.join(OUT, "series_ref.csv"), index_label="fecha", float_format="%.17g")
