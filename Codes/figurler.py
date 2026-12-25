"""Figures 1-3 and S1-S3 from the aggregated figure data in "R_Data ve Python Data/figur_verileri".

Run from the project folder: python Codes/figurler.py
Every number on a figure comes from those files; every word comes from etiketler.json.
"""
import sys
import textwrap
from pathlib import Path

import numpy as np
import pandas as pd

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent))
from figur_stili import *
import matplotlib.pyplot as plt
from matplotlib.backends.backend_agg import RendererAgg

VERI = KOK / "R_Data ve Python Data" / "figur_verileri"


def oku(ad):
    return pd.read_csv(VERI / f"{ad}.csv")


def esas_tahmin():
    d = oku("fig2_primary")
    return float(d.loc[d.contrast == "no_minus_yes", "diff_pp"].iloc[0])


def kucuk_hucre_denetimi():
    p = oku("fig2_points")
    assert (p.n >= 50).all() and (p.olay >= 50).all() and ((p.n - p.olay) >= 50).all()
    r = oku("figS_binned_residuals")
    assert (r.olay >= 50).all() and ((r.n - r.olay) >= 50).all()
    d = oku("fig1_distribution")
    assert (d.n >= 50).all()
    b = oku("figS_barriers")
    g = b[~b.suppressed]
    assert (g.olay >= 20).all() and ((g.n - g.olay) >= 20).all()
    bayrak = (g.olay < 50) | ((g.n - g.olay) < 50)
    assert (bayrak == g.flag_20_49).all()


def figur1():
    d = oku("fig1_distribution")
    pr = oku("fig1_profiles").set_index("group")
    kt = oku("fig1_contrasts").set_index("contrast")
    sira = ["less_than_weekly_or_never", "1_3_per_week", "4_6_per_week", "once_daily_or_more"]
    renk = dict(zip(sira, SIKLIK))
    fig = plt.figure(figsize=(TAM_GENISLIK, 3.9))
    yazi_basi, yazi_ucu, isaret_yeri, sag = 0.1, 0.215, 0.114, 3.84
    kalin = FontProperties(family=AILE, weight="semibold", size=KUCUK)
    cizici = RendererAgg(10, 10, DPI)
    bulusma_yazisi = max(cizici.get_text_width_height_descent(ET["meet"][f"{b}_short"], kalin, ismath=False)[0]
                         for b in ("yes", "no")) / DPI
    sol = yazi_basi + bulusma_yazisi + yazi_ucu + 0.01
    gen = sag - sol
    sutun = -(sol - yazi_basi) / gen
    ax = eksen(fig, sol, 0.66, gen, 2.98)
    satirlar = []
    y = 0.0
    for yemek in ("fruit", "vegetables"):
        satirlar.append(("yemek", yemek, y - 1.2))
        for yasam in ("shared", "alone"):
            satirlar.append(("yasam", yasam, y - 0.52))
            for bulusma in ("yes", "no"):
                satirlar.append(("cubuk", (yemek, yasam, bulusma), y))
                y += 0.8
            y += 0.68
        y += 0.95
    xt = blended_transform_factory(ax.transAxes, ax.transData)
    son_cubuk = None
    for tur, anahtar, yy in satirlar:
        if tur == "yemek":
            ortali_yazi(ax, sutun, yy, ET["food"][anahtar], transform=xt, fontweight="bold", fontsize=YAZI, ha="left")
        elif tur == "yasam":
            ortali_yazi(ax, sutun, yy, ET["living"][anahtar], transform=xt, color=IKINCIL, ha="left")
        else:
            yemek, yasam, bulusma = anahtar
            g = d[(d.food == yemek) & (d.profile == f"{yasam}_{bulusma}")].set_index("frequency").pct
            sol = 0.0
            for f in ("4_6_per_week", "1_3_per_week", "less_than_weekly_or_never"):
                ax.barh(yy, -g[f], left=sol, height=0.6, color=renk[f], edgecolor="white", linewidth=0.5)
                if f == "less_than_weekly_or_never":
                    ax.barh(yy, -g[f], left=sol, height=0.6, fill=False, edgecolor=koyult(renk[f], 0.45),
                            linewidth=0.45, zorder=3)
                sol -= g[f]
            gunluk = g["once_daily_or_more"]
            ax.barh(yy, gunluk, left=0, height=0.6, color=renk["once_daily_or_more"], edgecolor="white",
                    linewidth=0.5)
            ortali_yazi(ax, gunluk - 1.6, yy, sayi(gunluk, 1), color="white", ha="right", fontweight="semibold")
            ortali_yazi(ax, -yazi_ucu / gen, yy, ET["meet"][f"{bulusma}_short"], transform=xt,
                        color=yazi_rengi(BULUSMA[bulusma]), ha="right", fontweight="semibold")
            m = YASAM[yasam]
            ax.plot([-isaret_yeri / gen], [yy], transform=xt, ls="none", marker=m["marker"], ms=5.0 if m["dolu"] else 4.6,
                    mfc=BULUSMA[bulusma] if m["dolu"] else "white", mec="white" if m["dolu"] else BULUSMA[bulusma],
                    mew=0.6 if m["dolu"] else 1.3, clip_on=False)
            son_cubuk = (yy, g)
    ilk = satirlar[2][2]
    ax.axvline(0, color=MUREKKEP, lw=0.9, zorder=3)
    ortali_yazi(ax, -1.5, satirlar[0][2], "← " + ET["frequency_not_daily"], color=IKINCIL, ha="right")
    ortali_yazi(ax, 1.5, satirlar[0][2], ET["frequency_daily"] + " →", color=IKINCIL, ha="left")
    yy, g = son_cubuk
    merkez = {"less_than_weekly_or_never": -(g["4_6_per_week"] + g["1_3_per_week"] + g["less_than_weekly_or_never"] / 2),
              "1_3_per_week": -(g["4_6_per_week"] + g["1_3_per_week"] / 2),
              "4_6_per_week": -g["4_6_per_week"] / 2,
              "once_daily_or_more": g["once_daily_or_more"] / 2}
    yer = {"less_than_weekly_or_never": -73, "1_3_per_week": -40, "4_6_per_week": -12, "once_daily_or_more": 16}
    for f in sira:
        ax.plot([merkez[f], merkez[f], yer[f]], [yy + 0.31, yy + 0.62, yy + 0.9], color=IKINCIL, lw=0.55,
                clip_on=False, zorder=1)
        ax.text(yer[f], yy + 1.95, ET["frequency4_fig"][f], fontsize=KUCUK, ha="center", va="baseline",
                color=MUREKKEP, linespacing=1.05)
    cubuklar = d.pivot_table(index=["food", "profile"], columns="frequency", values="pct")
    en_uzun_sol = cubuklar[["4_6_per_week", "1_3_per_week", "less_than_weekly_or_never"]].sum(axis=1).max()
    en_uzun_sag = cubuklar["once_daily_or_more"].max()
    ax.set_xlim(-(np.ceil(en_uzun_sol) + 2), np.ceil(en_uzun_sag) + 3)
    ax.set_ylim(yy + 0.5, satirlar[0][2] - 0.45)
    ax.axis("off")
    panel_harfi(ax, "a", x=sutun, y=1.0)

    bx = eksen(fig, 4.72, 0.66, 2.48, 2.98)
    izgara(bx)
    konum = {"shared": 0.0, "alone": 1.25}
    for yasam, x in konum.items():
        m = YASAM[yasam]
        evet, hayir = pr.loc[f"{yasam}_yes"], pr.loc[f"{yasam}_no"]
        bx.plot([x, x], [hayir.pct, evet.pct], color=IKINCIL, lw=0.55, ls=(0, (1, 1.4)), zorder=1)
        for r, bulusma in ((evet, "yes"), (hayir, "no")):
            bx.plot([x, x], [r.lo, r.hi], color=BULUSMA[bulusma], lw=2.2, alpha=0.45, zorder=2,
                    solid_capstyle="butt")
            isaret_ciz(bx, [x], [r.pct], BULUSMA[bulusma], marker=m["marker"], dolu=m["dolu"], boy=6.6, z=5)
        k = kt.loc[f"{yasam}_no_minus_{yasam}_yes"]
        bx.text(x + 0.1, (evet.pct + hayir.pct) / 2, ET["annot"]["points"].format(sayi(k.diff_pp, 1)) + "\n("
                + aralik(k.lo, k.hi, 1) + ")", color=koyult(FARK, 0.1), fontsize=KUCUK, va="center", ha="left",
                linespacing=1.2)
    bx.set_xticks(list(konum.values()))
    bx.set_xticklabels([textwrap.fill(ET["living"][k], 12) for k in konum])
    bx.tick_params(axis="x", length=0)
    bx.set_xlim(-0.3, 2.25)
    bx.set_ylim(18, 46)
    bx.set_yticks(range(20, 46, 5))
    bx.yaxis.set_major_formatter(eksen_bicimleyici(0))
    bx.set_ylabel(ET["axis"]["pct_both"])
    panel_harfi(bx, "b", x=-0.25, y=1.0)
    return kaydet(fig, "siklik")


def egri_ucunu_gizle(ax):
    """A curve that ends beside a dot of its own color is shortened, by the least amount needed, until both corners
    of its cut end lie under the dot and its white edge."""
    pt = ax.figure.dpi / 72
    noktalar = [c for c in ax.collections if c.get_offsets().shape[0] and len(c.get_sizes())]

    def koseler(a, b, yari):
        t = (b - a) / np.hypot(*(b - a))
        n = np.array([-t[1], t[0]])
        return a + yari * n, a - yari * n

    for cizgi in ax.lines:
        xy = cizgi.get_xydata()
        if len(xy) < 10:
            continue
        renk = np.array(matplotlib.colors.to_rgba(cizgi.get_color()))
        yari = cizgi.get_linewidth() * pt / 2
        for son in (False, True):
            yol = xy[::-1] if son else xy
            ekran = ax.transData.transform(yol)
            for c in noktalar:
                if not np.allclose(c.get_facecolor()[0], renk, atol=0.01):
                    continue
                merkez = ax.transData.transform(c.get_offsets())
                boy = np.resize(c.get_sizes(), len(merkez))
                kenar = np.resize(c.get_linewidths(), len(merkez))
                for m, s, w in zip(merkez, boy, kenar):
                    r = (np.sqrt(s) + w) * pt / 2
                    if np.hypot(*(ekran[0] - m)) > r + yari:
                        continue
                    ince = np.vstack([np.linspace(ekran[i], ekran[i + 1], 40, endpoint=False) for i in range(8)])
                    pay = [max(np.hypot(*(k - m)) for k in koseler(ince[q], ince[q + 1], yari))
                           for q in range(len(ince) - 1)]
                    if pay[0] <= r:
                        break
                    uygun = [q for q, d in enumerate(pay) if d <= r]
                    if not uygun:
                        raise RuntimeError("a curve end cannot be hidden under its dot")
                    q = uygun[0]
                    bas = ax.transData.inverted().transform(ince[q])
                    yeni = np.vstack([bas, yol[q // 40 + 1:]])
                    xy = yeni[::-1] if son else yeni
                    cizgi.set_data(xy[:, 0], xy[:, 1])
                    break


def figur2():
    egri = oku("fig2_curves")
    nokta = oku("fig2_points")
    serit = oku("fig2_strip")
    esas = esas_tahmin()
    fig = plt.figure(figsize=(TAM_GENISLIK, 5.75))
    yoksul = np.log2(0.6)
    sol = {"age": 0.62, "income": 4.33}
    gen = 2.82
    for v in ("age", "income"):
        ust = eksen(fig, sol[v], 3.1, gen, 2.4)
        alt = eksen(fig, sol[v], 0.52, gen, 2.02)
        if v == "income":
            for a in (ust, alt):
                a.axvspan(np.log2(0.2), yoksul, color=YOKSUL_ZEMIN, lw=0, zorder=0)
                a.axvline(yoksul, color=IKINCIL, lw=0.7, ls=(0, (1, 1.6)), zorder=1)
        ham = egri[(egri.variable == v) & (egri.curve == "unadjusted")]
        for s in ("meeting", "no_meeting"):
            e = ham[ham.seri == s].sort_values("x")
            ust.fill_between(e.x, e.lo, e.hi, color=BULUSMA[s], alpha=0.16, lw=0, zorder=2)
            ust.plot(e.x, e.pct, color=BULUSMA[s], lw=CIZGI, solid_capstyle="butt", zorder=3)
        for g in ("yes", "no"):
            n = nokta[(nokta.variable == v) & (nokta.grup == g)]
            ust.scatter(n.x, n.pct, s=n.n / 8.5, color=BULUSMA[g], edgecolor="white", linewidth=0.55, zorder=4)
        for k, g in enumerate(("yes", "no")):
            r = serit[(serit.variable == v) & (serit.group == g)].iloc[0]
            q = np.log2 if v == "income" else (lambda z: z)
            yy = -4.4 - 4.6 * k
            ust.plot([q(r.p10), q(r.p90)], [yy, yy], color=BULUSMA[g], lw=3.6, alpha=0.32, solid_capstyle="butt",
                     zorder=3)
            ust.plot([q(r.p25), q(r.p75)], [yy, yy], color=BULUSMA[g], lw=3.6, solid_capstyle="butt", zorder=3)
            ust.plot([q(r.p50)], [yy], marker="|", ms=6.8, mew=1.8, color="white", zorder=4)
        ust.set_ylim(-12, 67)
        ust.set_yticks(range(0, 61, 10))
        ust.yaxis.set_major_formatter(eksen_bicimleyici(0))
        izgara(ust)
        d = egri[(egri.variable == v) & (egri.curve == "adjusted") & (egri.seri == "difference")].sort_values("x")
        alt.axhline(0, color=IKINCIL, lw=0.75, zorder=1)
        alt.axhline(esas, color=koyult(FARK, 0.1), lw=0.9, ls=(0, (4, 2.5)), zorder=2)
        alt.fill_between(d.x, d.lo, d.hi, color=FARK, alpha=0.2, lw=0, zorder=2)
        alt.plot(d.x, d.pct, color=FARK, lw=CIZGI, solid_capstyle="butt", zorder=3)
        alt.set_ylim(-36, 8)
        alt.set_yticks(range(-30, 1, 10))
        alt.yaxis.set_major_formatter(eksen_bicimleyici(0))
        izgara(alt)
        if v == "age":
            for a in (ust, alt):
                a.set_xlim(64.2, 91.8)
                a.set_xticks(range(65, 91, 5))
                a.xaxis.set_major_formatter(eksen_bicimleyici(0))
            ust.set_ylabel(ET["axis"]["pct_both"])
            ust.yaxis.set_label_coords(-0.1, 0.6)
            ust.text(84.5, 50.5, ET["meet"]["yes"], color=yazi_rengi(BULUSAN), fontweight="semibold",
                     ha="right", va="bottom")
            ust.text(84.5, 10.15, ET["meet"]["no"], color=yazi_rengi(BULUSMAYAN), fontweight="semibold",
                     ha="right", va="top")
            alt.set_ylabel(ET["axis"]["diff"])
            alt.yaxis.set_label_coords(-0.1, 0.5)
            alt.text(65.0, 1.2, ET["annot"]["zero"], color=IKINCIL, fontsize=KUCUK, va="bottom")
            alt.text(76.0, esas - 1.3, ET["annot"]["primary_estimate"].format(sayi(esas, 1)),
                     color=koyult(FARK, 0.15), fontsize=KUCUK, va="top")
            alt.set_xlabel(ET["axis"]["age"])
        else:
            for a in (ust, alt):
                gelir_ekseni(a)
                a.set_xlim(np.log2(0.27), np.log2(4.5))
            alt.set_xlabel(ET["axis"]["income"])
            ust.text(yoksul + 0.07, 63.6, ET["annot"]["poverty_line"], color=IKINCIL, fontsize=KUCUK, va="center",
                     ha="left", zorder=6)
        harf = {"age": ("a", "c"), "income": ("b", "d")}[v]
        panel_harfi(ust, harf[0], x=-0.16 if v == "age" else -0.1, y=1.0)
        panel_harfi(alt, harf[1], x=-0.16 if v == "age" else -0.1, y=1.0)
        egri_ucunu_gizle(ust)
    return kaydet(fig, "egriler")


def figur3():
    ad = oku("fig3_steps")
    ad = ad[ad.variant == "main"].set_index("step")
    bl = oku("fig3_blocks").set_index("block").rename(index={"meeting": "meet"})
    fig = plt.figure(figsize=(TAM_GENISLIK, 3.05))
    ax = eksen(fig, 1.68, 0.55, 1.95, 2.25)
    adimlar = list(ADIM_BLOK)
    yy = np.arange(len(adimlar))
    renkler = [MUREKKEP if ADIM_BLOK[a] is None else BLOK[ADIM_BLOK[a]] for a in adimlar]
    tahmin = [ad.loc[a, "diff_pp"] for a in adimlar]
    ax.plot(tahmin, yy, color=IKINCIL, lw=0.8, ls=(0, (2, 1.6)), zorder=2)
    for y, a, r in zip(yy, adimlar, renkler):
        s = ad.loc[a]
        ax.plot([s.lo, s.hi], [y, y], color=r, lw=2.4, alpha=0.5, solid_capstyle="butt", zorder=3)
        isaret_ciz(ax, [s.diff_pp], [y], r, boy=7.2, z=5)
        ortali_yazi(ax, s.hi + 0.5, y, sayi(s.diff_pp, 1), ha="left", color=MUREKKEP)
    satir_adlari(ax, yy, [ET["steps"][a] for a in adimlar], renkler=[yazi_rengi(r) for r in renkler],
                 kalinliklar=["semibold"] * len(adimlar))
    ax.axvline(0, color=IKINCIL, lw=0.75, zorder=1)
    ax.set_xlim(-20.5, 1.5)
    ax.set_xticks(range(-20, 1, 5))
    ax.xaxis.set_major_formatter(eksen_bicimleyici(0))
    ax.set_ylim(len(adimlar) + 0.62, -0.6)
    ax.set_xlabel(ET["axis"]["diff"])
    izgara(ax, "x")
    dg = ad.loc["change_last_minus_unadjusted"]
    y0 = len(adimlar) - 0.32
    ax.annotate("", xy=(tahmin[-1], y0), xytext=(tahmin[0], y0),
                arrowprops=dict(arrowstyle="-|>", color=koyult(FARK, 0.1), lw=1.0, shrinkA=0, shrinkB=0,
                                mutation_scale=7))
    ax.text((tahmin[0] + tahmin[-1]) / 2, y0 + 0.16, ET["annot"]["points"].format(sayi(dg.diff_pp, 1)) + " ("
            + aralik(dg.lo, dg.hi, 1) + ")", color=koyult(FARK, 0.1), fontsize=KUCUK, ha="center", va="top",
            bbox=dict(boxstyle="square,pad=0.12", fc="white", ec="none"), zorder=6)
    panel_harfi(ax, "a", x=-0.78, y=1.0)

    bx = eksen(fig, 5.22, 0.55, 1.95, 2.25)
    bloklar = list(BLOK)
    yb = np.arange(len(bloklar))
    for y, b in zip(yb, bloklar):
        r = bl.loc[b]
        bx.plot([r.r2_last, r.r2_first], [y, y], color=BLOK[b], lw=2.6, alpha=0.4, solid_capstyle="butt",
                zorder=2)
        isaret_ciz(bx, [r.r2_last], [y], BLOK[b], dolu=False, boy=7.4, z=5)
        ust_uste = abs(r.r2_first - r.r2_last) < 0.12
        isaret_ciz(bx, [r.r2_first], [y], BLOK[b], boy=3.6 if ust_uste else 7.0, z=6)
    tam = bl["r2_full"].iloc[0]
    alt_sinir = len(bloklar) - 0.05
    bx.vlines(tam, -0.5, alt_sinir, color=IKINCIL, lw=0.8, linestyles=[(0, (3, 2))], zorder=1)
    ortali_yazi(bx, tam - 0.12, len(bloklar) - 0.27, ET["annot"]["all_blocks"].format(sayi(tam, 2)), color=IKINCIL,
                ha="right", bbox=dict(boxstyle="square,pad=0.12", fc="white", ec="none"), zorder=6)
    bx.vlines(0, -0.5, alt_sinir, color=IKINCIL, lw=0.75, zorder=1)
    for x0, dolu, anahtar in ((0.2, True, "first"), (3.05, False, "last")):
        isaret_ciz(bx, [x0], [-0.9], IKINCIL, dolu=dolu, boy=6.4 if dolu else 6.8, z=6)
        ortali_yazi(bx, x0 + 0.27, -0.9, ET["position"][anahtar], color=IKINCIL, ha="left")
    satir_adlari(bx, yb, [ET["blocks"][b] for b in bloklar], renkler=[yazi_rengi(BLOK[b]) for b in bloklar],
                 kalinliklar=["semibold"] * len(bloklar))
    bx.set_xlim(-0.35, 6.6)
    bx.set_xticks(range(0, 7, 1))
    bx.xaxis.set_major_formatter(eksen_bicimleyici(0))
    bx.set_ylim(len(bloklar) + 0.1, -1.35)
    bx.set_xlabel(ET["axis"]["d2"])
    bx.vlines(range(0, 7, 1), -0.5, alt_sinir, color=IZGARA, lw=0.6, zorder=0.5)
    panel_harfi(bx, "b", x=-0.78, y=1.0)
    return kaydet(fig, "bloklar")


def figur_artiklar():
    r = oku("figS_binned_residuals")
    fig = plt.figure(figsize=(TAM_GENISLIK, 2.75))
    for i, v in enumerate(("age", "income")):
        ax = eksen(fig, 0.62 + i * 3.62, 0.55, 2.95, 1.92)
        g = r[r.variable == v].sort_values("x")
        ax.vlines(g.x, -g.band, g.band, color=acilt(FARK, 0.72), lw=4.2, zorder=1)
        ax.axhline(0, color=IKINCIL, lw=0.75, zorder=2)
        disari = g.mean_residual.abs() > g.band
        ax.scatter(g.x[~disari], g.mean_residual[~disari], s=g.n[~disari] / 9, color=FARK, edgecolor="white",
                   linewidth=0.55, zorder=4)
        ax.scatter(g.x[disari], g.mean_residual[disari], s=g.n[disari] / 9, color=FARK, edgecolor=MUREKKEP,
                   linewidth=1.0, zorder=4)
        ax.set_ylim(-10.5, 10.5)
        ax.set_yticks(range(-10, 11, 5))
        ax.yaxis.set_major_formatter(eksen_bicimleyici(0))
        izgara(ax)
        if v == "age":
            ax.set_xlim(64.2, 91.8)
            ax.set_xticks(range(65, 91, 5))
            ax.xaxis.set_major_formatter(eksen_bicimleyici(0))
            ax.set_xlabel(ET["axis"]["age"])
            ax.set_ylabel(ET["axis"]["binned_residual"])
        else:
            gelir_ekseni(ax)
            ax.set_xlim(np.log2(0.27), np.log2(4.5))
            ax.set_xlabel(ET["axis"]["income"])
        panel_harfi(ax, "ab"[i], x=-0.16, y=1.03)
    return kaydet(fig, "artiklar")


def figur_alti_madde():
    d = oku("figS_six_items").set_index("item")
    fig = plt.figure(figsize=(TAM_GENISLIK, 2.9))
    ax = eksen(fig, 2.32, 0.55, 3.1, 1.98)
    cx = eksen(fig, 5.72, 0.55, 1.45, 1.98)
    maddeler = list(d.index)
    yy = np.arange(len(maddeler))
    for y, m in zip(yy, maddeler):
        s = d.loc[m]
        if m == "FY050":
            for a in (ax, cx):
                a.axhspan(y - 0.42, y + 0.42, color=acilt(FARK, 0.88), lw=0, zorder=0)
        ax.plot([s.lo, s.hi], [y, y], color=FARK, lw=2.4, alpha=0.5, solid_capstyle="butt", zorder=3)
        isaret_ciz(ax, [s.diff_pp], [y], FARK, boy=7.0, z=5)
        cx.barh(y, s.pct_no, height=0.5, color=BULUSMAYAN, zorder=2)
        zemin = acilt(FARK, 0.88) if m == "FY050" else "white"
        ortali_yazi(cx, s.pct_no + 3, y, sayi(s.pct_no, 1), ha="left", color=MUREKKEP, clip_on=False, zorder=4,
                    bbox=dict(boxstyle="square,pad=0.08", fc=zemin, ec="none"))
    satir_adlari(ax, yy, [ET["items"][m] for m in maddeler],
                 kalinliklar=["semibold" if m == "FY050" else "normal" for m in maddeler])
    for a in (ax, cx):
        a.tick_params(axis="y", length=0)
        a.set_ylim(len(maddeler) - 0.5, -0.6)
    ax.axvline(0, color=IKINCIL, lw=0.75, zorder=1)
    ax.set_xlim(-20, 3)
    ax.set_xticks(range(-20, 1, 5))
    ax.xaxis.set_major_formatter(eksen_bicimleyici(0))
    ax.set_xlabel(ET["axis"]["diff"])
    izgara(ax, "x")
    cx.set_yticks([])
    cx.set_xlim(-4, 124)
    cx.set_xticks([0, 50, 100])
    cx.xaxis.set_major_formatter(eksen_bicimleyici(0))
    cx.set_xlabel(ET["axis"]["pct_lacking"])
    izgara(cx, "x")
    panel_harfi(ax, "a", x=-0.7, y=1.05)
    panel_harfi(cx, "b", x=-0.1, y=1.05)
    return kaydet(fig, "alti_madde")


def figur_engeller():
    b = oku("figS_barriers")
    anahtar = {"walking_any_difficulty": "walk_any", "walking_major_difficulty": "walk_major", "homebound": "homebound",
               "activity_limitation": "limited", "difficulty_making_ends_meet": "strain",
               "cannot_afford_protein_meal": "meal"}
    nedenler = {"yes": "yes", "no_financial": "financial", "no_other": "other"}
    kaydir = {"yes": -0.24, "no_financial": 0.0, "no_other": 0.24}
    engeller = list(anahtar)
    fig = plt.figure(figsize=(TAM_GENISLIK, 3.48))
    for i, alt in enumerate(("all", "below")):
        ax = eksen(fig, 2.2 + i * 2.62, 0.62, 2.26, 2.2)
        izgara(ax, "x")
        for y, e in enumerate(engeller):
            for kod, ad in nedenler.items():
                s = b[(b.subset == alt) & (b.barrier == e) & (b.reason == kod)].iloc[0]
                yy = y + kaydir[kod]
                if s.suppressed:
                    satir = b[(b.subset == alt) & (b.barrier == e)]
                    gizli = satir[satir.suppressed & (satir.reason != "yes")]
                    ust = satir[~satir.suppressed].hi.max()
                    if len(gizli) == 2:
                        if kod == "no_financial":
                            ortali_yazi(ax, ust + 4, y + (kaydir["no_financial"] + kaydir["no_other"]) / 2,
                                        ET["annot"]["not_shown_both"], color=IKINCIL, ha="left",
                                        bbox=dict(boxstyle="square,pad=0.15", fc="white", ec="none"), zorder=6)
                    else:
                        ortali_yazi(ax, ust + 4, yy, ET["annot"]["not_shown"], color=IKINCIL, ha="left",
                                    bbox=dict(boxstyle="square,pad=0.15", fc="white", ec="none"), zorder=6)
                    continue
                ax.plot([s.lo, s.hi], [yy, yy], color=BULUSMA[ad], lw=1.6, alpha=0.55, solid_capstyle="butt",
                        zorder=3)
                isaret_ciz(ax, [s.pct], [yy], BULUSMA[ad], boy=5.4, z=5, **NEDEN_ISARET[ad])
                if s.flag_20_49:
                    hancer(ax, s.pct, yy)
        if i == 0:
            satir_adlari(ax, range(len(engeller)), [ET["barriers_fig"][anahtar[e]] for e in engeller])
        else:
            ax.set_yticks(range(len(engeller)))
            ax.set_yticklabels([])
            ax.tick_params(axis="y", length=0)
        ax.set_xlim(-3, 100)
        ax.set_xticks(range(0, 101, 20))
        ax.xaxis.set_major_formatter(eksen_bicimleyici(0))
        ax.set_ylim(len(engeller) - 0.5, -0.5)
        ax.set_xlabel(ET["axis"]["with_barrier"])
        panel_harfi(ax, "ab"[i], x=-0.86 if i == 0 else -0.06, y=1.035, ad=ET["panel"][alt])
    kx = eksen(fig, 2.2, 3.16, 4.88, 0.22)
    kx.set_xlim(0, 1)
    kx.set_ylim(0, 1)
    kx.axis("off")
    for x0, (kod, ad) in zip((0.0, 0.33, 0.68), nedenler.items()):
        isaret_ciz(kx, [x0 + 0.012], [0.5], BULUSMA[ad], boy=5.4, **NEDEN_ISARET[ad])
        ortali_yazi(kx, x0 + 0.035, 0.5, ET["reason_key"][ad], ha="left", color=yazi_rengi(BULUSMA[ad]),
                    fontweight="semibold")
    return kaydet(fig, "engeller")


def main(secim=()):
    cizenler = {"siklik": figur1, "egriler": figur2, "bloklar": figur3, "artiklar": figur_artiklar,
                "alti_madde": figur_alti_madde, "engeller": figur_engeller}
    numara = {k: v.replace("Figure", "").strip() for k, v in SIRA["figurler"].items()}
    sekiller = dict(sorted(((numara[k], f) for k, f in cizenler.items()), key=lambda x: (x[0].startswith("S"), x[0])))
    secim = {s.upper() for s in secim}
    if secim - set(sekiller):
        raise SystemExit("Unknown figure: " + ", ".join(sorted(secim - set(sekiller))))
    stil()
    kucuk_hucre_denetimi()
    dosyalar = []
    for anahtar, f in sekiller.items():
        if not secim or anahtar in secim:
            dosyalar += f()
    for d in dosyalar:
        print(d.relative_to(KOK))


if __name__ == "__main__":
    main(sys.argv[1:])
