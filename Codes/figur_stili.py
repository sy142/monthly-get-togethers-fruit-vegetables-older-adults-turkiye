"""Single style source for every figure: font, colors, sizes, category-color mapping and saving.

Font: FigurSans, static cuts of Mona Sans (SIL Open Font License 1.1) made by font_hazirla.py and kept in
Codes/fonts with the license. Colors: the two meeting groups are always aubergine and saffron, living
arrangement is carried by the marker (filled circle with others, open square alone), the six blocks have six
colors that stay apart under the three color-vision deficiencies and differ in lightness, so that they also
stay apart in grayscale, and frequency darkens from the rarest to
the most frequent category. Every panel with a numeric axis is framed on all four sides. Before saving, kayit_oncesi
levels vertical-axis numbers with their lines and checks that no mark is cut at a limit, that nothing touches the
frame and that no text runs off the figure.
"""
import io
import json
import warnings
from pathlib import Path

import numpy as np
import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib import font_manager
from matplotlib.axis import Axis
from matplotlib.collections import Collection, PathCollection
from matplotlib.font_manager import FontProperties
from matplotlib.lines import Line2D
from matplotlib.patches import Patch
from matplotlib.path import Path as YolCizgi
from matplotlib.spines import Spine
from matplotlib.text import Text
from matplotlib.textpath import TextPath
from matplotlib.transforms import Bbox, ScaledTranslation, blended_transform_factory, offset_copy
from PIL import Image

from sayi_bicim import sayi, aralik, eksen_bicimleyici

KOD = Path(__file__).resolve().parent
KOK = KOD.parent
FONTLAR = KOD / "fonts"
AILE = "FigurSans"

TAM_GENISLIK = 7.27
SUTUN_GENISLIGI = 5.46
DPI = 600

MUREKKEP = "#1F2328"
IKINCIL = "#5A6069"
IZGARA = "#E7E3DC"
YOKSUL_ZEMIN = "#F2EDE4"

BULUSAN = "#4B2991"
BULUSMAYAN = "#EBA000"
FARK = "#0F8B8D"
BULUSMA = {"yes": BULUSAN, "no": BULUSMAYAN, "meeting": BULUSAN, "no_meeting": BULUSMAYAN,
           "financial": BULUSMAYAN, "other": BULUSMAYAN}

BLOK = {
    "person": "#4D6CDD",
    "health": "#F84483",
    "hardship": "#7D4B37",
    "meal": "#AFC332",
    "living": "#19AEEB",
    "meet": BULUSAN,
}
ADIM_BLOK = {"unadjusted": None, "person": "person", "plus_health": "health", "plus_hardship": "hardship",
             "plus_meal": "meal", "plus_living": "living"}

SIKLIK = ["#FBEFB0", "#C5E07A", "#4FA65A", "#1B5E4A"]

YASAM = {"shared": dict(marker="o", dolu=True), "alone": dict(marker="s", dolu=False)}
NEDEN_ISARET = {"yes": dict(marker="o", dolu=True), "financial": dict(marker="D", dolu=True),
                "other": dict(marker="^", dolu=True)}

YAZI = 8.5
KUCUK = 8
PANEL = 9.5
CIZGI = 1.9
SATIR_ARALIGI = 1.25
INCE = 0.7

ET = json.loads((KOD / "etiketler.json").read_text(encoding="utf-8"))
SIRA = json.loads((KOD / "oge_sirasi.json").read_text(encoding="utf-8"))


def _rgb(h):
    return np.array([int(h[i:i + 2], 16) for i in (1, 3, 5)]) / 255


def _hex(r):
    return "#" + "".join(f"{int(round(v * 255)):02X}" for v in np.clip(r, 0, 1))


def acik_l(h):
    r = _rgb(h)
    r = np.where(r <= 0.04045, r / 12.92, ((r + 0.055) / 1.055) ** 2.4)
    y = 0.2126 * r[0] + 0.7152 * r[1] + 0.0722 * r[2]
    return 116 * (y ** (1 / 3) if y > 0.008856 else 7.787 * y + 16 / 116) - 16


def koyult(h, k):
    return _hex(_rgb(h) * (1 - k))


def acilt(h, k):
    r = _rgb(h)
    return _hex(r + (1 - r) * k)


def kontrast(h):
    r = _rgb(h)
    r = np.where(r <= 0.04045, r / 12.92, ((r + 0.055) / 1.055) ** 2.4)
    y = 0.2126 * r[0] + 0.7152 * r[1] + 0.0722 * r[2]
    return 1.05 / (y + 0.05)


def yazi_rengi(h):
    """Text in a category color stays readable on white: the color is darkened until its contrast ratio is at least 4.5:1."""
    k = 0.0
    while kontrast(koyult(h, k)) < 4.5 and k < 0.8:
        k += 0.02
    return koyult(h, k)


def stil():
    for f in sorted(FONTLAR.glob(f"{AILE}-*.ttf")):
        font_manager.fontManager.addfont(str(f))
    bulunan = font_manager.findfont(FontProperties(family=AILE), fallback_to_default=False)
    if FONTLAR.resolve() not in Path(bulunan).resolve().parents:
        raise RuntimeError(f"figure font not found: {bulunan}")
    warnings.filterwarnings("error", message=r".*[Gg]lyph.*missing.*")
    warnings.filterwarnings("error", message=r".*findfont.*")
    plt.rcParams.update({
        "font.family": AILE, "font.size": YAZI, "axes.labelsize": YAZI, "xtick.labelsize": KUCUK,
        "ytick.labelsize": KUCUK, "axes.edgecolor": IKINCIL, "axes.labelcolor": MUREKKEP,
        "xtick.color": IKINCIL, "ytick.color": IKINCIL, "xtick.labelcolor": MUREKKEP,
        "ytick.labelcolor": MUREKKEP, "text.color": MUREKKEP, "axes.linewidth": 0.6,
        "xtick.major.width": 0.6, "ytick.major.width": 0.6, "xtick.major.size": 2.6,
        "ytick.major.size": 2.6, "xtick.major.pad": 2.5, "ytick.major.pad": 2.5,
        "axes.unicode_minus": True, "pdf.fonttype": 42, "ps.fonttype": 42, "svg.fonttype": "none",
        "axes.spines.top": True, "axes.spines.right": True, "axes.titlesize": YAZI,
        "legend.frameon": False, "savefig.dpi": DPI, "figure.dpi": 150, "axes.axisbelow": True,
        "lines.solid_capstyle": "round",
    })


def panel_harfi(ax, harf, x=-0.1, y=1.02, ad=None):
    """Panel letter; with ad, a short panel name follows the letter on the same baseline."""
    metin = f"({harf})"
    ax.text(x, y, metin, transform=ax.transAxes, fontsize=PANEL, fontweight="bold",
            va="bottom" if ad is None else "baseline", ha="left", color=MUREKKEP)
    if ad is not None:
        genislik = TextPath((0, 0), metin, size=PANEL, prop=FontProperties(family=AILE, weight="bold")).get_extents().x1
        ax.text(x, y, ad, transform=offset_copy(ax.transAxes, fig=ax.figure, x=genislik + 0.4 * YAZI, y=0,
                                                 units="points"),
                fontsize=YAZI, va="baseline", ha="left", color=MUREKKEP)


def izgara(ax, eksen="y"):
    ax.grid(axis=eksen, color=IZGARA, lw=0.6)
    ax.set_axisbelow(True)


def isaret_ciz(ax, x, y, renk, marker="o", dolu=True, boy=5.5, z=4):
    if dolu:
        ax.plot(x, y, ls="none", marker=marker, ms=boy, mfc=renk, mec="white", mew=0.6, zorder=z)
    else:
        ax.plot(x, y, ls="none", marker=marker, ms=boy * 0.92, mfc="white", mec=renk, mew=1.35, zorder=z)


_BUYUK_HARF = {}


def buyuk_harf_yuksekligi(agirlik="normal"):
    """Height of a capital letter as a share of the font size, measured on the figure font."""
    if agirlik not in _BUYUK_HARF:
        yol = TextPath((0, 0), "H", size=1, prop=FontProperties(family=AILE, weight=agirlik))
        _BUYUK_HARF[agirlik] = yol.get_extents().y1
    return _BUYUK_HARF[agirlik]


_RAKAM = {}


def rakam_yuksekligi():
    """Bottom and top of the digits as a share of the font size, measured on the figure font."""
    if "r" not in _RAKAM:
        e = TextPath((0, 0), "0123456789", size=1, prop=FontProperties(family=AILE)).get_extents()
        _RAKAM["r"] = (e.y0, e.y1)
    return _RAKAM["r"]


def dikey_sayilari_hizala(ax):
    """Numbers on a vertical axis sit level with their tick and grid line.

    Matplotlib places a tick label by a box that is taller than the digits, which leaves the digits below the line;
    here each label stands on its baseline and is lowered by half the height of the digits."""
    alt, ust = rakam_yuksekligi()
    for t in ax.yaxis.get_major_ticks():
        for et in (t.label1, t.label2):
            dy = -(alt + ust) / 2 * et.get_fontsize()
            et.set_verticalalignment("baseline")
            et.set_transform(et.get_transform() + ScaledTranslation(0, dy / 72, ax.figure.dpi_scale_trans))


def ortali_yazi(ax, x, y, metin, transform=None, fontsize=KUCUK, fontweight="normal", dx=0.0, **kw):
    """Text whose capitals are centered on y, so that a label sits level with the mark it names.

    Matplotlib centers text on a box that includes the space below the baseline, which leaves the letters
    slightly below the mark; here each baseline is placed half a capital height below its line's center, and the
    lines of a label that runs over several lines are spaced evenly around y."""
    tr = ax.transData if transform is None else transform
    satirlar = metin.split("\n")
    orta = (len(satirlar) - 1) / 2
    for k, satir in enumerate(satirlar):
        dy = (orta - k) * SATIR_ARALIGI * fontsize - buyuk_harf_yuksekligi(fontweight) * fontsize / 2
        ax.text(x, y, satir, transform=offset_copy(tr, fig=ax.figure, x=dx, y=dy, units="points"), va="baseline",
                fontsize=fontsize, fontweight=fontweight, **kw)


def satir_adlari(ax, konumlar, adlar, renkler=None, kalinliklar=None):
    """Row names at the left edge of the axes, drawn with ortali_yazi in place of tick labels."""
    konumlar = list(konumlar)
    ax.set_yticks(konumlar)
    ax.set_yticklabels([])
    ax.tick_params(axis="y", length=0)
    tr = blended_transform_factory(ax.transAxes, ax.transData)
    bosluk = plt.rcParams["ytick.major.pad"]
    for i, (y, ad) in enumerate(zip(konumlar, adlar)):
        ortali_yazi(ax, 0, y, ad, transform=tr, dx=-bosluk, ha="right",
                    color=MUREKKEP if renkler is None else renkler[i],
                    fontweight="normal" if kalinliklar is None else kalinliklar[i])


def eksen(fig, sol, alt, gen, yuk):
    w, h = fig.get_size_inches()
    return fig.add_axes([sol / w, alt / h, gen / w, yuk / h])


HANCER = YolCizgi([(0, -1.0), (0, 1.0), (-0.55, 0.42), (0.55, 0.42)],
                  [YolCizgi.MOVETO, YolCizgi.LINETO, YolCizgi.MOVETO, YolCizgi.LINETO])


def hancer(ax, x, y, dx=5.5, dy=4.5, renk=MUREKKEP):
    """The dagger that flags a cell with 20 to 49 people, events or non-events, drawn as a path."""
    tr = offset_copy(ax.transData, fig=ax.figure, x=dx, y=dy, units="points")
    ax.plot([x], [y], marker=HANCER, ms=5.2, mew=0.85, color=renk, ls="none", transform=tr, zorder=6,
            clip_on=False)


def gelir_ekseni(ax, ticks=(0.25, 0.5, 1, 2, 4)):
    ax.set_xticks(np.log2(ticks))
    ax.set_xticklabels([sayi(t, 2).rstrip("0").rstrip(".") for t in ticks])


def figur_yolu(anahtar):
    ad = SIRA["figurler"][anahtar].replace(" ", "")
    klasor = KOK / "Figures" / ("Supplementary" if ad.startswith("FigureS") else "")
    klasor.mkdir(parents=True, exist_ok=True)
    return klasor / ad


def _veri_noktalari(a):
    if isinstance(a, Line2D):
        return np.asarray(a.get_xydata(), dtype=float)
    if isinstance(a, Patch):
        return a.get_patch_transform().transform(a.get_path().vertices)
    if isinstance(a, PathCollection):
        return np.asarray(a.get_offsets(), dtype=float)
    if isinstance(a, Collection):
        yollar = [p.vertices for p in a.get_paths() if len(p.vertices)]
        return np.concatenate(yollar) if yollar else np.empty((0, 2))
    return np.empty((0, 2))


def _kenar_gorunur(a):
    if not isinstance(a, Patch) or a.get_linewidth() <= 0:
        return False
    return a.get_edgecolor()[3] > 0


def kesilme_denetimi(fig):
    """Every bar, point, interval and band drawn in data coordinates lies inside its axis limits.

    A mark that crosses a limit is cut. A bar whose outline lies on a limit loses half of the outline. Both are
    errors; marks drawn on purpose beyond the plotting area are drawn with clip_on=False and are not checked."""
    sorunlar = []
    for i, ax in enumerate(fig.axes):
        x0, x1 = sorted(ax.get_xlim())
        y0, y1 = sorted(ax.get_ylim())
        ex, ey = (x1 - x0) * 1e-6, (y1 - y0) * 1e-6
        for a in ax.get_children():
            if isinstance(a, Spine) or not a.get_visible() or not a.get_clip_on():
                continue
            if isinstance(a, PathCollection):
                veri = a.get_offset_transform()
            elif isinstance(a, Patch):
                veri = a.get_data_transform()
            else:
                veri = a.get_transform()
            if veri != ax.transData:
                continue
            p = _veri_noktalari(a)
            p = p[np.isfinite(p).all(axis=1)] if len(p) else p
            if not len(p):
                continue
            disari = (p[:, 0] < x0 - ex) | (p[:, 0] > x1 + ex) | (p[:, 1] < y0 - ey) | (p[:, 1] > y1 + ey)
            if _kenar_gorunur(a):
                disari |= (np.abs(p[:, 0] - x0) <= ex) | (np.abs(p[:, 0] - x1) <= ex)
                disari |= (np.abs(p[:, 1] - y0) <= ey) | (np.abs(p[:, 1] - y1) <= ey)
            if disari.any():
                q = p[disari]
                sorunlar.append(f"axes {i} {type(a).__name__}: x {q[:, 0].min():.2f} to {q[:, 0].max():.2f}, "
                                f"y {q[:, 1].min():.2f} to {q[:, 1].max():.2f}; limits x {x0:.2f} to {x1:.2f}, "
                                f"y {y0:.2f} to {y1:.2f}")
    return sorunlar


CERCEVE_BOSLUGU = 1.5


def _isaret_yok(m):
    return m is None or (isinstance(m, str) and m.strip().lower() in ("", "none"))


def _kutular(a, r, pt):
    """Boxes, in display units, covered by a label, mark, interval or band, with its line width and marker size."""
    kutular = []

    def nokta_kutulari(xy, yaricap):
        xy = np.asarray(xy, dtype=float).reshape(-1, 2)
        yaricap = np.broadcast_to(np.asarray(yaricap, dtype=float), (len(xy),))
        for (x, y), q in zip(xy, yaricap):
            if np.isfinite(x) and np.isfinite(y):
                kutular.append(Bbox([[x - q, y - q], [x + q, y + q]]))

    if isinstance(a, Text):
        if a.get_text().strip():
            kutu = a.get_window_extent(r)
            if a.get_bbox_patch() is not None:
                kutu = Bbox.union([kutu, a.get_bbox_patch().get_window_extent(r)])
            kutular.append(kutu)
        ok = getattr(a, "arrow_patch", None)
        if ok is not None and ok.get_visible():
            kutular.append(ok.get_window_extent(r))
    elif isinstance(a, Line2D):
        xy = a.get_transform().transform(np.asarray(a.get_xydata(), dtype=float))
        if not _isaret_yok(a.get_marker()):
            nokta_kutulari(xy, (a.get_markersize() + a.get_markeredgewidth()) / 2 * pt)
        if a.get_linestyle() not in ("None", "none", "", " ") and len(xy) > 1:
            nokta_kutulari(xy, a.get_linewidth() / 2 * pt)
    elif isinstance(a, PathCollection):
        xy = a.get_offset_transform().transform(np.asarray(a.get_offsets(), dtype=float))
        boy = a.get_sizes() if len(a.get_sizes()) else np.array([36.0])
        cizgi = a.get_linewidths() if len(a.get_linewidths()) else np.array([0.0])
        nokta_kutulari(xy, (np.sqrt(np.broadcast_to(boy, (len(xy),))) / 2
                            + np.broadcast_to(cizgi, (len(xy),)) / 2) * pt)
    elif isinstance(a, Collection):
        cizgi = a.get_linewidths() if len(a.get_linewidths()) else np.array([0.0])
        for i, yol in enumerate(a.get_paths()):
            if len(yol.vertices):
                nokta_kutulari(a.get_transform().transform(yol.vertices), cizgi[i % len(cizgi)] / 2 * pt)
    elif isinstance(a, Patch):
        kutular.append(a.get_window_extent(r))
    return kutular


def cerceve_denetimi(fig, bosluk=CERCEVE_BOSLUGU):
    """No label, mark, interval or band touches the frame of the plotting area.

    Each visible spine is a line on the edge of the axes; every label and mark drawn on the axes must stay at least
    bosluk points away from it, whether it lies inside the frame or outside it. Reference lines and shaded zones that
    run across the whole plotting area are meant to meet the frame and are not checked."""
    fig.canvas.draw()
    r = fig.canvas.get_renderer()
    pt = fig.dpi / 72
    sorunlar = []
    for i, ax in enumerate(fig.axes):
        if not ax.axison:
            continue
        b = ax.bbox
        kenarlar = {"left": Bbox([[b.x0, b.y0], [b.x0, b.y1]]), "right": Bbox([[b.x1, b.y0], [b.x1, b.y1]]),
                    "bottom": Bbox([[b.x0, b.y0], [b.x1, b.y0]]), "top": Bbox([[b.x0, b.y1], [b.x1, b.y1]])}
        kenarlar = {k: v for k, v in kenarlar.items() if ax.spines[k].get_visible()}
        for a in ax.get_children():
            if a is ax.patch or isinstance(a, (Spine, Axis)) or not a.get_visible():
                continue
            kutular = _kutular(a, r, pt)
            if not kutular:
                continue
            tum = Bbox.union(kutular)
            if tum.width >= b.width - pt or tum.height >= b.height - pt:
                continue
            for ad, kenar in kenarlar.items():
                en_yakin = min(np.hypot(max(kenar.x0 - k.x1, k.x0 - kenar.x1, 0),
                                        max(kenar.y0 - k.y1, k.y0 - kenar.y1, 0)) for k in kutular)
                if en_yakin < bosluk * pt:
                    ne = a.get_text() if isinstance(a, Text) and a.get_text().strip() else type(a).__name__
                    sorunlar.append(f"axes {i} {ne!r}: {en_yakin / pt:.2f} pt from the {ad} edge")
    return sorunlar


def sinir_denetimi(fig, bosluk=1.0):
    """Every piece of text, including tick and axis labels, lies inside the figure, at least bosluk points from its edge."""
    fig.canvas.draw()
    r = fig.canvas.get_renderer()
    pt = fig.dpi / 72
    b = fig.bbox
    yazilar = list(fig.texts)
    for ax in fig.axes:
        yazilar += list(ax.texts) + ax.get_xticklabels() + ax.get_yticklabels() + [ax.xaxis.label, ax.yaxis.label]
    sorunlar = []
    for t in yazilar:
        if not t.get_visible() or not t.get_text().strip():
            continue
        k = t.get_window_extent(r)
        if t.get_bbox_patch() is not None:
            k = Bbox.union([k, t.get_bbox_patch().get_window_extent(r)])
        pay = min(k.x0 - b.x0, b.x1 - k.x1, k.y0 - b.y0, b.y1 - k.y1)
        if pay < bosluk * pt:
            sorunlar.append(f"{t.get_text()!r}: {pay / pt:.2f} pt from the figure edge")
    return sorunlar


def kayit_oncesi(fig, anahtar):
    """Vertical-axis numbers are levelled with their lines; then nothing may be cut at a limit, touch the frame or run off
    the figure."""
    for ax in fig.axes:
        dikey_sayilari_hizala(ax)
    kesik = kesilme_denetimi(fig)
    if kesik:
        raise RuntimeError(f"{anahtar}: marks cut at an axis limit\n" + "\n".join(kesik))
    degen = cerceve_denetimi(fig)
    if degen:
        raise RuntimeError(f"{anahtar}: labels or marks touch the frame\n" + "\n".join(degen))
    tasan = sinir_denetimi(fig)
    if tasan:
        raise RuntimeError(f"{anahtar}: text runs off the figure\n" + "\n".join(tasan))


def kaydet(fig, anahtar):
    """PNG and TIFF are written as 8-bit RGB without an alpha channel; the PDF stays vector."""
    kayit_oncesi(fig, anahtar)
    yol = figur_yolu(anahtar)
    tampon = io.BytesIO()
    fig.savefig(tampon, format="png", dpi=DPI, metadata={"Software": None})
    tampon.seek(0)
    with Image.open(tampon) as resim:
        rgba = resim.convert("RGBA")
        zemin = Image.new("RGBA", rgba.size, (255, 255, 255, 255))
        rgb = Image.alpha_composite(zemin, rgba).convert("RGB")
    rgb.save(yol.with_suffix(".png"), format="PNG", dpi=(DPI, DPI))
    rgb.save(yol.with_suffix(".tif"), format="TIFF", dpi=(DPI, DPI), compression="tiff_lzw")
    fig.savefig(yol.with_suffix(".pdf"), metadata={"Creator": None, "Producer": None, "CreationDate": None})
    plt.close(fig)
    return [yol.with_suffix(s) for s in (".png", ".pdf", ".tif")]


__all__ = [n for n in dir() if not n.startswith("_")] + ["sayi", "aralik", "eksen_bicimleyici"]
