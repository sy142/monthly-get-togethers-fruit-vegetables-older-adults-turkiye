"""Number style shared with Codes/sayi_bicim.R.

Decimal point with a leading zero; no thousands separator up to four integer digits, a comma from five;
U+2212 minus sign; ranges with an en dash, or "to" when an end is negative. Rounding takes the 15-significant-digit
decimal form of the number and rounds half away from zero, so R and Python give the same text on every platform.
"""
import math

EKSI = "−"
CIZGI = "–"


def _bos_mu(x):
    try:
        return x is None or math.isnan(float(x))
    except (TypeError, ValueError):
        return True


def _yuvarla(x, d):
    x = float(x)
    if x == 0 or not math.isfinite(x):
        return 0.0 if x == 0 else x
    s = f"{abs(x):.14e}"
    rakam = s[0] + s[2:16]
    k = int(s[17:]) + 1 + d
    if k >= 15:
        r = float(s)
    elif k < 0:
        r = 0.0
    else:
        tut = int(rakam[:k]) if k > 0 else 0
        if int(rakam[k]) >= 5:
            tut += 1
        r = tut / 10 ** d
    return math.copysign(r, x) if r != 0 else 0.0


def sayi(x, d=1):
    if _bos_mu(x):
        return ""
    r = _yuvarla(x, d)
    if r == 0:
        r = 0.0
    govde = f"{abs(r):.{d}f}"
    if len(govde.split(".")[0]) >= 5:
        govde = f"{abs(r):,.{d}f}"
    return (EKSI if r < 0 else "") + govde


def tam_sayi(n):
    return sayi(n, 0)


def _sinir(x, d, bos=0):
    dd = d
    if x != bos:
        while _yuvarla(x, dd) == bos and dd < d + 6:
            dd += 1
    return sayi(x, dd), _yuvarla(x, dd)


def aralik(l, u, d=1, bos=0):
    if _bos_mu(l) or _bos_mu(u):
        return ""
    l, u = float(l), float(u)
    ls, lr = _sinir(l, d, bos)
    us, ur = _sinir(u, d, bos)
    return f"{ls}{' to ' if (lr < 0 or ur < 0) else CIZGI}{us}"


def tahmin_ga(e, l, u, d=1, bos=0):
    if _bos_mu(e):
        return ""
    return f"{_sinir(float(e), d, bos)[0]} ({aralik(l, u, d, bos)})"


def p_bicim(p):
    if _bos_mu(p):
        return ""
    return "<0.001" if float(p) < 0.001 else sayi(p, 3)


def eksen_bicimleyici(d=0, son=""):
    from matplotlib.ticker import FuncFormatter

    return FuncFormatter(lambda v, _p: sayi(v, d) + son)


SINAMA = [0.05, -0.05, 0.45, 1.05, 0.0425, 0.155, -0.155, 9.995, 0.0049, -0.0349, 1234.5, 12345.65, 0.95, 99.95, 2.675, 0.125, 1.0002, -2.5]


def sinama_metni():
    out = [sayi(x, d) for x in SINAMA for d in (0, 1, 2, 3)]
    out += [aralik(-3.05, -0.029, 1), aralik(0.0425, 1.0002, 2, 1), aralik(-0.05, 0.05, 1), tahmin_ga(0.0425, 0.0049, 0.155, 2), tahmin_ga(-0.000798, -0.0912, 0.1355, 2)]
    return out


if __name__ == "__main__":
    import sys

    sys.stdout.reconfigure(encoding="utf-8")
    print("\n".join(sinama_metni()))
