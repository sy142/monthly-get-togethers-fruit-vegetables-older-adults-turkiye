"""Static figure fonts from the Mona Sans variable font (SIL Open Font License 1.1).

Usage: python font_hazirla.py <path to MonaSans[wdth,wght].ttf> <output folder>

The variable font is cut at width 100 and weights 400, 600 and 700, because the plotting library reads
only static fonts. The cuts are modified versions under the license, so they carry a family name without
the Reserved Font Name ("FigurSans"); the license text is kept next to them in OFL.txt.
The font has no dagger, so figur_stili.py draws the small-cell dagger as a path.
Kerning is removed from every pair that contains a digit, period, comma, percent sign, minus sign or
en dash, because the font pulls the period under the flag of 1 and 7 and the decimal point is lost at
print size ("50.1" reads as "501"). Kerning between letters is kept.
"""
import sys
from pathlib import Path

from fontTools.ttLib import TTFont
from fontTools.varLib import instancer

AILE = "FigurSans"
KESIMLER = (("Regular", 400), ("SemiBold", 600), ("Bold", 700))
GEREKEN = "0123456789−–×≥≤%·"
SAYISAL = "0123456789.,%−–"


def sayi_kerning_kaldir(f):
    cmap = f.getBestCmap()
    sayisal = {cmap[ord(c)] for c in SAYISAL}
    gpos = f["GPOS"].table
    kern = {i for k in gpos.FeatureList.FeatureRecord if k.FeatureTag == "kern" for i in k.Feature.LookupListIndex}
    for i in sorted(kern):
        lookup = gpos.LookupList.Lookup[i]
        for alt in lookup.SubTable:
            st = alt.ExtSubTable if lookup.LookupType == 9 else alt
            if st.Format == 1:
                tut = [(g, ps) for g, ps in zip(st.Coverage.glyphs, st.PairSet) if g not in sayisal]
                for _, ps in tut:
                    ps.PairValueRecord = [r for r in ps.PairValueRecord if r.SecondGlyph not in sayisal]
                    ps.PairValueCount = len(ps.PairValueRecord)
                st.Coverage.glyphs = [g for g, _ in tut]
                st.PairSet = [ps for _, ps in tut]
                st.PairSetCount = len(st.PairSet)
            else:
                st.Coverage.glyphs = [g for g in st.Coverage.glyphs if g not in sayisal]
                for kayit in st.Class1Record:
                    sifir = kayit.Class2Record[0]
                    if any(getattr(v, a, 0) for v in (sifir.Value1, sifir.Value2) if v is not None for a in ("XPlacement", "XAdvance")):
                        raise SystemExit("class 0 of a kerning subtable is not empty")
                for g in sayisal:
                    st.ClassDef2.classDefs.pop(g, None)
                    st.ClassDef1.classDefs.pop(g, None)


def adlandir(f, stil):
    ad = f["name"]
    ps = f"{AILE}-{stil}"
    for kayit in list(ad.names):
        if kayit.nameID in (1, 2, 3, 4, 6, 16, 17, 21, 22, 25):
            ad.removeNames(nameID=kayit.nameID)
    for nid, deger in ((1, AILE), (2, stil), (3, ps), (4, f"{AILE} {stil}"), (6, ps)):
        ad.setName(deger, nid, 3, 1, 0x409)
        ad.setName(deger, nid, 1, 0, 0)


def main(kaynak, hedef):
    hedef.mkdir(parents=True, exist_ok=True)
    for stil, agirlik in KESIMLER:
        f = TTFont(kaynak, recalcTimestamp=False)
        eksen = {a.axisTag: a.defaultValue for a in f["fvar"].axes}
        eksen.update(wght=agirlik, wdth=100)
        kesim = instancer.instantiateVariableFont(f, eksen, updateFontNames=False)
        adlandir(kesim, stil)
        sayi_kerning_kaldir(kesim)
        eksik = [c for c in GEREKEN if ord(c) not in kesim.getBestCmap()]
        if eksik:
            raise SystemExit(f"missing glyphs in {stil}: {eksik}")
        kesim.save(hedef / f"{AILE}-{stil}.ttf")


if __name__ == "__main__":
    main(Path(sys.argv[1]), Path(sys.argv[2]))
