"""Overall percentages of the text that follow from the aggregated results.

Reads Results/26_who_is_asked.csv, 26_who_is_asked_context.csv, 27_gp_contact.csv,
43_frequency_distribution.csv and 44_table1_values.csv; writes Results/45_overall_values.csv.
No microdata are needed. Run from the root folder: python Codes/genel_oranlar.py
"""
import csv
from pathlib import Path

SONUC = Path(__file__).resolve().parents[1] / "Results"
NUFUS_65_MILYON = 9.58
PROFILLER = ("shared_yes", "shared_no", "alone_yes", "alone_no")


def oku(ad):
    with open(SONUC / ad, encoding="utf-8-sig", newline="") as f:
        return list(csv.DictReader(f))


def sec(satirlar, sutun, **kosul):
    bulunan = [s for s in satirlar if all(s[k] == v for k, v in kosul.items())]
    if len(bulunan) != 1:
        raise ValueError(f"{len(bulunan)} rows for {kosul}")
    return float(bulunan[0][sutun])


asked = oku("26_who_is_asked.csv")
context = oku("26_who_is_asked_context.csv")
gp = oku("27_gp_contact.csv")
siklik = oku("43_frequency_distribution.csv")
tablo1 = oku("44_table1_values.csv")

pay = {p: sec(tablo1, "pct", characteristic="People", profile=p) / 100 for p in PROFILLER}
if abs(sum(pay.values()) - 1) > 1e-9:
    raise ValueError("profile shares do not sum to 1")


def her_gun(gida):
    return sum(pay[p] * sec(siklik, "pct", food=gida, profile=p, frequency="once_daily_or_more") for p in PROFILLER)


bulusmayan = sec(asked, "asked_pct", criterion="below", asked="no_meeting")
altta = sec(context, "pct", quantity="below_criterion_all") / 100
altta_evini_paylasan = sec(asked, "missed_pct", criterion="below", asked="alone") / 100
giden = sec(gp, "pct", criterion="below", quantity="gp_visit_among_living_with_others_below", bound="missing_as_no") / 100
gidenler_icinde = sec(gp, "pct", criterion="below", quantity="living_with_others_below_per_100_gp_visitors",
                      bound="missing_as_no") / 100

satirlar = [
    ("fruit_every_day", "Older adults who eat fruit every day, %", her_gun("fruit")),
    ("vegetables_every_day", "Older adults who eat vegetables or salad every day, %", her_gun("vegetables")),
    ("no_monthly_meeting_million", "Older adults who do not get together monthly, million (population aged 65+: 9.58 million)",
     NUFUS_65_MILYON * bulusmayan / 100),
    ("gp_visit_all_older_adults",
     "Older adults who visited a family physician in the past 12 months, %, missing answers counted as no visit",
     100 * altta * altta_evini_paylasan * giden / gidenler_icinde),
]

with open(SONUC / "45_overall_values.csv", "w", encoding="utf-8", newline="") as f:
    yazar = csv.writer(f, quoting=csv.QUOTE_NONNUMERIC, lineterminator="\n")
    yazar.writerow(["quantity", "description", "value"])
    yazar.writerows(satirlar)
for ad, _, deger in satirlar:
    print(f"{ad}: {deger:.2f}")
