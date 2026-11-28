#!/usr/bin/env python3
"""Human reproducibility of the coding (Methods 4.4, figure 6, table S12).

Five authors first coded 122 region-stratified programmes, each author a block
of cases (V1 to V5). A sixth author later recoded the same programmes blind to
the stored values. Both codings were mapped to the 24 programme-facing
closed-set variables through a frozen crosswalk, which is applied in
data/validation/human_reproducibility_pairs.csv, one row per scorable decision.
"Silent" marks a decision where the coder recorded no documented value.

The script reports agreement across every scorable decision and across the
decisions where both coders recorded a substantive value, with Cohen's kappa
and Gwet's AC1 for each, and stops if the figures reported in the paper are
not reproduced.

Usage: python3 verify/human_reproducibility.py [data/validation/human_reproducibility_pairs.csv]
"""
import csv
import sys
from collections import Counter

PATH = sys.argv[1] if len(sys.argv) > 1 else "data/validation/human_reproducibility_pairs.csv"
REPORTED = {"all_agreement": 0.567, "both_agreement": 0.871, "both_kappa": 0.800, "both_ac1": 0.865}


def agreement_stats(pairs):
    """Observed agreement, Cohen's kappa and Gwet's AC1 over a list of (a, b) codes."""
    n = len(pairs)
    cats = sorted({a for a, _ in pairs} | {b for _, b in pairs})
    po = sum(a == b for a, b in pairs) / n
    ca, cb = Counter(a for a, _ in pairs), Counter(b for _, b in pairs)
    pe_kappa = sum((ca[c] / n) * (cb[c] / n) for c in cats)
    kappa = (po - pe_kappa) / (1 - pe_kappa)
    pi = {c: (ca[c] + cb[c]) / (2 * n) for c in cats}
    pe_ac1 = sum(p * (1 - p) for p in pi.values()) / (len(cats) - 1)
    ac1 = (po - pe_ac1) / (1 - pe_ac1)
    return n, po, kappa, ac1


rows = list(csv.DictReader(open(PATH, encoding="utf-8")))
pairs = [(r["original_coding"], r["independent_recoding"]) for r in rows]
both = [(a, b) for a, b in pairs if a != "Silent" and b != "Silent"]

n_all, po_all, k_all, ac1_all = agreement_stats(pairs)
n_both, po_both, k_both, ac1_both = agreement_stats(both)
programmes = len({r["case_id"] for r in rows})

print(f"Programmes: {programmes}; scorable decisions: {n_all}")
print(f"All decisions:            agreement {po_all:.1%}, kappa {k_all:.3f}, AC1 {ac1_all:.3f}")
print(f"Both coders substantive:  {n_both} decisions, agreement {po_both:.1%}, kappa {k_both:.3f}, AC1 {ac1_both:.3f}")

got = {"all_agreement": po_all, "both_agreement": po_both, "both_kappa": k_both, "both_ac1": ac1_both}
# the paper prints three decimals; a difference below 0.001 is rounding of the category set
bad = [k for k, v in REPORTED.items() if abs(got[k] - v) > 0.0011]
if programmes != 122 or bad:
    sys.exit(f"FAILED: reported figures not reproduced: {bad or 'programme count'}")
print("PASS: reproduces the reported 56.7% overall and 87.1% where both coders recorded a value (kappa 0.80, AC1 0.865)")
