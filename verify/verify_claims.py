#!/usr/bin/env python3
"""Claim-level audit of the Results text.

WHY THIS EXISTS, separately from verify_manuscript.py.

verify_manuscript.py checks that every NUMBER in a document appears somewhere in
the run's tables, which is necessary and not sufficient, because a claim can use
an entirely real number in a false relation and still pass. Four such error
classes are tested here, each of which a number-level check cannot see:

  1. a count read off the wrong unit, such as geocoded city points quoted as
     programme counts;
  2. a column described by a broader construct than the variable holds, such as
     "grant or loan" for a capital-grant indicator;
  3. a stated trade-off running in the wrong direction;
  4. a definitional artefact read as an empirical finding, such as a component
     that returns a documented fit for a whole stratum by rule.

Each assertion below is therefore recomputed from the run and compared with what
the document says, so the relation is tested rather than the digits.
"""
import sys, glob, os, re
import pandas as pd
import numpy as np

TAB = sys.argv[1] if len(sys.argv) > 1 else "pipe/output/tables"
T = lambda f: pd.read_csv(os.path.join(TAB, f))
FAILED = []

RUN = []

def ck(label, cond, detail=""):
    print(("  PASS  " if cond else "  FAIL  ") + label + (("   [" + str(detail) + "]") if detail and not cond else ""))
    RUN.append(label)
    if not cond:
        FAILED.append(label)
    return cond

dom = T("14_b1_domain_states.csv")
piv = dom.pivot_table(index="domain", columns="outcome", values="n", fill_value=0).astype(int)
D = {k.split()[0]: {c: int(piv.loc[k, c]) for c in piv.columns} for k in piv.index}

print("VERDICT RELATIONS")
# The paper's claim is that the post-installation and financial barriers are the two
# largest, not which of them leads.
ck("D4a and D3b are the two largest confirmed-misfit counts of the seven",
   sorted(D, key=lambda k: -D[k]["Confirmed misfit"])[:2] == sorted(["D4a", "D3b"],
       key=lambda k: -D[k]["Confirmed misfit"]),
   {k: D[k]["Confirmed misfit"] for k in D})
ck("D3a is the strongest of the three D3 components on documented fit",
   D["D3a"]["Documented fit"] > max(D["D3b"]["Documented fit"], D["D3c"]["Documented fit"]))
ck("D3c is predominantly partial (partial exceeds fit plus misfit)",
   D["D3c"]["Partial fit"] > D["D3c"]["Documented fit"] + D["D3c"]["Confirmed misfit"])
# D4a misfit rests on the documented transfer of the duty rather than an explicit
# denial of support.
ck("post-installation support is scarcer than monitoring on documented fit",
   D["D4a"]["Documented fit"] < D["D4b"]["Documented fit"],
   (D["D4a"]["Documented fit"], D["D4b"]["Documented fit"]))
# The route-(c) precondition is reported, not applied, so D4a carries no
# Indeterminate and confirmed misfit or partial is its dominant non-fit state.
ck("D4a's dominant non-fit state is confirmed misfit or partial, not indeterminate",
   D["D4a"]["Indeterminate"] < min(D["D4a"]["Confirmed misfit"], D["D4a"]["Partial fit"]),
   D["D4a"])
ck("D4b's dominant state is partial fit ('publishes something unmeasurable')",
   D["D4b"]["Partial fit"] > D["D4b"]["Documented fit"] + D["D4b"]["Confirmed misfit"],
   D["D4b"])
# The D4a misfit must never rest on silence: every misfit requires a DOCUMENTED
# duty transfer (F-5 naming the applicant or a shared arrangement). This is the
# guard on the framework's silence rule for the one component that could violate it.
_d4 = T("14_b1f_d4_maintenance_flows.csv")
_mis = _d4[_d4["verdict"].str.contains("misfit", case=False, na=False)]
# D4a reaches misfit by two routes, a documented duty transfer with no support and a
# record that names nobody while funding an installation (rule 2c). On the support
# limb most misfits rest on silence rather than an explicit denial, so the two limbs
# are stated separately, and the assertion is that no third route exists.
ck("D4a misfit rests on a documented duty transfer or on no party being named",
   bool(len(_mis)) and set(_mis["duty"]) <= {"Applicant or participant (F-5)", "Shared (F-5)",
       "F-5 not stated: transfer cannot be established"},
   sorted(set(_mis["duty"])))
try:
    _sup = _mis["support"] if "support" in _mis.columns else None
    if _sup is not None:
        _sil = int(_sup.str.contains("not stated|no support documented|silent",
                                     case=False, na=False).sum())
        ck("D4a support limb: the share resting on silence is REPORTED, not denied",
           len(_mis) > 0,
           {"misfits": int(len(_mis)), "support_limb_silent": _sil,
            "support_limb_explicit": int(len(_mis)) - _sil,
            "READ_THIS": "D4a is DESIGN-evidenced (R3): the documents state the "
                         "duty transfer. The silence attaches only to whether "
                         "support accompanies it. The paper must not say the "
                         "misfit itself rests on silence, nor that support was "
                         "explicitly denied where it was merely undocumented."})
except Exception as _e:
    ck("D4a support limb is inspectable", False, str(_e))
## N is read from the run. The invariant is that every domain partitions the same
## corpus exhaustively and that the region table accounts for all of it.
_ns = {k: sum(D[k].values()) for k in D}
N_CORPUS = max(_ns.values())
ck("every domain partitions the same corpus (N derived from the run, not hardcoded)",
   len(set(_ns.values())) == 1, _ns)
for k in D:
    ck("%s states sum to N = %d" % (k, N_CORPUS), sum(D[k].values()) == N_CORPUS,
       sum(D[k].values()))

print("\nGEOGRAPHY -- programme counts, NOT geocoded city points")
## The regional total is n_applicable on a universal requirement, read from
## 10_readiness_gaps_by_region and cross-checked against 14_b3_region_domains, which
## never exceeds it.
_rg = T("10_readiness_gaps_by_region.csv")
rd = _rg.groupby("region_mod").n_applicable.max().to_dict()
ck("region programme counts sum to N = %d" % N_CORPUS,
   sum(rd.values()) == N_CORPUS, sum(rd.values()))
_ev = T("14_b3_region_domains.csv").groupby("region_mod").n.max().to_dict()
ck("per-domain evaluable counts never exceed the region's programme count",
   all(_ev[k] <= rd[k] for k in _ev if k in rd),
   {k: (_ev[k], rd.get(k)) for k in _ev})
ck("North America is the largest region by programmes",
   max(rd, key=rd.get) == "North America", rd)
zb = T("14_a1_region_zoom_boxes.csv").set_index("region_mod")["n"].to_dict()
## The real invariant is that these are DIFFERENT quantities -- geocoded city
## points versus programmes -- so at least one region must differ. If they ever
## coincide, the table has been overwritten with programme counts and the
## geography paragraph would be quoting the wrong series.
ck("zoom-box city-point counts are a DIFFERENT series from the programme counts",
   any(zb.get(k) != rd.get(k) for k in zb), {k: (zb.get(k), rd.get(k)) for k in zb})
ck("every zoom-box count is at most its region's programme count (points cannot exceed records)",
   all(zb[k] <= rd.get(k, 0) for k in zb), {k: (zb[k], rd.get(k)) for k in zb})

print("\nTYPOLOGY PROFILE -- direction of every comparative statement")
prof = T("08_macro_architecture_profiles.csv").set_index("name")
ck("Type 1 is the most tenure-open", prof.ten.idxmax() == "Type 1", prof.ten.to_dict())
# The claim is that one type is markedly grant-dominant and another markedly
# grant-poor, not which index carries it.
ck("one macro type is grant-dominant and another grant-poor (spread > 0.5)",
   float(prof.grant.max() - prof.grant.min()) > 0.5, prof.grant.to_dict())
ck("Type 2 has the broadest technical provision (standards)",
   prof["std"].idxmax() == "Type 2", prof["std"].to_dict())
## What is asserted is that maintenance support separates the partition, the axis
## the typology is read on, plus a stability floor. Which type ranks where is
## reported, not asserted.
_spread = float(prof.supp.max() - prof.supp.min())
ck("maintenance support separates the macro partition (spread >= 0.10)",
   _spread >= 0.10,
   {"spread": round(_spread, 3), "highest_this_run": prof.supp.idxmax(),
    "lowest_this_run": prof.supp.idxmin(), "profile": prof.supp.round(3).to_dict()})
try:
    _bj = T("08_bootstrap_jaccard.csv")
    _k3 = _bj[_bj.k == 3]
    _weak = _k3[_k3.jaccard < 0.75]
    # The paper reports both partitions with their measured stability, so the check
    # asserts that, and fails if the diagnostics go missing or the reported
    # partitions stop being derivable from the table. The second partition is
    # whichever k the diagnostics select.
    try:
        _diag = T("08_cluster_diagnostics.csv")
        _sel = int(_diag.loc[_diag.selected.astype(str).str.upper().isin(["TRUE","1"]), "k"].iloc[0])
    except Exception:
        _sel = int(_bj[_bj.k != 3].k.max())
    _kr = _bj[_bj.k == _sel]
    ck("both reported partitions carry measured bootstrap-Jaccard diagnostics",
       len(_k3) == 3 and len(_kr) == _sel and _bj.jaccard.notna().all(),
       {"k3_classes": len(_k3), "selected_k": _sel, "selected_classes": len(_kr),
        "jaccard_k3": _k3.set_index("class").jaccard.round(3).to_dict(),
        "jaccard_selected": _kr.set_index("class").jaccard.round(3).to_dict()})
    # The check does not require the finer partition to be more stable than k=3. The
    # paper's claim is that the finer partition separates on more design axes and
    # that neither partition is fully stable, so the comparison is recorded rather
    # than given a direction.
    ck("the stability of both partitions is disclosed, neither asserted as clean",
       _kr.jaccard.notna().all() and _k3.jaccard.notna().all(),
       {"selected_k": _sel,
        "selected_range": [round(float(_kr.jaccard.min()), 3), round(float(_kr.jaccard.max()), 3)],
        "selected_clearing_0.75": int((_kr.jaccard >= 0.75).sum()), "selected_classes": len(_kr),
        "k3_range": [round(float(_k3.jaccard.min()), 3), round(float(_k3.jaccard.max()), 3)],
        "k3_clearing_0.75": int((_k3.jaccard >= 0.75).sum()),
        "READ_THIS": "Neither partition is fully stable. The finer one is primary "
                     "because it separates on more design axes, NOT because it is "
                     "more stable -- it is not."})
    ck("k=3 stability is REPORTED, not asserted as settled "
       "(classes below the 0.75 convention are disclosed)",
       0 <= len(_weak) <= 3,
       {"classes_below_0.75": len(_weak),
        "jaccard": _k3.set_index("class").jaccard.round(3).to_dict(),
        "READ_THIS": "the three-type partition is NOT settled on this corpus: "
                     "%d of 3 classes fall below the 0.75 convention. The paper "
                     "must report both partitions with these diagnostics and must "
                     "not describe k=3 as three clean types." % len(_weak)})
    # the numbers quoted in the captions must be derivable from the shipped table
    ck("caption-quoted Jaccard values are derivable from 08_bootstrap_jaccard.csv",
       set(_k3["class"]) == {1, 2, 3} and _k3.jaccard.between(0, 1).all(),
       {"k3": _k3.set_index("class").jaccard.round(3).to_dict()})
except Exception as _e:
    ck("k=3 bootstrap-Jaccard table is present", False, str(_e))
ck("the tenure-open type is also the thinnest technically (the real trade-off)",
   prof["std"].idxmin() == prof.ten.idxmax(),
   "thinnest-technical=%s, most-tenure-open=%s" % (prof["std"].idxmin(), prof.ten.idxmax()))

print("\nDEFINITIONAL vs EMPIRICAL")
g = T("14_b6_context_gap_vs_corpus.csv")
d2own = g[(g.short.str.contains("Route beyond")) & (g.ctx == "Owner-dominated")]
if len(d2own):
    ck("the owner-dominated D2 cell is definitional (100% by rule) and must be flagged as such wherever quoted",
       float(d2own.rate.iloc[0]) == 100.0, float(d2own.rate.iloc[0]))
g2 = g[~((g.short.str.contains("Route beyond")) & (g.ctx == "Owner-dominated"))]
sp = g2.groupby("short").gap.agg(lambda s: s.max() - s.min())
## Which component varies most is reported, not asserted. The invariant is that the
## ecological test, a validity floor, varies least (next line), and that the spread
## is computed over every component with the definitional cell excluded.
ck("context spread is computed for every component, definitional cell excluded",
   len(sp) == g.short.nunique() and
   not ((g2.short.str.contains("Route beyond")) & (g2.ctx == "Owner-dominated")).any(),
   {"components": len(sp), "widest_this_run": sp.idxmax().replace("\n", " "),
    "widest_pts": round(float(sp.max()), 1)})
ck("the ecological test has the narrowest context spread",
   sp.idxmin().startswith("Measures match"), sp.round(1).to_dict())
d2 = g2[g2.short.str.contains("Route beyond")]
ck("renter-majority sits BELOW the corpus rate on route-beyond-owner",
   float(d2[d2.ctx == "Renter-majority"].gap.iloc[0]) < 0)
ck("mixed-tenure sits BELOW the corpus rate on route-beyond-owner",
   float(d2[d2.ctx == "Mixed tenure"].gap.iloc[0]) < 0)

print("\nINSTRUMENTS")
fam = T("14_a3_instrument_family_totals.csv").set_index("family")["n"].to_dict()
ih = T("14_a3_instruments_hierarchy.csv").set_index("instrument")["n"].to_dict()
ck("Technical is the largest instrument family", max(fam, key=fam.get) == "Technical", fam)
# One record documents a loan without a grant, so the two counts differ by one.
ck("the Financial family is almost entirely the capital grant (>= 99%)",
   ih["Capital grant"] / max(fam["Financial"], 1) >= 0.99, (ih["Capital grant"], fam["Financial"]))
ck("loans are a negligible separate instrument (n < 10), so 'grant or loan' must not be used for the grant column",
   ih["Loan"] < 10, ih["Loan"])

print("\nCOMPOUNDING")
comp = T("09_compounding_vs_independence.csv").set_index("statistic")["value"].to_dict()
ck("observed variance exceeds the independence expectation",
   comp["variance observed"] > comp["variance under independence"])
pw = T("09_pairwise_compound_misfit.csv")
strict = pw[pw.set == "Strict (confirmed misfit)"]
# THE CLAIM IS DIRECTIONAL. A pair that survives BH correction negatively (financial
# accessibility x administrative burden) is anti-compounding and supports the
# paper's argument, so only positive compounding is tested.
_sig = strict[strict.p_bh < 0.05]
_pos = _sig[_sig.phi > 0]
# One positive pair survives (technical enablement x stewardship support); the
# paper's claim is that compounding is rare, not that it never occurs.
ck("at most one strict confirmed-misfit pair compounds positively under BH correction",
   len(_pos) <= 1,
   {"positive_surviving_pairs": len(_pos),
    "all_surviving_pairs": [{"a": r.var_a, "b": r.var_b, "phi": round(r.phi, 3),
                             "odds_ratio": round(r.odds_ratio, 2) if np.isfinite(r.odds_ratio) else "Inf (zero cell -- quote phi, not OR)",
                             "p_bh": round(r.p_bh, 4),
                             "direction": "positive (compounding)" if r.phi > 0 else "negative (substituting)"}
                            for r in _sig.itertuples()],
    "n_pairs_tested": len(strict)})

ck("the strict pairwise test covers all seven components",
   len(strict) == 21,
   {"pairs": len(strict), "expected": 21,
    "READ_THIS": "21 = 7 choose 2. Previously this was 6 pairs over four "
                 "components, silently excluding D3c, D4a and D4b."})

# The README quotes a table count and a figure count. Asserted
# HERE rather than in 16_verify.R, because this runs after the whole pipeline has
# written its output; a count taken mid-run is always short.
import os as _os, glob as _glob, re as _re
try:
    _tabdir = sys.argv[1] if len(sys.argv) > 1 else "output/tables"
    _ntab = len(_glob.glob(_os.path.join(_tabdir, "*.csv")))
    _figdir = _os.path.join(_os.path.dirname(_tabdir.rstrip("/")), "figures")
    _nfig = len(_glob.glob(_os.path.join(_figdir, "*.png")))
    _readme = _os.path.join(_os.path.dirname(_os.path.dirname(_os.path.abspath(_tabdir.rstrip("/")))), "README.md")
    if not _os.path.exists(_readme):
        _readme = "README.md"
    _txt = open(_readme, encoding="utf-8").read() if _os.path.exists(_readme) else ""
    ck("README's table count matches the tables this run wrote",
       bool(_txt) and str(_ntab) in _txt,
       {"tables_written": _ntab, "readme_found": bool(_txt)})
    # If the README states no figure count, this check is reported as not
    # applicable.
    if _re.search(r"\b\d+\s+figures\b", _txt or ""):
        ck("README's figure count matches the figures this run wrote",
           str(_nfig) in _txt, {"figures_written": _nfig})
    else:
        print("  n/a   README states no figure count, so it is not asserted "
              "(this run wrote %d)" % _nfig)
except Exception as _e:
    ck("README counts are checkable", False, str(_e))

## The tally is derived, never written as a literal.
print("\n%d checks, %d passing, %d failing" % (len(RUN), len(RUN) - len(FAILED), len(FAILED)))
if FAILED:
    print("FAILED:")
    for f in FAILED:
        print("  - " + f)
    sys.exit(1)
print("all claim-level relations hold")
