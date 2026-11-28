"""Recompute the two "Human against LLM coding" rows of table S12 from the July 2026 matrices.

The five author coders (V1 to V5) were compared with the first round of LLM coding as it stood on
20 July 2026. data/validation/human_llm_comparison/ holds the per-variable, per-coder matrices.
Pooled agreement is the decision-weighted mean of each variable's agreement; B-6 is excluded from the
categorical figure because the dataset lists hazards where the coders answered yes or no.
Usage: python3 verify/human_llm_check.py [data/validation/human_llm_comparison]
"""
import csv, os, sys
d = sys.argv[1] if len(sys.argv) > 1 else os.path.join("data", "validation", "human_llm_comparison")
def pooled(rows):
    n = sum(int(r["n"]) for r in rows)
    return n, sum(float(r["ALL_%"]) * int(r["n"]) for r in rows) / n
b = list(csv.DictReader(open(os.path.join(d, "binary_by_variable.csv"))))
c = [r for r in csv.DictReader(open(os.path.join(d, "categorical_by_variable.csv"))) if r["code"] != "B-6"]
nb, pb = pooled(b); nc, pc = pooled(c)
print(f"  binary fields:      {len(b)} variables, {nb} decisions, agreement {pb:.1f}%")
print(f"  categorical fields: {len(c)} variables, {nc} decisions, agreement {pc:.1f}%")
ok = nb == 2103 and round(pb, 1) == 89.3 and nc == 1143 and round(pc, 1) == 69.4
print("PASS: reproduces table S12 (89.3% binary, 69.4% categorical)" if ok else "FAIL: does not reproduce table S12")
sys.exit(0 if ok else 1)
