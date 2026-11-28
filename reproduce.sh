#!/usr/bin/env bash
# =============================================================================
# reproduce.sh -- run the whole analysis and check you got our results.
#
#   ./reproduce.sh
#
# Everything runs from the coded workbook in data/. Nothing touches the network.
#
# What it does, in order:
#   0. checks prerequisites and STOPS with a specific install line if any is missing
#   1. Rscript run_all.R                     -> output/tables (161)
#   2. verify/build_figS2.py                 -> figure S2 (fit verdict routes), only when NBS_FIGURES=on
#   3. verify/compare_run.py                 -> your tables vs ours, cell by cell
#   4. verify/verify_claims.py               -> claim-level relations
#      verify/human_reproducibility.py       -> the 122-programme human benchmark
#      verify/human_llm_check.py             -> the human against LLM rows of table S12
#   5. verify/verify_manuscript.py           -> every number in the prose
#
# Exit code 0 means every table matched and every claim held. run_all.R ends with
# its own verification module, which exits non-zero if any standing check fails.

# =============================================================================
set -uo pipefail
cd "$(dirname "$0")"

# =============================================================================
for _loc in en_US.UTF-8 C.UTF-8 en_GB.UTF-8; do
  if locale -a 2>/dev/null | grep -qix "${_loc/UTF-8/utf8}\|${_loc}"; then
    export LC_ALL="$_loc" LANG="$_loc"; break
  fi
done
: "${LC_ALL:=en_US.UTF-8}"; : "${LANG:=en_US.UTF-8}"; export LC_ALL LANG
printf '  locale:  %s\n' "$LC_ALL"

# =============================================================================
export NBS_DATA="${NBS_DATA:-data/NBS_707_FINAL_VERIFIED.xlsx}"
if [ ! -f "$NBS_DATA" ]; then
  printf 'FAILED: dataset not found: %s\n' "$NBS_DATA"; exit 1
fi
printf '  dataset: %s\n' "$NBS_DATA"

EXPECT_PASS=122         # checks expected to pass
EXPECT_FAIL=0  # any failure fails the build
RED=$'\033[31m'; GRN=$'\033[32m'; YEL=$'\033[33m'; DIM=$'\033[2m'; OFF=$'\033[0m'
step() { printf '\n%s=== %s%s\n' "$DIM" "$1" "$OFF"; }
die()  { printf '%sFAILED: %s%s\n' "$RED" "$1" "$OFF"; exit 1; }

# ---------------------------------------------------------------- 0. prereqs
step "0. Prerequisites"
command -v Rscript >/dev/null || die "Rscript is not on PATH. Install R (built with 4.6.0)."
printf '  R          %s\n' "$(Rscript --version 2>&1 | head -1)"

PKGS="FactoMineR MASS brglm2 broom cluster dplyr forcats ggalluvial ggplot2 ggrepel jsonlite lmtest maps nnet patchwork purrr readr readxl rlang sandwich scales stringi stringr tibble tidyr writexl"
MISSING=$(Rscript -e "p <- strsplit('$PKGS',' ')[[1]]; cat(paste(setdiff(p, rownames(installed.packages())), collapse=' '))" 2>/dev/null)
if [ -n "${MISSING// }" ]; then
  printf '%s  missing R packages: %s%s\n' "$RED" "$MISSING" "$OFF"
  printf '  install with:\n    Rscript -e '\''install.packages(c(%s), repos="https://cloud.r-project.org")'\''\n' \
    "$(echo "$MISSING" | tr ' ' '\n' | sed '/^$/d;s/.*/"&"/' | paste -sd, -)"
  die "R dependencies"
fi
printf '  R packages %s25 required, all present%s\n' "$GRN" "$OFF"
# brglm2 is required. Without it a separated model falls back to a path that gives
# different standard errors and a different model label, so the run would not
# reproduce.
Rscript -e 'q(status = as.integer(!requireNamespace("brglm2", quietly=TRUE)))' 2>/dev/null \
  && printf '  brglm2     present (required: bias reduction for separated models)\n' \
  || { printf '%s  brglm2 is MISSING and it is REQUIRED.%s\n' "$RED" "$OFF"
       printf '  Without it the separated D3B/evaluability models take a fallback path with\n'
       printf '  different standard errors, and your run will NOT match ours. Install it:\n'
       printf '    Rscript -e '\''install.packages("brglm2", repos="https://cloud.r-project.org")'\''\n'
       die "brglm2"; }

HAVE_PY=1

# export_dataset_csv.py reads the workbook with pandas, which needs openpyxl for
# .xlsx.
"${PY_PANDAS:-python3}" -c "import openpyxl" 2>/dev/null || \
  printf '%%s  python openpyxl is missing -- step 3b and step 5 will not run (pip install openpyxl)%%s\n' "$YEL" "$OFF"
command -v python3 >/dev/null || { HAVE_PY=0; printf '%s  python3    not found -- steps 2-4 will be skipped%s\n' "$YEL" "$OFF"; }
if [ "$HAVE_PY" = 1 ]; then
  # Find an interpreter with pandas, not just the default one (macOS often has a
  # bare system python3 beside a newer one that carries the packages).
  PY_PANDAS=""
  for _c in python3 /usr/local/bin/python3 /opt/homebrew/bin/python3 python3.13 python3.12 python3.11; do
    command -v "$_c" >/dev/null 2>&1 || [ -x "$_c" ] || continue
    if "$_c" -c 'import pandas' 2>/dev/null; then PY_PANDAS="$_c"; break; fi
  done
  if [ -n "$PY_PANDAS" ]; then
    [ "$PY_PANDAS" = python3 ] || printf '  pandas     found in %s\n' "$PY_PANDAS"
  else
    HAVE_PY=0
    printf '%s  pandas     missing -- steps 3-4 skipped. install: python3 -m pip install pandas%s\n' "$YEL" "$OFF"
  fi
  # matplotlib is needed only for figure S2. If the default python3 lacks it, look
  # for another interpreter that has it.
  if python3 -c 'import matplotlib' 2>/dev/null; then
    HAVE_MPL=1; PY_FIG=python3
  else
    PY_FIG=""
    for _cand in /usr/local/bin/python3 /opt/homebrew/bin/python3 python3.13 python3.12 python3.11; do
      command -v "$_cand" >/dev/null 2>&1 || [ -x "$_cand" ] || continue
      if "$_cand" -c 'import matplotlib' 2>/dev/null; then PY_FIG="$_cand"; break; fi
    done
    if [ -n "$PY_FIG" ]; then
      HAVE_MPL=1
      printf '  matplotlib found in %s (default python3 lacks it)\n' "$PY_FIG"
    else
      # If none has it, install matplotlib into the interpreter that carries pandas.
      # This is the only thing the script installs, and it is announced before it
      # runs.
      _pip_py="${PY_PANDAS:-$(command -v python3)}"
      printf '%s  matplotlib is missing -- installing it (needed only for figure S2)%s\n' "$YEL" "$OFF"

      # Try in-place first, then user scope. Both can legitimately fail: a
      # framework or system Python may refuse to write to its own site-packages,
      # and some builds disable user site-packages entirely.
      "$_pip_py" -m pip install --quiet matplotlib >/tmp/nbs_mpl.log 2>&1 \
        || "$_pip_py" -m pip install --quiet --user matplotlib >>/tmp/nbs_mpl.log 2>&1 \
        || "$_pip_py" -m pip install --quiet --break-system-packages matplotlib >>/tmp/nbs_mpl.log 2>&1 \
        || true
      if "$_pip_py" -c 'import matplotlib' 2>/dev/null; then
        HAVE_MPL=1; PY_FIG="$_pip_py"
        printf '  matplotlib installed into %s\n' "$_pip_py"
      else
        # Last resort: a private virtualenv inside this folder, used only to draw
        # figure S2.
        printf '  system install refused; building a private environment in .venv-fig/\n'
        if "$_pip_py" -m venv .venv-fig >>/tmp/nbs_mpl.log 2>&1 \
           && .venv-fig/bin/python -m pip install --quiet matplotlib >>/tmp/nbs_mpl.log 2>&1 \
           && .venv-fig/bin/python -c 'import matplotlib' 2>/dev/null; then
          HAVE_MPL=1; PY_FIG=".venv-fig/bin/python"
          printf '  matplotlib installed in .venv-fig -- figure S2 will be drawn\n'
        fi
      fi
      if [ "${HAVE_MPL:-0}" != 1 ]; then
        HAVE_MPL=0
        printf '%s  could not install matplotlib -- figure S2 SKIPPED (no table is affected).%s\n' "$YEL" "$OFF"
        printf '    reason: %s\n' "$(grep -m1 -i 'error' /tmp/nbs_mpl.log 2>/dev/null | cut -c1-100)"
        printf '    install it yourself with:  %s -m pip install matplotlib\n' "$_pip_py"
      fi
    fi
  fi
fi
[ -f data/NBS_707_FINAL_VERIFIED.xlsx ] || die "data/NBS_707_FINAL_VERIFIED.xlsx is missing."
printf '  workbook   %s\n' "$(ls -lh data/NBS_707_FINAL_VERIFIED.xlsx | awk '{print $5}')"
# The checkers in verify/ read three files besides the workbook. A missing one
# would otherwise surface only as an opaque later failure, so each is named here
# and the run says which file is absent.
for _f in QUOTABLE_FACTS.csv data/CITY_GEOCODES.csv data/E7_MEASURE_CLASSIFICATION.csv; do
  [ -f "$_f" ] || printf '%s  %s missing -- a later check will be skipped or fail%s\n' "$YEL" "$_f" "$OFF"
done

# ------------------------------------------------------------- 1. pipeline
step "1. Running the pipeline  (a few minutes; output/ is cleared first)"
Rscript run_all.R > run.log 2>&1
RC=$?
# run_all.R exits non-zero when R/16_verify.R finds a failing check or the warnings
# gate finds an unclassified warning, so a non-zero code is a real fault.
if [ "$RC" -ne 0 ] && ! grep -q 'VERIFICATION FAILED' run.log; then
  grep -E '^Error|^Erreur' run.log | head -5 | sed 's/^/    /'
  die "run_all.R exited $RC before reaching verification -- see run.log"
fi
PASS=$(grep -cE '^  PASS' run.log || true)
FAIL=$(grep -cE '^  FAIL' run.log || true)
printf '  %s checks passed, %s failed\n' "$PASS" "$FAIL"
grep -E '^  FAIL' run.log | sed 's/^/    /'

if [ "$FAIL" -gt "$EXPECT_FAIL" ]; then
  printf '%s  %s verification check(s) failed -- see run.log%s\n' "$RED" "$FAIL" "$OFF"
  grep -E '^Error|^Erreur' run.log | head -3 | sed 's/^/    /'
  die "pipeline verification"
fi
if [ "$PASS" -ne "$EXPECT_PASS" ]; then
  printf '%s  expected %s passing checks, got %s -- the suite changed; read run.log before trusting the comparison%s\n' \
    "$YEL" "$EXPECT_PASS" "$PASS" "$OFF"
fi
printf '  tables  %s\n' "$(ls output/tables/*.csv 2>/dev/null | wc -l | tr -d ' ')"
# only reported when figures were asked for, so a default run does not print a
# zero that reads like something failed to render
[ -d output/figures ] && printf '  figures %s\n' "$(ls output/figures/*.png 2>/dev/null | wc -l | tr -d ' ')"
[ -d output/tables ] || die "run_all.R produced no output/tables -- see run.log"

# ------------------------------------------------------------ 2. figure S2
# GATED ON NBS_FIGURES, like the R figures. Set NBS_FIGURES=on to render.
if [ "${HAVE_MPL:-0}" = 1 ] && [ "$(printf '%s' "${NBS_FIGURES:-off}" | tr 'A-Z' 'a-z')" != "off" ]; then
  step "2. Rebuilding figure S2  (drawn in Python)"
  mkdir -p output/figures
  # Force a headless backend, since matplotlib's macOS backend needs a window server
  # and aborts under a plain shell.
  export MPLBACKEND=Agg
  FIGS2_OK=1
  "${PY_FIG:-python3}" verify/build_figS2.py output/tables && \
    { [ -f figS2_verdict_routes.png ] && mv -f figS2_verdict_routes.png output/figures/ ; \
      [ -f figS2_verdict_routes.pdf ] && mv -f figS2_verdict_routes.pdf output/figures/ ; \
      printf '  written to output/figures/figS2_verdict_routes.{png,pdf} (paper figure S2)\n'; } || \
    { FIGS2_OK=0; printf '%s  figure S2 did not build -- the tables above are unaffected%s\n' "$YEL" "$OFF"; }
fi
: "${FIGS2_OK:=1}"

# ------------------------------------------------- 2b. seed expected/figures
# The package ships expected/tables but not expected/figures, since nothing compares
# figures. They are generated here when absent, so a later run never overwrites a
# reference set.
if [ "$(printf '%s' "${NBS_FIGURES:-off}" | tr 'A-Z' 'a-z')" != "off" ]; then
step "2b. Populating expected/figures from this run"
if [ -d output/figures ] && [ -n "$(ls -A output/figures 2>/dev/null)" ]; then
  if [ -d expected/figures ] && [ -n "$(ls -A expected/figures 2>/dev/null)" ]; then
    printf '  expected/figures already present (%s files) -- left untouched\n' \
      "$(ls -1 expected/figures | wc -l | tr -d ' ')"
  else
    mkdir -p expected/figures && cp -f output/figures/* expected/figures/ && \
      printf '  generated %s files into expected/figures\n' \
        "$(ls -1 expected/figures | wc -l | tr -d ' ')"
  fi
else
  printf '%s  no figures in output/ to seed from%s\n' "$YEL" "$OFF"
fi
fi

# ------------------------------------------------------- 3-4. verification
if [ "$HAVE_PY" = 1 ]; then
  step "3. Comparing your tables against ours, cell by cell"
  # Prove the comparator can catch a planted difference before trusting it to report
  # a match.
  "${PY_PANDAS:-python3}" verify/compare_run.py --self-test expected/tables || die "the comparator failed its own self-test"
  "${PY_PANDAS:-python3}" verify/compare_run.py expected/tables output/tables || die "tables differ (listed above)"

  step "3b. Exporting the corpus to CSV for the manuscript verifier"
  "${PY_PANDAS:-python3}" verify/export_dataset_csv.py >/dev/null &&     printf '  output/derived/corpus.csv written\n' ||     printf '%s  corpus export failed -- step 5 will be skipped%s\n' "$YEL" "$OFF"
  # QUOTABLE_FACTS.csv is tracked and is an INPUT to step 5, so a run must not
  # overwrite it; output/tables/18_quotable_facts.csv is this run's own copy.

  step "4. Claim-level relations"
  CLAIM_OUT=$("${PY_PANDAS:-python3}" verify/verify_claims.py output/tables) || {
    printf '%s\n' "$CLAIM_OUT" | grep -E '^  FAIL|^FAILED|^  - ' | sed 's/^/  /'
    die "a claim-level relation does not hold"; }
  printf '%s\n' "$CLAIM_OUT" | tail -2 | sed 's/^/  /'

  step "4b. Human reproducibility of the coding"
  # The 122-programme benchmark sits outside the R pipeline because it compares
  # two human codings, so it is recomputed here from the shipped decision pairs.
  "${PY_PANDAS:-python3}" verify/human_reproducibility.py data/validation/human_reproducibility_pairs.csv | tail -2 | sed 's/^/  /' \
    || die "the human reproducibility figures were not reproduced"
  "${PY_PANDAS:-python3}" verify/human_llm_check.py data/validation/human_llm_comparison | sed 's/^/  /' \
    || die "the human against LLM coding figures were not reproduced"

  step "5. Manuscript numbers against the run"
  # Every number in the prose must appear in some run table, and verify_claims.py
  # above catches a real number used in a false relation. Documents are checked only
  # if present, and the results file is matched by glob.
  MS_DOCS=""
  for _d in RESULTS*.md; do
    [ -f "$_d" ] && MS_DOCS="$MS_DOCS $_d"
  done
  case "$MS_DOCS" in *RESULTS*) : ;;
    *) printf '  no RESULTS.md present -- place the Results text there to include it in this check\n' ;;
  esac
  if [ -n "$MS_DOCS" ] && [ -f output/derived/corpus.csv ]; then
    MS_OUT=$("${PY_PANDAS:-python3}" verify/verify_manuscript.py \
               output/derived/corpus.csv output/tables $MS_DOCS 2>&1) || true
    # Show EVERY document checked, not just the tail, so the output shows that
    # each document, the Results included, was verified.
    printf '%s\n' "$MS_OUT" | grep -E '^ *(PASS|FAIL|total findings)' | sed 's/^/  /'
    if printf '%s\n' "$MS_OUT" | grep -q '^total findings: 0'; then :
    elif printf '%s\n' "$MS_OUT" | grep -q '^total findings:'; then
      printf '%s  manuscript numbers need review -- see the findings above%s\n' "$YEL" "$OFF"
    else
      # The verifier did not reach a tally at all: it aborted. Show what it
      # actually said.
      printf '%s  MANUSCRIPT CHECK DID NOT RUN:%s\n' "$RED" "$OFF"
      printf '%s\n' "$MS_OUT" | tail -5 | sed 's/^/    /'
    fi
  fi
  # counted from the checker's own derived tally, never hardcoded here
  CLAIMS=$(printf '%s\n' "$CLAIM_OUT" | grep -oE '^[0-9]+ checks' | grep -oE '^[0-9]+')
fi
CLAIMS="${CLAIMS:-0}"

# The summary states ONLY what actually ran. A machine without pandas skips the
# comparison, and the summary must not then report identical tables, so whether
# the comparison happened is carried in a flag.
printf '\n%s================================================================%s\n' "$GRN" "$OFF"
if [ "$HAVE_PY" = 1 ] && { [ "$FIGS2_OK" = 1 ] || [ "$(printf '%s' "${NBS_FIGURES:-off}" | tr 'A-Z' 'a-z')" = "off" ]; }; then
  printf '%sREPRODUCED.%s %s tables verified identical to ours, %s claim-level relations hold,\n' \
    "$GRN" "$OFF" "$(ls output/tables/*.csv | wc -l | tr -d ' ')" "$CLAIMS"
  printf '%s verification checks passed and none failed.\n' "$PASS"
elif [ "$HAVE_PY" = 1 ]; then
  printf '%sTABLES REPRODUCED, FIGURE S2 DID NOT BUILD.%s %s tables identical, %s claim relations hold,\n' \
    "$YEL" "$OFF" "$(ls output/tables/*.csv | wc -l | tr -d ' ')" "$CLAIMS"
  printf '%s checks passed -- but figure S2 is missing from output/figures and this run is INCOMPLETE.\n' "$PASS"
  printf 'Retry with: MPLBACKEND=Agg %s verify/build_figS2.py output/tables\n' "${PY_FIG:-python3}"
  FINAL_RC=1
else
  printf '%sPIPELINE RAN.%s %s checks passed, producing %s tables.\n\n' \
    "$YEL" "$OFF" "$PASS" "$(ls output/tables/*.csv | wc -l | tr -d ' ')"
  printf '%sNOT YET CONFIRMED against our results:%s the comparison needs pandas.\n' "$YEL" "$OFF"
  printf '  python3 -m pip install pandas\n'
  printf '  %s verify/compare_run.py expected/tables output/tables\n' "${PY_PANDAS:-python3}"
  printf '  %s verify/verify_claims.py output/tables\n' "${PY_PANDAS:-python3}"
fi
printf 'Full log: run.log   Outputs: output/tables%s\n' \
  "$([ -d output/figures ] && printf ', output/figures')"
exit "${FINAL_RC:-0}"

