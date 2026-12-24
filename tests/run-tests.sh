#!/usr/bin/env bash
set -euo pipefail
if [[ $# -lt 2 || $# -gt 3 || ("${3:-}" != "" && "${3:-}" != --doctor) ]]; then
    echo 'Usage: run-tests.sh {all|unit|latex|jupyter|workflows|benchmark} EMACS [--doctor]' >&2
    exit 2
fi
mode="$1"
case "$mode" in all|unit|latex|jupyter|workflows|benchmark) ;; *) echo "Unknown test mode: $mode" >&2; exit 2;; esac
root="$(cd "$(dirname "$0")/.." && pwd)"
source "$root/tests/check-dependencies.sh"
rvf_check_dependencies "$mode" "$2"
if [[ "${3:-}" == --doctor ]]; then exit 0; fi
emacs="$(command -v -- "$2")"
if [[ "$emacs" != /* ]]; then emacs="$(realpath "$emacs")"; fi
tmp="$(mktemp -d)"
cleanup() {
    status=$?
    for log in "$tmp/emacs.log" "$tmp/emacs-no-personal.log" "$tmp/emacs-missing-notes.log"; do
        if [[ -f "$log" ]]; then cat "$log"; fi
    done
    # A child process may finish writing its temporary files just after
    # Emacs exits. Retry only this private test directory, without hiding
    # a genuine regression failure or an unsuccessful cleanup.
    local attempt
    for attempt in 1 2 3 4 5; do
        if rm -rf -- "$tmp"; then
            exit "$status"
        fi
        sleep 1
    done
    echo "ERROR: Could not clean isolated test directory: $tmp" >&2
    if ((status == 0)); then status=1; fi
    exit "$status"
}
trap cleanup EXIT
export HOME="$tmp/home"
export XDG_CACHE_HOME="$HOME/.cache" XDG_CONFIG_HOME="$HOME/.config" XDG_DATA_HOME="$HOME/.local/share"
export JUPYTER_CONFIG_DIR="$HOME/.jupyter" JUPYTER_DATA_DIR="$HOME/.local/share/jupyter"
export RVF_TEST_LOG="$tmp/emacs.log" RVF_TEST_MODE="$mode"
export RVF_TEST_DIR="$HOME/.emacs.d"
export MPLBACKEND=Agg
mkdir -p "$RVF_TEST_DIR/straight/versions" "$RVF_TEST_DIR/straight/repos" "$HOME/notes" "$HOME/library" "$HOME/Documents/org-latex-previews"
touch "$HOME/library/test.bib"
cp "$root/init.el" "$root/emacs-config.org" "$RVF_TEST_DIR/"
if [[ -f "$root/early-init.el" ]]; then cp "$root/early-init.el" "$RVF_TEST_DIR/"; fi
cp -R "$root/lisp" "$root/snippets" "$root/auctex" "$root/tests" "$root/samples" "$RVF_TEST_DIR/"
cp "$root/straight/versions/default.el" "$RVF_TEST_DIR/straight/versions/"
cat > "$RVF_TEST_DIR/personal.org" <<'EOF'
#+begin_src emacs-lisp
(setq my-notes-directory (expand-file-name "notes/" "~")
      my-library-path (expand-file-name "library/" "~")
      my-bibliography (expand-file-name "library/test.bib" "~")
      my-jupyter-executable (getenv "RVF_TEST_JUPYTER")
      my-jupyter-python-kernel "rvf-dedicated")
#+end_src
EOF
# Bootstrap the exact recorded straight revision.
pin="$(sed -n 's/.*("straight\.el" \. "\([0-9a-f]*\)").*/\1/p' "$RVF_TEST_DIR/straight/versions/default.el")"
if [[ -z "$pin" ]]; then
    echo "ERROR: straight.el pin not found in straight/versions/default.el" >&2
    exit 1
fi
# Exercise the same fresh, pinned bootstrap used by init.el, even with a cache.
"$emacs" -Q --batch -L "$RVF_TEST_DIR/lisp" -l bootstrap-straight \
    --eval "(setq user-emacs-directory (file-name-as-directory (getenv \"RVF_TEST_DIR\")))" \
    --eval '(rvf/bootstrap-straight)'
if [[ "$(git -C "$RVF_TEST_DIR/straight/repos/straight.el" rev-parse HEAD)" != "$pin" ]]; then
    echo "ERROR: straight.el bootstrap did not check out the locked revision" >&2
    exit 1
fi
# Opt-in source cache, only used by CI; local runs still clone from scratch.
# This runs before any package is loaded or built.
if [[ -n "${RVF_TEST_REPOS_CACHE:-}" ]]; then
    python "$root/tests/straight-source-cache.py" restore \
        "$RVF_TEST_DIR/straight/repos" "$RVF_TEST_REPOS_CACHE" \
        "$RVF_TEST_DIR/straight/versions/default.el"
fi
if [[ "$mode" != unit ]]; then
    export RVF_TEST_JUPYTER="$(command -v jupyter)"
    export RVF_TEST_BASE_PYTHON="$(python -c 'import sys; print(sys.executable)')"
    export RVF_TEST_DEDICATED_PYTHON="$HOME/dedicated-kernel/bin/python"
    python -m ipykernel install --user --name rvf-regression --display-name "Emacs regression"
    python "$root/tests/create-dedicated-kernel.py" "$HOME/dedicated-kernel"
fi
cd "$RVF_TEST_DIR"

# xvfb-run can pick a display whose previous server is still shutting
# down. Use distinct starting display numbers for successive launches,
# retain X server diagnostics, and retry only a pre-init display failure.
rvf_next_display=99
run_graphical_emacs() {
    local attempt result output
    output="$tmp/graphical-launch.log"
    for attempt in 1 2; do
        local display="$rvf_next_display"
        rvf_next_display=$((rvf_next_display + 10))
        result=0
        timeout --kill-after=20s 20m xvfb-run -a -n "$display" -e /dev/stderr \
            "$emacs" -Q --no-splash --load tests/run-workflows.el \
            >"$output" 2>&1 || result=$?
        cat "$output"
        if ((result == 0)); then return 0; fi
        if ((attempt == 1)) && [[ ! -e "$RVF_TEST_LOG" ]] &&
            grep -qiE 'cannot open display|Xvfb failed to start' "$output"; then
            echo "Retrying graphical launch on a fresh display (X server startup failed)." >&2
            sleep 1
        else
            echo "Graphical Emacs exited with status $result (display start $display)." >&2
            return "$result"
        fi
    done
}

if [[ "$mode" == benchmark ]]; then
    # The first process prepares the same isolated package tree used by
    # later processes.  The warm timings exclude this preparation.
    runs="${RVF_BENCHMARK_RUNS:-3}"
    if [[ ! "$runs" =~ ^[1-9][0-9]*$ ]]; then
        echo "RVF_BENCHMARK_RUNS must be a positive integer" >&2
        exit 2
    fi
    benchmark_run() {
        local phase="$1" log="$2" policy="${3:-}" result=0
        RVF_BENCHMARK_PHASE="$phase" RVF_TEST_LOG="$log" \
            RVF_BENCHMARK_GC_POLICY="$policy" \
            run_graphical_emacs || result=$?
        if ((result)); then
            if [[ -f "$log" ]]; then cat "$log"; fi
            return "$result"
        fi
        grep -E 'RVF (STARTUP|BENCHMARK|GC POLICY)' "$log"
        if [[ "$phase" == measure ]]; then
            # Do not silently describe a rebuild as a warm startup.
            if awk '/RVF STARTUP measure / {exit} /^Building / {found=1}
                    END {exit !found}' "$log"; then
                echo "WARNING: Warm startup rebuilt packages; timing includes builds." >&2
                awk '/RVF STARTUP measure / {exit} /^Building / {print}' "$log"
            fi
        fi
    }
    echo "Benchmark: isolated package preparation (not a warm measurement)"
    benchmark_run warmup "$tmp/benchmark-warmup.log"
    for ((i=1; i<=runs; i++)); do
        if [[ "${RVF_BENCHMARK_GC_COMPARE:-0}" == 1 ]]; then
            # Alternate the order to reduce systematic cache/order effects.
            if ((i % 2)); then policies=(baseline tuned); else policies=(tuned baseline); fi
            for policy in "${policies[@]}"; do
                echo "Benchmark: warm GC pair $i/$runs ($policy)"
                benchmark_run measure "$tmp/benchmark-$i-$policy.log" "$policy"
            done
        else
            echo "Benchmark: warm process $i/$runs"
            benchmark_run measure "$tmp/benchmark-$i.log"
        fi
    done
    exit 0
fi
status=0
if [[ "$mode" != unit ]]; then
    echo "Running graphical Org workflow tests..."
    run_graphical_emacs || status=1
    if [[ "$mode" == all || "$mode" == workflows ]]; then
        echo "Running graphical startup and workflows without personal.org..."
        # A second process reuses the pinned packages, not the configuration
        # variables or database connection from the first process.
        mv "$RVF_TEST_DIR/personal.org" "$tmp/personal.org"
        rm -f "$RVF_TEST_DIR/personal.el"
        RVF_TEST_PERSONAL=absent RVF_TEST_LOG="$tmp/emacs-no-personal.log" \
            run_graphical_emacs || status=1
        echo "Running graphical startup with an unavailable configured notes directory..."
        cat > "$RVF_TEST_DIR/personal.org" <<'EOF'
#+begin_src emacs-lisp
(setq my-notes-directory (expand-file-name "unavailable-notes/" "~")
      my-library-path (expand-file-name "unavailable-library/" "~")
      my-jupyter-executable (expand-file-name "unavailable-jupyter" "~"))
#+end_src
EOF
        # Preserve the database from the first startup. Neither Org Roam nor
        # its Citar integration may synchronize against a missing directory.
        if [[ -f "$RVF_TEST_DIR/org-roam.db" ]]; then
            cp "$RVF_TEST_DIR/org-roam.db" "$tmp/original-org-roam.db"
        else
            echo "ERROR: Configured startup did not create its Org Roam database" >&2
            status=1
        fi
        RVF_TEST_PERSONAL=missing RVF_TEST_LOG="$tmp/emacs-missing-notes.log" \
            run_graphical_emacs || status=1
        if [[ -f "$tmp/original-org-roam.db" ]] && ! cmp -s "$tmp/original-org-roam.db" "$RVF_TEST_DIR/org-roam.db"; then
            echo "ERROR: Startup with missing notes modified the existing Org Roam database" >&2
            status=1
        fi
    fi
fi
if [[ "$mode" == all || "$mode" == unit ]]; then
    echo "Running isolated ERT unit tests..."
    timeout --kill-after=20s 20m "$emacs" -Q --batch --load tests/run-unit.el || status=1
fi
# Publish source data only after all full regression tests have passed.
if [[ "$status" == 0 && "$mode" == all && -n "${RVF_TEST_REPOS_CACHE:-}" ]]; then
    python "$root/tests/straight-source-cache.py" save \
        "$RVF_TEST_DIR/straight/repos" "$RVF_TEST_REPOS_CACHE" \
        "$RVF_TEST_DIR/straight/versions/default.el"
fi
exit "$status"
