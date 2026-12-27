"""
Two-Stage Local/Global Cholesky THC Grid Pruning Test Suite for beyond-rpa.

This module functions simultaneously as an automated pytest suite and a manual
standalone debugging script.

It validates two-stage local/global Cholesky THC grid pruning (LocalPruning true)
and single-stage global-only Cholesky pruning (LocalPruning false):
1. Single-atom invariance (NAtoms == 1): verifies that the local stage is
   bypassed and produces identical pivot counts and converged HF-THC energy.
2. Multi-atom dimers (RPA+ph counterpoise interaction energies): verifies that
   atom-local pre-pruning strictly reduces the parent Becke grid prior to the
   global stage. Compares the HF and post-SCF RPA+ph interaction energy
   components, computed at the default accuracy with and without local pruning,
   against the same reference. The reference values, computed with accuracy set
   to ludicrous, are in the preamble of each input.

To run the test suite:
- Pytest Mode: `pytest tests/integrals/test_local_thc_pruning.py [--full]`
- Standalone Mode: `python tests/integrals/test_local_thc_pruning.py [--full]`
"""

import re
import sys
import time
import argparse
import functools
import subprocess
from pathlib import Path
import pytest

TESTS_DIR = Path(__file__).parent.parent
if str(TESTS_DIR) not in sys.path:
    sys.path.insert(0, str(TESTS_DIR))
import utils

BIN_PATH = Path(__file__).parents[2] / "bin" / "run"
INPUTS_DIR = Path(__file__).parent / "inputs" / "local_thc_pruning"

#
# User-specified numerical tolerances
#
TOLERANCE_SINGLE_ATOM = 1.0e-10  # Eh
TOLERANCE_INTERACTION = 5.0e-4   # kcal/mol

FLOAT_REGEX = r"([-+]?\d*\.\d+(?:[Ee][-+]?\d+)?)"

SINGLE_ATOM_STEMS = ["ne_avtz"]

INTERACTION_RAW_KEYS = [
    "Eint(HF)",
    "Eint(1-RDM linear)",
    "Eint(1-RDM quadratic)",
    "Eint(direct ring)",
    "Eint(SOSEX)",
    "Eint(3rd order ph)",
    "Eint(total)",
]

INTERACTION_TERMS = [
    "HF A...B",
    "Eint(direct ring)",
    "Eint(SOSEX)",
    "Eint(3rd order ph)",
    "Eint(total)",
]


def get_single_atom_pairs() -> list[tuple[Path, Path]]:
    return [
        (INPUTS_DIR / f"{stem}_local.inp", INPUTS_DIR / f"{stem}_global.inp")
        for stem in SINGLE_ATOM_STEMS
    ]


def get_dimer_pairs() -> list[tuple[Path, Path]]:
    pairs = []
    for local_file in sorted(INPUTS_DIR.glob("*_dimer_*_local.inp")):
        stem = local_file.stem.rsplit("_local", 1)[0]
        global_file = INPUTS_DIR / f"{stem}_global.inp"
        pairs.append((local_file, global_file))
    return pairs


@functools.cache
def run_input(filepath: Path, nthreads: int) -> subprocess.CompletedProcess:
    return subprocess.run(
        [str(BIN_PATH), "-nt", str(nthreads), str(filepath)],
        capture_output=True,
        text=True,
    )


def extract_grid_counts(text: str) -> dict:
    """
    Parse parent Becke grid size, locally retained count (if local stage ran),
    and final global pivot count from beyond-rpa stdout.
    """
    counts = {}
    parent_match = re.search(r"^\s*Final grid:\s+(\d+)", text, re.MULTILINE)
    if parent_match:
        counts["parent"] = int(parent_match.group(1))
    local_match = re.search(
        r"^\s*Retained\s+(\d+)\s+of\s+(\d+)\s+points", text, re.MULTILINE
    )
    if local_match:
        counts["local"] = int(local_match.group(1))
    final_match = re.search(
        r"^\s*Rank-revealing decomposition converged with\s+(\d+)\s+pivots",
        text,
        re.MULTILINE,
    )
    if final_match:
        counts["final"] = int(final_match.group(1))
    return counts


def extract_scf_energy(text: str) -> float:
    match = re.search(
        r"^\s*Converged energy\s+" + FLOAT_REGEX, text, re.MULTILINE
    )
    if not match:
        raise KeyError("Converged SCF energy missing from output")
    return float(match.group(1))


def extract_interaction_energies(text: str) -> dict:
    raw = {}
    for key in INTERACTION_RAW_KEYS:
        match = re.search(
            r"^\s*" + re.escape(key) + r"\s+" + FLOAT_REGEX,
            text,
            re.MULTILINE,
        )
        if match:
            raw[key] = float(match.group(1))
    terms = {}
    if all(k in raw for k in INTERACTION_RAW_KEYS[:3]):
        terms["HF A...B"] = (
            raw["Eint(HF)"]
            + raw["Eint(1-RDM linear)"]
            + raw["Eint(1-RDM quadratic)"]
        )
    for key in INTERACTION_TERMS[1:]:
        if key in raw:
            terms[key] = raw[key]
    return terms


def extract_reference_energies(filepath: Path) -> dict:
    """
    Read the reference interaction energies from the input preamble.
    """
    preamble = "\n".join(utils.preamble_lines(filepath.read_text()))
    terms = {}
    for term in INTERACTION_TERMS:
        match = re.search(
            r"^!\s*" + re.escape(term) + r"\s*=\s*" + FLOAT_REGEX,
            preamble,
            re.MULTILINE,
        )
        if not match:
            raise KeyError(f"Reference {term} missing from the preamble of {filepath.name}")
        terms[term] = float(match.group(1))
    return terms


@pytest.mark.parametrize(
    "filepath, global_filepath",
    [
        pytest.param(local_f, global_f, id=local_f.stem.rsplit("_local", 1)[0])
        for local_f, global_f in get_single_atom_pairs()
    ],
)
def test_single_atom_bypass(filepath: Path, global_filepath: Path, record_property):
    nthreads = utils.get_thread_count()
    res_local = run_input(filepath, nthreads)
    res_global = run_input(global_filepath, nthreads)
    assert res_local.returncode == 0, f"beyond-rpa failed for {filepath.name}:\n{res_local.stderr}"
    assert res_global.returncode == 0, f"beyond-rpa failed for {global_filepath.name}:\n{res_global.stderr}"

    counts_local = extract_grid_counts(res_local.stdout)
    counts_global = extract_grid_counts(res_global.stdout)
    assert "local" not in counts_local, "Local stage was not bypassed for single-atom system"
    assert counts_local["final"] == counts_global["final"], (
        f"Single-atom pivot count mismatch: {counts_local['final']} vs {counts_global['final']}"
    )

    e_local = extract_scf_energy(res_local.stdout)
    e_global = extract_scf_energy(res_global.stdout)
    dev = abs(e_local - e_global)

    record_property("final_grid", counts_local["final"])
    record_property("reference E(HF)", e_global)
    record_property("calculated E(HF)", e_local)
    record_property("deviation E(HF)", dev)

    assert e_local == pytest.approx(e_global, abs=TOLERANCE_SINGLE_ATOM), (
        f"Single-atom HF energy deviation ({dev:.2e} Eh) exceeds {TOLERANCE_SINGLE_ATOM:.1e} Eh"
    )


@pytest.mark.parametrize(
    "filepath, global_filepath",
    [
        pytest.param(local_f, global_f, id=local_f.stem.rsplit("_local", 1)[0])
        for local_f, global_f in get_dimer_pairs()
    ],
)
def test_dimer_local_pruning(filepath: Path, global_filepath: Path, record_property):
    nthreads = utils.get_thread_count()
    res_local = run_input(filepath, nthreads)
    res_global = run_input(global_filepath, nthreads)
    assert res_local.returncode == 0, f"beyond-rpa failed for {filepath.name}:\n{res_local.stderr}"
    assert res_global.returncode == 0, f"beyond-rpa failed for {global_filepath.name}:\n{res_global.stderr}"

    counts = extract_grid_counts(res_local.stdout)
    assert "local" in counts, f"Local pre-pruning output missing for {filepath.name}"
    assert 0 < counts["local"] < counts["parent"], (
        f"Expected 0 < NGridLocal ({counts['local']}) < NGridParent ({counts['parent']})"
    )
    assert 0 < counts["final"] <= counts["local"], (
        f"Expected 0 < NGridFinal ({counts['final']}) <= NGridLocal ({counts['local']})"
    )

    record_property("parent_grid", counts["parent"])
    record_property("local_grid", counts["local"])
    record_property("final_grid", counts["final"])

    failures = []
    for input_file, result, label in (
        (filepath, res_local, "local pruning on"),
        (global_filepath, res_global, "local pruning off"),
    ):
        ref = extract_reference_energies(input_file)
        calc = extract_interaction_energies(result.stdout)
        for term in INTERACTION_TERMS:
            assert term in calc, f"Calculated {term} missing from {input_file.name} output"
            dev = abs(calc[term] - ref[term])
            record_property(f"reference {term}, {label}", ref[term])
            record_property(f"calculated {term}, {label}", calc[term])
            record_property(f"deviation {term}, {label}", dev)
            if calc[term] != pytest.approx(ref[term], abs=TOLERANCE_INTERACTION):
                failures.append(f"{term}, {label}: deviation {dev:.2e} kcal/mol")

    assert not failures, (
        f"Deviations exceed {TOLERANCE_INTERACTION:.1e} kcal/mol:\n" + "\n".join(failures)
    )


def table_row(term: str, label: str, unit: str, ref: float, calc: float, tol: float) -> str:
    dev = abs(calc - ref)
    status = "PASSED" if dev <= tol else "FAILED"
    return (
        f"{term:<18} | {label:<7} | {unit:<8} | {ref:>16.8f} | "
        f"{calc:>16.8f} | {dev:>10.2e} | {status}"
    )


if __name__ == "__main__":
    parser = argparse.ArgumentParser(
        description="Run two-stage local/global THC Cholesky pruning tests."
    )
    parser.add_argument(
        "-nt",
        "--nthreads",
        type=int,
        default=None,
        help="Number of OpenMP threads to use",
    )
    parser.add_argument(
        "--full",
        action="store_true",
        help="Run the full test suite (including slow tests)",
    )
    args = parser.parse_args()
    nthreads = args.nthreads if args.nthreads is not None else utils.get_thread_count()

    print(f"\nNumber of threads: {nthreads}")
    print("\nTolerances:")
    print(f"  single-atom bypass (E(HF)):     {TOLERANCE_SINGLE_ATOM:.1e} Eh")
    print(
        f"  dimer RPA+ph (" + ", ".join(INTERACTION_TERMS) + f"): "
        f"{TOLERANCE_INTERACTION:.1e} kcal/mol"
    )

    header = (
        f"{'Term':<18} | {'Pruning':<7} | {'Unit':<8} | {'Reference':>16} | "
        f"{'Calculated':>16} | {'Deviation':>10} | Status"
    )
    width = len(header)
    print("\n" + "." * width)
    print(header)
    print("." * width)

    for local_f, global_f in get_single_atom_pairs():
        if not args.full and not utils.is_fast_test(local_f):
            continue
        title = local_f.stem.rsplit("_local", 1)[0]
        print(f"Running {title}... ", end="", flush=True)
        start_time = time.time()
        res_local = run_input(local_f, nthreads)
        res_global = run_input(global_f, nthreads)
        elapsed = time.time() - start_time
        if res_local.returncode != 0 or res_global.returncode != 0:
            print(f"CRASHED ({elapsed:.2f}s)")
            print("-" * width)
            continue
        print(f"done ({elapsed:.2f}s)")
        e_local = extract_scf_energy(res_local.stdout)
        e_global = extract_scf_energy(res_global.stdout)
        print(table_row("E(HF)", "on/off", "Eh", e_global, e_local, TOLERANCE_SINGLE_ATOM))
        print("-" * width)

    for local_f, global_f in get_dimer_pairs():
        if not args.full and not utils.is_fast_test(local_f):
            continue
        title = local_f.stem.rsplit("_local", 1)[0]
        print(f"Running {title}... ", end="", flush=True)
        start_time = time.time()
        res_local = run_input(local_f, nthreads)
        res_global = run_input(global_f, nthreads)
        elapsed = time.time() - start_time
        if res_local.returncode != 0 or res_global.returncode != 0:
            print(f"CRASHED ({elapsed:.2f}s)")
            print("-" * width)
            continue
        print(f"done ({elapsed:.2f}s)")
        for input_file, result, label in (
            (local_f, res_local, "on"),
            (global_f, res_global, "off"),
        ):
            ref = extract_reference_energies(input_file)
            calc = extract_interaction_energies(result.stdout)
            for term in INTERACTION_TERMS:
                if term not in calc:
                    print(
                        f"{term:<18} | {label:<7} | {'kcal/mol':<8} | {ref[term]:>16.8f} | "
                        f"{'N/A':>16} | {'N/A':>10} | ERROR"
                    )
                    continue
                print(table_row(term, label, "kcal/mol", ref[term], calc[term], TOLERANCE_INTERACTION))
        print("-" * width)
