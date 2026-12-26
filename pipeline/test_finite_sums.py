"""Short runs must equal an exact Leibniz finite sum, including boundary inputs.

The convergence check in validate_pi lets a doubled or skipped boundary term
pass. These tests pin the exact-sum checker and the loop bounds fixed in the
C++ AVX2, SBCL SIMD and Swift relaxed sources.
"""

from __future__ import annotations

import math
from pathlib import Path
import shutil
import struct
import subprocess
import sys

import pytest

from languages import LANGUAGES
from result_metadata import (
    FINITE_SUM_BOUNDARY_ROUNDS,
    FIXED_POINT,
    MIXED_PRECISION,
    MIXED_PRECISION_BOUNDARY_ROUNDS,
    check_finite_sum,
    finite_sum_convention,
    leibniz_finite_sum,
    methodology,
    printed_tolerance,
)

SRC = Path(__file__).resolve().parents[1] / "src"


def term(i: int) -> float:
    """Term i of the historical loops: 1 + sum(-1**(i-1) / (2i - 1)) for i >= 2."""
    return (-1.0 if i % 2 == 0 else 1.0) / (2 * i - 1)


def simd4_sum(rounds: int, vec_end_of) -> float:
    """Model the AVX2/SBCL structure: 4 lanes from i = 2, then a scalar tail."""
    end = rounds + 2
    vec_end = vec_end_of(end)
    lanes = [0.0] * 4
    i = 2
    while i < vec_end:
        for lane in range(4):
            lanes[lane] += term(i + lane)
        i += 4
    pi = 1.0 + sum(lanes)
    x = 1.0
    for i in range(vec_end, end):
        x = -x
        pi += x / (2 * i - 1)
    return 4 * pi


def fixed_vec_end(end: int) -> int:
    return end - ((end - 2) % 4)


def old_vec_end(end: int) -> int:
    return end - end % 4


def swift_relaxed_sum(rounds: int) -> float:
    end, i, pi = rounds + 2, 2, 1.0
    while i + 1 < end:
        pi += term(i) + term(i + 1)
        i += 2
    if i < end:
        pi += term(i)
    return 4 * pi


def f32(value: float) -> float:
    return struct.unpack("f", struct.pack("f", value))[0]


def goose_sum(rounds: int) -> float:
    """Model src/leibniz.goose, including its f32 blocks, in exact f32 steps."""
    double_pairs, block_pairs = 1 << 20, 512
    remaining, pairs = rounds // 2, 0.0
    while remaining >= double_pairs + block_pairs:
        first = f32(f32(4.0 * f32(remaining - 1)) + 3.0)
        block = 0.0
        for i in range(block_pairs):
            d = f32(first - f32(4.0 * i))
            block = f32(block + f32(2.0 / f32(d * f32(d + 2.0))))
        pairs += block
        remaining -= block_pairs
    for i in range(remaining):
        d = 4.0 * (remaining - 1 - i) + 3.0
        pairs += 2.0 / (d * (d + 2.0))
    tail = 1.0 / (2.0 * rounds + 1.0) if rounds % 2 else 0.0
    return 4.0 * (1.0 - (pairs + tail))


def test_reference_sums_match_known_values():
    assert leibniz_finite_sum(0) == 0
    assert leibniz_finite_sum(1) == 4
    assert leibniz_finite_sum(2) == pytest.approx(4 * (1 - 1 / 3), abs=0)
    assert abs(leibniz_finite_sum(1_000_000) - math.pi) < 1.1e-6
    with pytest.raises(ValueError):
        leibniz_finite_sum(-1)


@pytest.mark.parametrize("rounds", [*FINITE_SUM_BOUNDARY_ROUNDS, 1000, 1_000_000])
@pytest.mark.parametrize("extra,name", [(1, "rounds+1"), (2, "rounds+2")])
def test_both_historical_term_counts_are_accepted(rounds, extra, name):
    assert finite_sum_convention(leibniz_finite_sum(rounds + extra), rounds) == name


@pytest.mark.parametrize("rounds", [*FINITE_SUM_BOUNDARY_ROUNDS, 1000])
def test_fixed_simd_and_relaxed_loops_sum_each_term_once(rounds):
    assert finite_sum_convention(simd4_sum(rounds, fixed_vec_end), rounds) == "rounds+1"
    assert finite_sum_convention(swift_relaxed_sum(rounds), rounds) == "rounds+1"


@pytest.mark.parametrize("rounds", [1, 2, 3, 4, 7, 8, 9, 15, 16, 17, 31, 32, 33, 1000])
def test_the_old_avx2_bound_is_rejected(rounds):
    # Rounding the vector end down relative to 0 re-summed the last terms.
    assert finite_sum_convention(simd4_sum(rounds, old_vec_end), rounds) is None


def old_swift_relaxed_sum(rounds: int) -> float:
    end, i, pi = rounds + 2, 2, 1.0
    while i < end:
        pi += term(i) + term(i + 1)
        i += 2
    return 4 * pi


def test_the_old_swift_pair_loop_changes_term_count_with_parity():
    # Odd workloads summed one extra term, so the term count depended on parity.
    conventions = {
        rounds: finite_sum_convention(old_swift_relaxed_sum(rounds), rounds)
        for rounds in FINITE_SUM_BOUNDARY_ROUNDS
    }
    assert {conventions[r] for r in conventions if r % 2} == {"rounds+2"}
    assert {conventions[r] for r in conventions if r % 2 == 0} == {"rounds+1"}
    assert {
        finite_sum_convention(swift_relaxed_sum(r), r) for r in FINITE_SUM_BOUNDARY_ROUNDS
    } == {"rounds+1"}


@pytest.mark.parametrize("rounds", [*FINITE_SUM_BOUNDARY_ROUNDS, *MIXED_PRECISION_BOUNDARY_ROUNDS])
def test_goose_mixed_precision_stays_exact_around_its_f32_switch(rounds):
    assert finite_sum_convention(goose_sum(rounds), rounds, "mixed-f32-f64") == "rounds+1"


def test_mixed_precision_targets_record_precision_and_relaxed_math():
    assert MIXED_PRECISION == {"goose", "odin-simd"}
    for target, lang in LANGUAGES.items():
        recorded = methodology(target, lang)
        if target in MIXED_PRECISION:
            assert recorded["Precision"] == "mixed-f32-f64"
            assert recorded["MathMode"] == "relaxed"
        elif target in FIXED_POINT:
            assert recorded["Precision"] == "fixed-point"
        else:
            assert recorded["Precision"] == "f64"


def cobol_sum(rounds: int) -> str:
    """The printed result of src/leibniz.cob, computed the same way in integers."""
    one = 10**17
    total = one
    for k in range(1, rounds + 1):
        term = one // (2 * k + 1)
        total += -term if k % 2 else term
    pi = 4 * total // 10  # PIC 9.9(16) keeps 16 decimals and truncates
    return f"{pi // 10**16}.{pi % 10**16:016d}"


def test_cobol_records_fixed_point_and_matches_an_exact_finite_sum():
    assert FIXED_POINT == {"cobol"}
    assert methodology("cobol", LANGUAGES["cobol"])["Precision"] == "fixed-point"
    assert {
        finite_sum_convention(cobol_sum(r), r, "fixed-point") for r in FINITE_SUM_BOUNDARY_ROUNDS
    } == {"rounds+1"}


def test_printed_digits_widen_the_tolerance_only_as_far_as_printed():
    assert printed_tolerance("3.14") == pytest.approx(0.005)
    assert printed_tolerance("3") == 0
    assert printed_tolerance("3.1e0") == 0
    exact = leibniz_finite_sum(8)
    assert finite_sum_convention(f"{exact:.6f}", 7) == "rounds+1"
    assert finite_sum_convention(f"{exact + 1e-4:.6f}", 7) is None


def test_check_finite_sum_names_the_target_on_failure():
    with pytest.raises(ValueError, match="cpp-avx2.*no exact"):
        check_finite_sum({"CalculatedPi": "3.0000000000"}, "cpp-avx2", 7)
    value = repr(leibniz_finite_sum(9))
    assert check_finite_sum({"CalculatedPi": value}, "cpp-avx2", 8) == "rounds+1"


def run_source(command: list[str], directory: Path, rounds: int) -> str:
    (directory / "rounds.txt").write_text(f"{rounds}\n")
    return subprocess.check_output(command, cwd=directory, text=True).strip()


@pytest.mark.parametrize("source", ["leibniz.py", "leibniz_paired.py"])
def test_cpython_sources_match_an_exact_sum(tmp_path, source):
    for rounds in FINITE_SUM_BOUNDARY_ROUNDS:
        output = run_source([sys.executable, str(SRC / source)], tmp_path, rounds)
        assert finite_sum_convention(output, rounds) == "rounds+2", rounds


def test_mypyc_import_does_not_run_and_main_matches_an_exact_sum(tmp_path):
    shutil.copy(SRC / "leibniz_mypyc.py", tmp_path)
    # Compilation imports the module to check it; that must not run the loop.
    imported = subprocess.run(
        [sys.executable, "-c", "import leibniz_mypyc"],
        cwd=tmp_path,
        capture_output=True,
        text=True,
        check=True,
    )
    assert imported.stdout == ""
    lang = LANGUAGES["mypyc"]
    assert "leibniz_mypyc.main()" in lang.run
    assert "leibniz_mypyc.main()" not in lang.compile
    for rounds in FINITE_SUM_BOUNDARY_ROUNDS:
        output = run_source(
            [sys.executable, "-c", "import leibniz_mypyc; leibniz_mypyc.main()"], tmp_path, rounds
        )
        assert finite_sum_convention(output, rounds) == "rounds+1", rounds


def has_avx2() -> bool:
    cpuinfo = Path("/proc/cpuinfo")
    return cpuinfo.exists() and "avx2" in cpuinfo.read_text().split()


@pytest.mark.skipif(not (shutil.which("g++") and has_avx2()), reason="needs g++ and AVX2")
def test_compiled_avx2_matches_exact_sums(tmp_path):
    binary = tmp_path / "leibniz_avx2"
    subprocess.run(
        ["g++", str(SRC / "leibniz_avx2.cpp"), "-o", str(binary), "-O3", "-mavx2",
         "-fassociative-math", "-fno-signed-zeros", "-fno-trapping-math", "-std=c++17"],
        check=True,
    )
    for rounds in [*FINITE_SUM_BOUNDARY_ROUNDS, 1000]:
        output = run_source([str(binary)], tmp_path, rounds)
        assert finite_sum_convention(output, rounds) == "rounds+1", (rounds, output)


def test_exact_rounds_convention_and_approx_reciprocal_tolerance():
    # Mojo and Octave sum exactly n terms (for example 7 terms -> 3.2837384837384844).
    assert check_finite_sum({"CalculatedPi": "3.2837384837384844"}, "mojo", 7) == "rounds"
    # C# AVX-512 refines an approximate reciprocal with one Newton step (~8.3e-10 error at 32).
    exact_33 = leibniz_finite_sum(33)
    assert check_finite_sum(
        {"CalculatedPi": f"{exact_33 + 8.3e-10:.16f}"}, "csharp-avx512", 32
    ) == "rounds+1"


def test_parity_metadata_and_precompilation_contracts():
    from result_metadata import methodology

    for target in ("cpython-numpy", "r", "octave-vectorised"):
        meta = methodology(target, LANGUAGES[target])
        assert meta["Algorithm"] == "bounded-vector-sum"
        assert meta["ExplicitSIMD"] is False

    assert LANGUAGES["scala"].category == "compiled"
    assert LANGUAGES["janet-compiled"].category == "interpreted"
    for target in ("groovy", "clojure", "dart", "gleam"):
        assert LANGUAGES[target].compile, f"{target} should precompile outside timing"
    assert "--yjit-call-threshold=1" in LANGUAGES["ruby"].run
