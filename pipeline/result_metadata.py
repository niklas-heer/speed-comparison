"""Benchmark output checks and methodology metadata shared by both adapters."""

from __future__ import annotations

import functools
import math

from languages import Language


EXPLICIT_SIMD = {
    "blood-simd",
    "cpp-avx2",
    "csharp-simd",
    "csharp-avx512",
    "fsharp-simd",
    "java-vecops",
    "odin-simd",
    "rust-simd",
    "rust-nightly",
    "swift-simd",
    "sbcl-simd",
    "zig-simd",
}
SOURCE_RELAXED_MATH = {"zig", "zig-simd", "julia", "cpython-numba", "swift-relaxed"}
# Approximate reciprocals refined by one Newton-Raphson step are not IEEE division.
SOURCE_RELAXED_MATH |= {"csharp-avx512"}
# Strict reassociates and contracts the paired-term fraction. That is not IEEE default.
SOURCE_RELAXED_MATH |= {"strict"}
# Odin and Goose compute the smallest pairs in f32 before widening the block
# sums. The source chooses this, whatever the compiler flags say.
SOURCE_RELAXED_MATH |= {"odin-simd", "goose"}

# Targets that compute part of the sum in single precision. All others use f64.
MIXED_PRECISION = {"goose", "odin-simd"}
# Targets that sum scaled integers instead of floating point. COBOL truncates
# each term to 17 decimals.
FIXED_POINT = {"cobol"}


def precision(target: str) -> str:
    if target in MIXED_PRECISION:
        return "mixed-f32-f64"
    return "fixed-point" if target in FIXED_POINT else "f64"


def methodology(target: str, lang: Language) -> dict:
    flags = lang.compile or ""
    relaxed = target in SOURCE_RELAXED_MATH or any(
        flag in flags for flag in ("fast-math", "fassociative-math", "unsafe-fp-math", "ffast-math")
    )
    return {
        "MathMode": "relaxed" if relaxed else "compiler-default",
        "ExplicitSIMD": target in EXPLICIT_SIMD,
        "Algorithm": lang.algorithm,
        "Precision": precision(target),
    }


def validate_pi(result: dict, target: str, rounds: int) -> None:
    value = float(result["CalculatedPi"])
    # A convergence sanity check, not an assertion of bitwise equality. Historical
    # implementations differ by a boundary term and optimized summation order.
    if not math.isfinite(value) or abs(value - math.pi) > 4 / (2 * rounds - 1) + 1e-8:
        raise ValueError(f"{target}: invalid Leibniz result {value} for {rounds} rounds")


# =============================================================================
# Exact finite sums
# =============================================================================
#
# validate_pi only checks convergence, so a program that counts a boundary term
# twice still passes it. The helpers below compare short runs with the exact
# finite sum instead. Programs have historically used three term counts for the
# same `rounds`: pi/4 = sum over k = 0..rounds - 1 (rounds terms, for example
# Mojo and Octave), k = 0..rounds (rounds + 1 terms, for example Rust, C# SIMD
# and C++ AVX2), or k = 0..rounds + 1 (rounds + 2 terms, for example CPython).
# A correct program matches one of them consistently across workloads.

TERM_COUNT_CONVENTIONS = {"rounds": 0, "rounds+1": 1, "rounds+2": 2}
# Targets using approximate reciprocals (one Newton-Raphson refinement) instead
# of IEEE division; their finite-sum rounding error is ~1e-9 rather than ~1e-12.
APPROXIMATE_RECIPROCAL = {"csharp-avx512"}
# Boundary inputs: smallest workloads, odd/even tails, 4- and 8-lane vector
# remainders, and the inputs around Goose's and Odin's switch to f32 blocks
# (2 * (2**20 + 512) = 2,098,176 rounds).
FINITE_SUM_BOUNDARY_ROUNDS = (1, 2, 3, 4, 7, 8, 9, 15, 16, 17, 31, 32, 33)
MIXED_PRECISION_BOUNDARY_ROUNDS = (2_098_175, 2_098_176, 2_098_177)
# Allowed difference from the exact sum for summation order and f32 blocks,
# plus 1e-15 per term. Both stay far below one boundary term (about 4 / 2n),
# so a doubled or missing term never passes.
# Fixed point loses under 4e-17 per truncated term, within the per-term allowance.
FINITE_SUM_TOLERANCE = {"f64": 1e-12, "mixed-f32-f64": 1e-9, "fixed-point": 1e-12}


@functools.lru_cache(maxsize=64)
def leibniz_finite_sum(terms: int) -> float:
    """Return 4 * sum((-1)**k / (2k + 1) for k < terms), correctly rounded."""
    if terms < 0:
        raise ValueError("terms must not be negative")
    return 4 * math.fsum((-1.0 if k % 2 else 1.0) / (2 * k + 1) for k in range(terms))


def printed_tolerance(text: str) -> float:
    """Half a unit in the last printed decimal place, for short outputs."""
    text = text.strip().lower()
    if "e" in text or "." not in text:
        return 0.0
    return 0.5 * 10.0 ** -len(text.split(".", 1)[1])


def finite_sum_convention(value: float | str, rounds: int, mode: str = "f64") -> str | None:
    """Return the term-count convention a result matches exactly, or None.

    The tolerance covers summation order (FINITE_SUM_TOLERANCE) and, for a
    printed result, the digits the program chose to print.
    """
    tolerance = FINITE_SUM_TOLERANCE[mode] + 1e-15 * rounds
    if isinstance(value, str):
        tolerance = max(tolerance, printed_tolerance(value))
    number = float(value)
    if not math.isfinite(number):
        return None
    best: tuple[float, str] | None = None
    for name, extra in TERM_COUNT_CONVENTIONS.items():
        diff = abs(number - leibniz_finite_sum(rounds + extra))
        if diff <= tolerance and (best is None or diff < best[0]):
            best = (diff, name)
    return best[1] if best is not None else None


def check_finite_sum(result: dict, target: str, rounds: int) -> str:
    """Raise unless a run's result equals an exact finite sum; return its convention."""
    mode = "mixed-f32-f64" if target in APPROXIMATE_RECIPROCAL else precision(target)
    convention = finite_sum_convention(str(result["CalculatedPi"]), rounds, mode)
    if convention is None:
        raise ValueError(
            f"{target}: {result['CalculatedPi']} for {rounds} rounds matches no exact "
            "Leibniz finite sum; check the loop bounds and the scalar tail"
        )
    return convention


def enrich_result(result: dict, target: str, lang: Language, rounds: int) -> None:
    validate_pi(result, target, rounds)
    result.update(methodology(target, lang))
    result.update(
        Rounds=rounds,
        Compile=lang.compile or "",
        Run=lang.run,
        Nixpkgs=list(lang.nixpkgs),
        NixFlakes=list(lang.nix_flakes),
        Category=lang.category,
    )
