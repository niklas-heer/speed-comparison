"""Benchmark output checks and methodology metadata shared by both adapters."""

import math

from languages import Language


EXPLICIT_SIMD = {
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
    "octave-vectorised",
}
SOURCE_RELAXED_MATH = {"zig", "zig-simd", "julia", "cpython-numba", "swift-relaxed"}
# Approximate reciprocals refined by one Newton-Raphson step are not IEEE division.
SOURCE_RELAXED_MATH |= {"csharp-avx512"}
# Strict reassociates and contracts the paired-term fraction. That is not IEEE default.
SOURCE_RELAXED_MATH |= {"strict"}
# Odin computes the smallest pairs in f32 before widening the block sums.
SOURCE_RELAXED_MATH |= {"odin-simd"}


def methodology(target: str, lang: Language) -> dict:
    flags = lang.compile or ""
    relaxed = target in SOURCE_RELAXED_MATH or any(
        flag in flags for flag in ("fast-math", "fassociative-math", "unsafe-fp-math", "ffast-math")
    )
    return {
        "MathMode": "relaxed" if relaxed else "compiler-default",
        "ExplicitSIMD": target in EXPLICIT_SIMD,
        "Algorithm": (
            "paired-terms"
            if target in {"cpython-paired-terms", "goose", "odin-simd", "swift", "strict"}
            else "bounded-vector-sum"
            if target in {"cpython-numpy", "octave-vectorised", "r"}
            else "leibniz-series"
        ),
    }


def enrich_result(result: dict, target: str, lang: Language, rounds: int) -> None:
    value = float(result["CalculatedPi"])
    # A convergence sanity check, not an assertion of bitwise equality. Historical
    # implementations differ by a boundary term and optimized summation order.
    if not math.isfinite(value) or abs(value - math.pi) > 4 / (2 * rounds - 1) + 1e-8:
        raise ValueError(f"{target}: invalid Leibniz result {value} for {rounds} rounds")
    result.update(methodology(target, lang))
    result.update(
        Rounds=rounds,
        Compile=lang.compile or "",
        Run=lang.run,
        Nixpkgs=list(lang.nixpkgs),
        NixFlakes=list(lang.nix_flakes),
        Category=lang.category,
    )
