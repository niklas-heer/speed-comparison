#!/usr/bin/env python
# coding=utf-8

try:
    from mypy_extensions import i64
except ImportError:  # plain CPython without mypy_extensions
    i64 = int  # type: ignore


def leibniz(rounds: i64) -> float:
    pi: float = 1.0
    x: float = 1.0
    # A float denominator avoids an int-to-float conversion per term.
    d: float = 3.0
    i: i64
    # rounds terms after the initial 1: rounds + 1 in all.
    for i in range(rounds):
        x = -x
        pi += x / d
        d += 2.0
    return pi * 4.0


def main() -> None:
    with open("rounds.txt") as file:
        rounds = int(file.read())

    pi = leibniz(rounds)
    print("{:.16f}".format(pi))


# Compilation imports the module to check it; only an explicit run computes pi.
if __name__ == "__main__":
    main()
