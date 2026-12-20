#!/usr/bin/env python
# coding=utf-8

import numpy as np

# Reuse one small buffer instead of allocating large temporaries per chunk.
CHUNK = 65536


def main():
    with open("rounds.txt") as file:
        rounds = int(file.read())

    n = rounds
    # Signed denominators -(2n-1) or -(2n-3), ..., -3, 1, 5, ...: n terms, step 4.
    first = 1 + (n % 2) * 2 - 2 * n
    offsets = np.arange(0.0, 4.0 * CHUNK, 4.0)
    buf = np.empty(CHUNK)

    total = 0.0
    for done in range(0, n, CHUNK):
        size = min(CHUNK, n - done)
        out = buf[:size]
        np.add(offsets[:size], float(first + 4 * done), out=out)
        np.reciprocal(out, out=out)
        total += float(out.sum())
    pi = 4 * total

    print("{:.16f}".format(pi))


main()
