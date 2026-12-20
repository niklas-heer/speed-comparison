#!/usr/bin/env python
# coding=utf-8


def main():
    with open("rounds.txt") as file:
        rounds = int(file.read())

    x = 1.0
    pi = 1.0

    # Iterate the odd denominators 3, 5, ..., 2 * (rounds + 2) - 1 directly:
    # rounds + 2 terms with the initial 1. This drops the per-term 2 * i - 1
    # arithmetic on CPython and MicroPython; a float denominator would allocate
    # an extra boxed float per term on MicroPython.
    for d in range(3, 2 * rounds + 4, 2):
        x = -x
        pi += x / d

    pi *= 4.0
    print("{:.16f}".format(pi))


main()
