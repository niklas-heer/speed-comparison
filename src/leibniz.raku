#!/usr/bin/env raku

# A sub with native num locals keeps the loop unboxed; mainline code does not.
sub leibniz(int $rounds --> num) {
    my num $x = 1e0;
    my num $pi = 1e0;
    my num $d = 3e0;
    # Denominators 3, 5, ..., 2 * (rounds + 2) - 1: rounds + 2 terms with the initial 1.
    my num $stop = 2e0 * $rounds + 3e0;

    while $d <= $stop {
        $x = -$x;
        $pi = $pi + $x / $d;
        $d = $d + 2e0;
    }

    $pi * 4e0
}

my int $rounds = "rounds.txt".IO.slurp.trim.Int;
printf("%.16f", leibniz($rounds));
