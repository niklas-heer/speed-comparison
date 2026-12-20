<?php
// A typed function lets OPcache JIT compile the loop; top-level code stays interpreted.
function leibniz(int $rounds): float
{
    $x = 1.0;
    $pi = 1.0;
    // Denominators 3, 5, ..., 2 * (rounds + 2) - 1: rounds + 2 terms with the initial 1.
    $stop = 2.0 * $rounds + 3.0;

    for ($d = 3.0; $d <= $stop; $d += 2.0) {
        $x = -$x;
        $pi += $x / $d;
    }

    return $pi * 4.0;
}

$rounds = (int) file_get_contents("./rounds.txt", true);
printf("%.16f", leibniz($rounds));
