#!/usr/bin/env perl
use strict;

open(my $fh, "<rounds.txt") or die "$!";
my $rounds = <$fh> || die "$!";
chomp($rounds);
$rounds += 0;  # Force numeric conversion

my $x = 1.0;
my $pi = 1.0;

# A counting range loop does not build a list and avoids a manual increment and compare.
for my $i (2 .. $rounds + 2) {
    $x = -$x;
    $pi += $x / (2 * $i - 1);
}

$pi *= 4.0;

printf("%.17g", $pi);
