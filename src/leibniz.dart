import 'dart:io';

double computePi(int rounds) {
  final int end = rounds + 1;
  double pi = 1.0;
  double x = 1.0;
  double d = 3.0;

  for (int i = 2; i <= end; i++) {
    x = -x;
    pi += x / d;
    d += 2.0;
  }

  return pi * 4.0;
}

void main() {
  final int rounds = int.parse(File('rounds.txt').readAsStringSync().trim());
  print(computePi(rounds).toStringAsFixed(16));
}
