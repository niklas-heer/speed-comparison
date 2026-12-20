import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Locale;
import jdk.incubator.vector.DoubleVector;
import jdk.incubator.vector.VectorOperators;
import jdk.incubator.vector.VectorSpecies;

public class leibnizVecOps {
    private static final VectorSpecies<Double> SPECIES = DoubleVector.SPECIES_PREFERRED;
    private static final int VEC_LEN = SPECIES.length();

    private static void sumChunk(double[] accArr, double[] signInit, double[] denArr, int iters) {
        final DoubleVector signs = DoubleVector.fromArray(SPECIES, signInit, 0);
        final DoubleVector step = DoubleVector.broadcast(SPECIES, 2.0 * VEC_LEN);
        DoubleVector den = DoubleVector.fromArray(SPECIES, denArr, 0);
        DoubleVector sum = DoubleVector.fromArray(SPECIES, accArr, 0);
        for (int i = 0; i < iters; i++) {
            sum = sum.add(signs.div(den));
            den = den.add(step);
        }
        sum.intoArray(accArr, 0);
        den.intoArray(denArr, 0);
    }

    private static double computePi(int rounds) {
        final int upperBound = (VEC_LEN >= 2 && (VEC_LEN & 1) == 0) ? SPECIES.loopBound(rounds) : 0;

        double pi = 0.0;
        if (upperBound > 0) {
            final double[] signInit = new double[VEC_LEN];
            final double[] denArr = new double[VEC_LEN];
            final double[] accArr = new double[VEC_LEN];
            for (int k = 0; k < VEC_LEN; k++) {
                signInit[k] = ((k & 1) == 0) ? 1.0 : -1.0;
                denArr[k] = 2.0 * k + 1.0;
            }

            int remainingGroups = upperBound / VEC_LEN;
            final int blockGroups = 65536;
            while (remainingGroups > 0) {
                int iters = Math.min(remainingGroups, blockGroups);
                sumChunk(accArr, signInit, denArr, iters);
                remainingGroups -= iters;
            }
            pi = DoubleVector.fromArray(SPECIES, accArr, 0).reduceLanes(VectorOperators.ADD);
        }

        for (int i = upperBound; i < rounds; i++) {
            final double sign = ((i & 1) == 0) ? 1.0 : -1.0;
            pi += sign / (2.0 * i + 1.0);
        }

        return pi * 4.0;
    }

    public static void main(String[] args) throws IOException {
        int rounds = Integer.parseInt(Files.readString(Path.of("rounds.txt")).trim());
        System.out.printf(Locale.ROOT, "%.16f%n", computePi(rounds));
    }
}
