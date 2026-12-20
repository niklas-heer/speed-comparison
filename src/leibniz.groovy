import groovy.transform.CompileStatic
import java.nio.file.Files
import java.nio.file.Path
import java.util.Locale

@CompileStatic
class Leibniz {
    private static double computePi(int rounds) {
        int end = rounds + 2
        double pi = 1.0d
        double x = 1.0d
        double d = 3.0d

        for (int i = 2; i <= end; i++) {
            x = -x
            pi += x / d
            d += 2.0d
        }

        return pi * 4.0d
    }

    static void main(String[] args) {
        int rounds = Integer.parseInt(Files.readString(Path.of("rounds.txt")).trim())
        System.out.printf(Locale.ROOT, "%.16f%n", computePi(rounds))
    }
}
