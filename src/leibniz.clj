(ns leibniz
  (:gen-class))

(set! *warn-on-reflection* true)
(set! *unchecked-math* :warn-on-boxed)

(defn calc-pi-leibniz
  ^double [^long rounds]
  (let [end (unchecked-add rounds 2)]
    (loop [i (long 2)
           x (double 1.0)
           d (double 3.0)
           pi (double 1.0)]
      (if (< i end)
        (let [nx (- x)]
          (recur (unchecked-inc i) nx (+ d 2.0) (+ pi (/ nx d))))
        (* 4.0 pi)))))

(defn -main
  [& _args]
  (let [^String text (slurp "rounds.txt")
        rounds (Long/parseLong (.trim text))]
    (println (String/format java.util.Locale/ROOT "%.16f" (object-array [(calc-pi-leibniz rounds)])))))
