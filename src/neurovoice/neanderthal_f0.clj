(ns neurovoice.neanderthal-f0
  (:require [uncomplicate.neanderthal.native :as native]
            [uncomplicate.neanderthal.core :as n]
            [uncomplicate.commons.core :refer [with-release]]
            [uncomplicate.neanderthal.block :as block])
  (:import [org.bytedeco.javacpp DoublePointer]))

(defn lag-correlations [signal min-lag max-lag]
  (let [^doubles samples (double-array signal)
        sample-count (alength samples)
        first-lag (max 0 min-lag)
        last-lag (min (dec sample-count) max-lag)]

    (if (> first-lag last-lag)
      []

      (let [lag-count (inc (- last-lag first-lag))

            ^doubles shifted
            (double-array (* lag-count sample-count))

            ^doubles prefix-energy
            (double-array (inc sample-count))]

        (dotimes [i sample-count]
          (let [value (aget samples i)]
            (aset-double
              prefix-energy
              (inc i)
              (+ (aget prefix-energy i)
                 (* value value)))))

        (dotimes [row lag-count]
          (let [lag (+ first-lag row)
                limit (- sample-count lag)
                offset (* row sample-count)]

            (dotimes [i limit]
              (aset-double
                shifted
                (+ offset i)
                (aget samples (+ i lag))))))

        (with-release
          [matrix (native/dge
                    lag-count
                    sample-count
                    (vec shifted)
                    {:layout :row})

           signal-vector (native/dv (vec samples))

           correlations (native/dv lag-count)]


          (n/mv! 1.0 matrix signal-vector 0.0 correlations)

          (mapv
            (fn [row]
              (let [lag (+ first-lag row)

                    first-energy
                    (aget prefix-energy (- sample-count lag))

                    second-energy
                    (- (aget prefix-energy sample-count)
                       (aget prefix-energy lag))

                    denominator
                    (Math/sqrt
                      (* first-energy second-energy))]

                (if (pos? denominator)
                  (/ (n/entry correlations row)
                     denominator)
                  0.0)))

            (range lag-count)))))))


(defn lag-correlations-direct [signal min-lag max-lag]
  (let [^doubles samples (double-array signal)
        n (alength samples)
        first-lag (max 0 (long min-lag))
        last-lag (min (dec n) (long max-lag))]

    (if (> first-lag last-lag)
      []

      (let [lag-count (inc (- last-lag first-lag))
            ^doubles prefix (double-array (inc n))]

        (dotimes [i n]
          (let [value (aget samples i)]
            (aset-double
              prefix
              (inc i)
              (+ (aget prefix i)
                 (* value value)))))

        (with-release
          [matrix (native/dge
                    lag-count n {:layout :row})
           input (native/dv (vec samples))
           result (native/dv lag-count)]

          (let [pointer (block/buffer matrix)]

            (when-not (instance? DoublePointer pointer)
              (throw
                (ex-info
                  "Unsupported native buffer type."
                  {:buffer-type (type pointer)})))


            (dotimes [row lag-count]
              (let [lag (+ first-lag row)
                    offset (* row n)
                    limit (- n lag)]

                (dotimes [i n]
                  (.put
                    ^DoublePointer pointer
                    (long (+ offset i))
                    (double
                      (if (< i limit)
                        (aget samples (+ i lag))
                        0.0)))))))


          (n/mv! 1.0 matrix input 0.0 result)

          (mapv
            (fn [row]
              (let [lag (+ first-lag row)
                    first-energy
                    (aget prefix (- n lag))
                    second-energy
                    (- (aget prefix n)
                       (aget prefix lag))
                    denominator
                    (Math/sqrt
                      (* first-energy second-energy))]

                (if (pos? denominator)
                  (/ (n/entry result row)
                     denominator)
                  0.0)))

            (range lag-count)))))))



(defn -main [& _]
  (let [sample-rate 8000
        frequency 200.0

        signal
        (mapv
          (fn [i]
            (Math/sin
              (* 2.0 Math/PI frequency
                 (/ i (double sample-rate)))))
          (range 800))

        min-lag 20
        max-lag 100

        original
        (mapv
          (fn [lag]
            (let [limit (- (count signal) lag)

                  first-part (take limit signal)
                  second-part (take limit (drop lag signal))

                  correlation
                  (reduce + 0.0
                          (map * first-part second-part))

                  first-energy
                  (reduce + 0.0
                          (map #(* % %) first-part))

                  second-energy
                  (reduce + 0.0
                          (map #(* % %) second-part))

                  denominator
                  (Math/sqrt
                    (* first-energy second-energy))]

              (if (pos? denominator)
                (/ correlation denominator)
                0.0)))
          (range min-lag (inc max-lag)))

        optimized
        (lag-correlations signal min-lag max-lag)

        max-difference
        (reduce max 0.0
                (map
                  (fn [a b]
                    (Math/abs (- (double a) (double b))))
                  original optimized))]

    (println "===== Neanderthal F0 experiment =====")
    (println "Lag values:" (count optimized))
    (println "Maximum difference:" max-difference)
    (println "Results match:"
             (and (= (count original) (count optimized))
                  (< max-difference 1.0e-6)))))
