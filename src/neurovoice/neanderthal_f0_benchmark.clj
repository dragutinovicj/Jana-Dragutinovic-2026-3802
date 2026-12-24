(ns neurovoice.neanderthal-f0-benchmark
  (:require [neurovoice.core :as nv]
            [neurovoice.neanderthal-f0 :as nf0]))

(def min-lag 40)
(def max-lag 200)

(defn reference-analysis [segments]
  (mapv
    (fn [segment]
      (mapv
        (fn [lag]
          (nv/normalized-autocorrelation segment lag))
        (range min-lag (inc max-lag))))
    segments))

(defn neanderthal-analysis [segments]
  (mapv
    (fn [segment]
      (nf0/lag-correlations-direct segment min-lag max-lag))
    segments))

(defn measure-time [operation]
  (let [start (System/nanoTime)
        result (operation)
        elapsed (/ (- (System/nanoTime) start)
                   1000000.0)]
    {:result result
     :time elapsed}))

(defn maximum-difference [a b]
  (reduce
    max 0.0
    (for [[row-a row-b] (map vector a b)
          [x y] (map vector row-a row-b)]
      (Math/abs (- (double x) (double y))))))

(defn -main [& args]
  (let [path (or (first args)
                 "resources/audio/healthy.wav")

        {:keys [samples sample-rate]}
        (nv/read-audio path)

        segment-size
        (max 1 (int (* sample-rate 0.1)))

        segments
        (vec (nv/split-signal samples segment-size))]

    (println "===== Neanderthal F0 Benchmark =====")
    (println "Segments:" (count segments))
    (println "Lag range:" min-lag "-" max-lag)

    (dotimes [_ 2]
      (reference-analysis (take 1 segments))
      (neanderthal-analysis (take 1 segments)))

    (dotimes [run 3]
      (let [original
            (measure-time
              #(reference-analysis segments))

            optimized
            (measure-time
              #(neanderthal-analysis segments))

            difference
            (maximum-difference
              (:result original)
              (:result optimized))

            speedup
            (/ (:time original)
               (:time optimized))]

        (println "\nRun:" (inc run))

        (printf "Clojure:      %.3f ms%n"
                (:time original))

        (printf "Neanderthal:  %.3f ms%n"
                (:time optimized))

        (printf "Speedup:      %.2fx%n" speedup)

        (println "Maximum difference:" difference)

        (println "Results match:"
                 (and
                   (= (mapv count (:result original))
                      (mapv count (:result optimized)))
                   (< difference 1.0e-6)))))))
